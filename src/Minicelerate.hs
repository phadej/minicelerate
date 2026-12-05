{-# LANGUAGE MagicHash #-}
module Minicelerate (
    Tm (..),
    TwoLevel (..),
    Kernel,
    KernelIO,
    -- * Evaluators
    interpret,
    splice,
    nativeCode,
    nativeCodeManual,
    nativeCodeRuntime,
) where

import Control.Monad.IO.Class     (liftIO)
import Data.Unique                (hashUnique, newUnique)
import Foreign.Marshal.Array      (withArray)
import Language.Haskell.TH        (CodeQ)
import System.FilePath            ((-<.>), (</>))
import System.Posix.DynamicLinker (RTLDFlags (RTLD_LOCAL, RTLD_NOW), dlopen, dlsym)

import qualified Data.ByteString.Char8      as BS8
import qualified Language.Haskell.TH        as TH
import qualified Language.Haskell.TH.Syntax as TH
import qualified System.Directory           as Dir
import qualified System.Process             as Proc

import Minicelerate.Codegen
import Minicelerate.Digest36
import Minicelerate.DynamicCall
import Minicelerate.Tm
import Minicelerate.Types

-------------------------------------------------------------------------------
-- Interpreter
-------------------------------------------------------------------------------

interpret :: Tm -> Kernel
interpret Var              x = x
interpret (Lit x)          _ = x
interpret (Add t s)        x = interpret t x + interpret s x
interpret (Sin t)          x = sin (interpret t x)
interpret (Fgn (TL f _) t) x = dynamicCallKernel f (interpret t x)

-------------------------------------------------------------------------------
-- Template Haskell
-------------------------------------------------------------------------------

-- this would be like using runQ on Intepreter backend of accelerate.
splice :: Tm -> CodeQ Kernel
splice t = [|| \x -> $$(splice' t [|| x ||]) ||]

splice' :: Tm -> CodeQ Double -> CodeQ Double
splice' Var              x = x
splice' (Lit x)          _ = [|| $$(TH.liftTyped x) :: Double ||]
splice' (Add t s)        x = [|| $$(splice' t x) + $$(splice' s x) ||]
splice' (Sin t)          x = [|| sin @Double $$(splice' t x) ||]
splice' (Fgn (TL _ q) t) x = [|| dynamicCallKernel $$q $$(splice' t x) ||]

-------------------------------------------------------------------------------
-- Compile time "native" via C, make GHC compile the C code.
-------------------------------------------------------------------------------

-- | accelerate doesn't have "raw" C backend.
-- accelerate-llvm generates LLVM IR, which cannot be compiled by GHC.
--
-- If there were a accelerate backend generating C, its runQ
-- variant would be the cleanest:
-- The code below doesn't use file system.
--
nativeCode :: Tm -> CodeQ KernelIO
nativeCode t = TH.joinCode $ do
    -- an option would be to use TH.newName to generate fresh name for Haskell name
    --
    -- hsName <- TH.newName "_native"
    --
    -- However, this doesn't work https://gitlab.haskell.org/ghc/ghc/-/work_items/13587
    -- But this is questionable: we need to generate an unique C name anyway,
    -- and we can reuse the similar scheme for the Haskell name.

    -- TODO: actually generate unique names
    -- let hsName = TH.Name (TH.OccName "foobar") TH.NameS
    --
    -- but GHC has a bug: https://gitlab.haskell.org/ghc/ghc/-/work_items/28113
    -- we need to use newName anyway :(
    cName  <- liftIO (generateCName "n")
    hsName <- TH.newName cName

    let (code, imports) = cSchedulerProgram cName t
    -- liftIO $ putStrLn code

    -- add C program
    TH.addForeignSource TH.LangC code

    -- type of FFI import
    ty <- [t| Scheduler |]

    -- add top level FFI import
    TH.addTopDecls $ singleton $
        TH.ForeignD $ TH.ImportF TH.CCall TH.Safe cName hsName ty

    let scheduler :: CodeQ Scheduler
        scheduler = TH.unsafeCodeCoerce $ TH.varE hsName

    let imports' :: CodeQ [FunPtr Kernel]
        imports' = liftArray [ f | TL _ f <- imports ]

    -- in this simple example we don't need to create wrapper around FFI import
    return
        [|| \x -> withArray $$imports' $ \_imports -> return $ $$scheduler _imports x ||]

-------------------------------------------------------------------------------
-- Compile time by manually invoking GCC.
-------------------------------------------------------------------------------

-- this is like what accelerate-llvm-native does
-- though a-l-m generates llvm IR, what underlying compiler (and language)
-- is used is not relevant as long as the interface is C calls.

-- | runQ with Native backend.
nativeCodeManual :: Tm -> CodeQ KernelIO
nativeCodeManual t = TH.joinCode $ do
    root <- TH.getPackageRoot >>= liftIO . Dir.makeAbsolute

    cName <- liftIO (generateCName "nq")
    hsName <- TH.newName cName

    let (code, imports) = cSchedulerProgram cName t
    objectPath <- liftIO $ compileCObject root code

    -- add C program
    TH.addForeignFilePath TH.RawObject objectPath

    -- type of FFI import
    ty <- [t| Scheduler |]

    -- add top level FFI import
    TH.addTopDecls $ singleton $
        TH.ForeignD $ TH.ImportF TH.CCall TH.Safe cName hsName ty

    let scheduler :: CodeQ Scheduler
        scheduler = TH.unsafeCodeCoerce $ TH.varE hsName

    let imports' :: CodeQ [FunPtr Kernel]
        imports' = liftArray [ f | TL _ f <- imports ]

    -- in this simple example we don't need to create wrapper around FFI import
    return
        [|| \x -> withArray $$imports' $ \_imports -> return $ $$scheduler _imports x ||]

liftArray :: [CodeQ a] -> CodeQ [a]
liftArray []     = [|| [] ||]
liftArray (x:xs) = [|| $$x : $$(liftArray xs) ||]

compileCObject :: FilePath -> String -> IO FilePath
compileCObject root code = do
    let hashHex :: String
        hashHex = digest36 (BS8.pack code)

    let filename = "code_" ++ hashHex

    let cfile = root </> filename -<.> ".c"
    let ofile = root </> filename -<.> ".o"

    writeFile cfile code
    Proc.callProcess "gcc" ["-c", "-fpic", "-o", ofile, cfile]

    return ofile

-------------------------------------------------------------------------------
-- Run-time by manually invoking GCC to create shared library
-------------------------------------------------------------------------------

-- 1. Compile with PIC
-- $ gcc -c -Wall -Werror -fpic foo.c
--
-- 2. Create a shared lib from an object file
-- $ gcc -shared -o libfoo.so foo.o
--
-- 3. Load with dlopen/dlsym

-- Note: accelerate use unsafePerformIO so the interface of
-- e.g. accelerate-llvm-native looks pure
-- In this example library we rather be honest about where IO occurs.

-- | run Native backend.
nativeCodeRuntime :: Tm -> IO (Scheduler, [FunPtr Kernel])
nativeCodeRuntime tm = do
    cName <- generateCName "nr"
    let (program, imports) = cSchedulerProgram cName tm

    putStrLn program

    root <- Dir.getCurrentDirectory
    so <- compileSharedObject root program

    putStrLn so

    -- open shared library and load symbol.
    -- we do "leak" the reference, library stays open until program is terminated.
    dl  <- dlopen so [RTLD_NOW, RTLD_LOCAL]
    sym <- dlsym dl cName

    return (dynamicCallScheduler sym, [f | TL f _ <- imports])

compileSharedObject :: FilePath -> String -> IO FilePath
compileSharedObject root code = do
    let hashHex :: String
        hashHex = digest36 (BS8.pack code)

    let filename = "shared_" ++ hashHex

    let cfile  = root </> filename -<.> ".c"
    let ofile  = root </> filename -<.> ".o"
    let sofile = root </> filename -<.> ".so"

    writeFile cfile code
    Proc.callProcess "gcc" ["-c", "-fpic", "-o", ofile, cfile]
    -- whether -lm is needed or not ~depends
    -- There is a comment about that in accelerate-llvm-native
    Proc.callProcess "gcc" ["-shared", "-o", sofile, ofile, "-lm"]

    return sofile

{-
  -- TODO: Unclear if -lm is necessary on Darwin too; let's add it
  -- just in case. (The -lm on Linux was added to properly declare
  -- dependency on libm, so that it gets pulled in even if the main
  -- executable is statically-linked and thus does not have a dynamic
  -- libm in its address space.)

  -- macos and linux add -lm, windows doesn't with a comment:
  -- no -lm necessary on windows
-}

-------------------------------------------------------------------------------
-- Utilities
-------------------------------------------------------------------------------

-- | Generate names for C binding
--
-- First argument is a "namespace", mainly to avoid runtime and compile-time
-- name clashes, as their 'Unique's can be the same.
generateCName :: String -> IO String
generateCName sfx = do
    u <- newUnique
    return $ "fun_" ++ sfx ++ "_" ++ show (hashUnique u)

singleton :: x -> [x]
singleton x = [x]
