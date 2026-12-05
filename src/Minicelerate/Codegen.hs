module Minicelerate.Codegen (
    cSchedulerProgram,
) where

import Control.Monad.Trans.State.Strict (State, runState, state)

import Minicelerate.Tm
import Minicelerate.Types

-------------------------------------------------------------------------------
-- C
-------------------------------------------------------------------------------

-- | Generate C code for scheduler.
cSchedulerProgram :: String -> Tm -> (String, [TwoLevel (FunPtr Kernel)])
cSchedulerProgram name t = (code, reverse imports)
  where
    (term, S _n imports) = runState (cTerm 0 t) (S 0 [])

    code = unlines
        [ "#include <math.h>"
        , "#include <stdio.h>"
        , "double " ++ name ++ "(double (**imports)(double arg), double x) {"
        , "    // printf(\"debug: %lf\\n\", x);"
        , "    return " ++ term "" ++ ";"
        , "}"
        ]

-- imports are accumulated in reverse order.
-- we might want to deduplicate them in real version.
data S = S !Int ![TwoLevel (FunPtr Kernel)]

insertForeignImport :: TwoLevel (FunPtr Kernel) -> State S Int
insertForeignImport i = state $ \(S n imports) ->
    (n, S (n + 1) (i : imports))

cTerm :: Int -> Tm -> State S ShowS
cTerm _ Var       = return $ showString "x"
cTerm _ (Lit n)   = return $ shows n
cTerm d (Add t s) = do
    t' <- cTerm 5 t
    s' <- cTerm 6 s
    return $ showParen (d > 5) $ t' . showString " + " . s'
cTerm _ (Sin t)   = do
    t' <- cTerm 0 t
    return $ showString "sin(" . t' . showChar ')'
cTerm _ (Fgn f x) = do
    i <- insertForeignImport f
    x' <- cTerm 0 x
    return $ showString "imports[" . shows i . showString "]" .  showChar '(' . x' . showChar ')'
