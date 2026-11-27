{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -ddump-splices #-}
module Main (main) where

import Foreign.Marshal.Array (withArray)
import Test.QuickCheck       (ioProperty, (===))
import Test.Tasty            (defaultMain, testGroup)
import Test.Tasty.HUnit ()
import Test.Tasty.QuickCheck (testProperty)

import qualified Language.Haskell.TH as TH

import Minicelerate
import Minicelerate.Examples

-------------------------------------------------------------------------------
-- Example1
-------------------------------------------------------------------------------

spliced1 :: Kernel
spliced1 = $$(splice example1)

-- because GHC is buggy we need to fallback to untyped Template Haskell.
splicedN1 :: KernelIO
splicedN1 = $(TH.unTypeCode (nativeCode example1))

splicedM1 :: KernelIO
splicedM1 = $(TH.unTypeCode (nativeCodeManual example1))

-------------------------------------------------------------------------------
-- Example2
-------------------------------------------------------------------------------

spliced2 :: Kernel
spliced2 = $$(splice example2)

splicedN2 :: KernelIO
splicedN2 = $(TH.unTypeCode (nativeCode example2))

splicedM2 :: KernelIO
splicedM2 = $(TH.unTypeCode (nativeCodeManual example2))

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

main :: IO ()
main = do
    (runtime1, imports1) <- nativeCodeRuntime example1
    (runtime2, imports2) <- nativeCodeRuntime example2

    defaultMain $ testGroup "minicelerate"
        [ testGroup "example1"
            [ testProperty "TH" $ \x ->
                interpret example1 x === spliced1 x

            , testProperty "NativeTH" $ \x -> ioProperty $ do
                x' <- splicedN1 x
                return $ interpret example1 x === x'

            , testProperty "NativeTHManual" $ \x -> ioProperty $ do
                x' <- splicedM1 x
                return $ interpret example1 x === x'

            , testProperty "Runtime" $ \x -> ioProperty $
                withArray imports1 $ \imports ->
                return $ interpret example1 x === runtime1 imports x

            ]

        , testGroup "example2"
            [ testProperty "TH" $ \x ->
                interpret example2 x === spliced2 x

            , testProperty "NativeTH" $ \x -> ioProperty $ do
                x' <- splicedN2 x
                return $ interpret example2 x === x'

            , testProperty "NativeTHManual" $ \x -> ioProperty $ do
                x' <- splicedM2 x
                return $ interpret example2 x === x'

            , testProperty "Runtime" $ \x -> ioProperty $
                withArray imports2 $ \imports ->
                return $ interpret example2 x === runtime2 imports x

            ]
        ]
