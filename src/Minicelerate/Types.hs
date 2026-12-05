module Minicelerate.Types (
    Kernel,
    KernelIO,
    Scheduler,
    FunPtr,
    TwoLevel (..),
) where

import Foreign             (FunPtr, Ptr)
import Language.Haskell.TH (CodeQ)

-- | "first level" functions, kernels.
type Kernel = Double -> Double

-- | Kernel variant which computes in IO.
type KernelIO = Double -> IO Double

-- | "second level" functions: scheduler assembles kernels
type Scheduler = Ptr (FunPtr Kernel) -> Kernel

-- | A thing on two levels, run-time and compile-time.
data TwoLevel a = TL a (CodeQ a)

instance Show a => Show (TwoLevel a) where
    showsPrec d (TL x _) = showParen (d > 10) $
        showString "TL " .
        showsPrec 11 x .
        showString " _"
