{-# LANGUAGE CApiFFI #-}
module Minicelerate.DynamicCall (
    dynamicCallKernel,
    dynamicCallScheduler,
) where

import Minicelerate.Types

-- dynamic stub to call our foreign type
--
-- I'm not sure how accelarete-llvm-native eventually calls into C,
-- it could be by passing function pointers to some manually written C code
-- instead of asking GHC to create a stub.
--
foreign import ccall "dynamic"
    dynamicCallKernel :: FunPtr Kernel -> Kernel

foreign import ccall "dynamic"
    dynamicCallScheduler :: FunPtr Scheduler -> Scheduler
