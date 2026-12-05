{-# LANGUAGE CApiFFI #-}
-- | Foreign functions (kernels)
--
-- These have to be imported in different module
-- then used by TH (in construction of Tm / examples)
module Minicelerate.Foreign (
    c_somefun,
) where

import Foreign (FunPtr)

import Minicelerate.Types (Kernel)

foreign import capi "extras.h &somefun" c_somefun :: FunPtr Kernel
