{-# LANGUAGE TemplateHaskellQuotes #-}
module Minicelerate.Examples (
    example1,
    example2,
) where

import Minicelerate
import Minicelerate.Foreign

example1 :: Tm
example1 = Sin (Add Var (Lit 5))

example2 :: Tm
example2 = Fgn (TL c_somefun [|| c_somefun ||]) (Add Var (Lit 1))
