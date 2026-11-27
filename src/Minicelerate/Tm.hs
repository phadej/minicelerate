module Minicelerate.Tm (
    Tm (..),
) where

import Foreign (FunPtr)

import Minicelerate.Types

-------------------------------------------------------------------------------
-- Terms (expressions)
-------------------------------------------------------------------------------

-- The term language in this example is very simple on purpose
-- The pipeline how we intepret or compile the term language doesn't change
-- with the complexity of the term language; here we are not interested in
-- "code generation" step.
data Tm where
    Var :: Tm
    Lit :: Double -> Tm
    Add :: Tm -> Tm -> Tm
    Sin :: Tm -> Tm
    Fgn :: TwoLevel (FunPtr Kernel) -> Tm -> Tm

deriving instance Show Tm
