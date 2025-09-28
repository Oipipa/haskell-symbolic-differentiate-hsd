module Integrate.Integrate (integrate) where

import AST
import qualified Integrate.Polynomial   as P
import qualified Integrate.Rational     as R
import qualified Integrate.Trigonometric as T
import qualified Integrate.Exponential  as E
import qualified Integrate.Logarithmic  as L

integrate :: Expr -> Expr
integrate expr
  | P.isPolynomial expr   = P.integrate expr
  | R.isRational expr     = R.integrate expr
  | T.isTrig expr         = T.integrate expr
  | E.isExp expr          = E.integrate expr
  | L.isLog expr          = L.integrate expr
  | otherwise             = expr
