module PrettyPrinter (pretty) where

import AST
import Data.Ratio (numerator, denominator)

pretty :: Expr -> String
pretty = pp 0
  where
    pp :: Int -> Expr -> String
    pp ctx e = case e of
      Var v -> v
      Const r -> showR r

      Add a b ->
        let sA = pp 1 a
            (negB, b') = splitNeg b
            sB = pp 2 b'
            s  = sA ++ (if negB then "-" else "+") ++ sB
        in bracket ctx 1 s

      Sub a b ->
        let sA = pp 1 a
            (negB, b') = splitNeg b
            sB = pp 2 b'
            s  = sA ++ (if negB then "+" else "-") ++ sB
        in bracket ctx 1 s

      Mul a b ->
        let (na,a') = splitNeg a
            (nb,b') = splitNeg b
            body    = pp 2 a' ++ "*" ++ pp 2 b'
        in if na /= nb
             then bracket ctx 2 ("-(" ++ body ++ ")")
             else bracket ctx 2 body

      Div a b ->
        let (na,a') = splitNeg a
            (nb,b') = splitNeg b
            body    = pp 2 a' ++ "/" ++ pp 3 b'
        in if na /= nb
             then bracket ctx 2 ("-(" ++ body ++ ")")
             else bracket ctx 2 body

      Pow a b -> bracket ctx 3 $ pp 4 a ++ "^" ++ pp 3 b

      Neg a ->
        let (isNeg, a') = splitNeg a
        in if isNeg then pp 4 a' else "-" ++ pp 4 a'

      Sin a       -> "sin(" ++ pp 0 a ++ ")"
      Cos a       -> "cos(" ++ pp 0 a ++ ")"
      Tan a       -> "tan(" ++ pp 0 a ++ ")"
      Exp a       -> "exp(" ++ pp 0 a ++ ")"
      Log a       -> "log(" ++ pp 0 a ++ ")"

    splitNeg :: Expr -> (Bool, Expr)
    splitNeg (Neg x)             = (True, x)
    splitNeg (Const r) | r < 0   = (True, Const (negate r))
    splitNeg x                   = (False, x)

    bracket :: Int -> Int -> String -> String
    bracket ctx p s = if p < ctx then "(" ++ s ++ ")" else s

    showR :: Rational -> String
    showR r
      | denominator r == 1 = show (numerator r)
      | otherwise =
          let n = numerator r
              d = denominator r
          in if n < 0 then "-" ++ show (abs n) ++ "/" ++ show d
                      else show n ++ "/" ++ show d
