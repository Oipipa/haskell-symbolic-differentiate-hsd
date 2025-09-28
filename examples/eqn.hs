module Main where

import Parser (parseExpr)
import SolveSystem (solveSystem)
import PrettyPrinter (pretty)

p s = either (error . show) id (parseExpr s)

main :: IO ()
main = do
  let eqs =
        [ (p "2*x+3*y", p "7")
        , (p "x-4*y",   p "1")
        ]
      sol = solveSystem ["x","y"] eqs
  mapM_ (\(v,e) -> putStrLn (v ++ " = " ++ pretty e)) sol
