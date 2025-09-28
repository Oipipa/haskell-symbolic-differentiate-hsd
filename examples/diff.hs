module Main where

import Parser (parseExpr)
import Differentiate (differentiate)
import Simplify (simplifyFix)
import PrettyPrinter (pretty)

main :: IO ()
main =
  case parseExpr "x^x" of
    Left _ -> putStrLn "parse error"
    Right e -> putStrLn . pretty . simplifyFix $ differentiate "x" e
