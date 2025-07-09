module Main where

import Control.Monad (forever)
import System.IO (hFlush, stdout)

import Text.Parsec
import Text.Parsec.String (Parser)
import Text.Parsec.Expr

main :: IO ()
main = forever $ do
  putStr "> "
  hFlush stdout
  input <- getLine
  let result = parse parser "" input
  putStrLn $ either (("Error: " ++) . show) show result

parser :: Parser Int
parser = buildExpressionParser _ nat

