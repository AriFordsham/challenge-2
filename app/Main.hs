module Main where

import Data.Functor(($>))
import Data.Functor.Identity (Identity)

import Control.Monad (forever)
import System.IO (hFlush, stdout)

import Text.Parsec
import Text.Parsec.String (Parser)
import Text.Parsec.Token
import Text.Parsec.Language(emptyDef)
import Text.Parsec.Expr

main :: IO ()
main = forever $ do
  putStr "> "
  hFlush stdout
  input <- getLine
  let result = parse parser "" input
  putStrLn $ either (("Error: " ++) . show) show result

lexer :: TokenParser a
lexer = 
  makeTokenParser 
    $ emptyDef
      { opStart = oneOf "-+"
      }

parser :: Parser Int
parser = buildExpressionParser table term

term :: Parser Int
term = parens lexer parser <|> fromIntegral <$> natural lexer

table :: OperatorTable String () Identity Int
table = 
  [ [ Prefix (reservedOp lexer "-" $> negate), Prefix (reservedOp lexer "+" $> id) ]
  , [ Infix (reservedOp lexer "*" $> (*)) AssocLeft, Infix (reservedOp lexer "/" $> div) AssocLeft ]
  , [ Infix (reservedOp lexer "+" $> (+)) AssocLeft, Infix (reservedOp lexer "-" $> (-)) AssocLeft ]
  ]