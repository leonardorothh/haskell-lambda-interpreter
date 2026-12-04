module Main where

import Interpreter
import Lexer
import Parser
import TypeChecker

-- Pipeline completo: léxico -> sintático -> tipos -> avaliação
main :: IO ()
main = getContents >>= putStrLn . pretty . eval . typecheck . parser . lexer
