module Lexer where

-- isDigit retorna True se o caractere for um dígito
-- isSpace retorna True se o caractere for um espaço em branco
-- isAlpha e isAlphaNum são usadas para nomes e palavras reservadas
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)

-- Cria um apelido para o tipo String
type Id = String

-- Tipo de dado para identificar o tipo de cada token
data Token
  = TokNum Int
  | TokBool Bool
  | TokVar Id
  | -- operadores aritméticos
    TokSum
  | TokSub
  | TokMult
  | TokDiv
  | -- operadores relacionais
    TokEqual
  | TokNotEqual
  | TokLess
  | TokGreater
  | TokLessEq
  | TokGreaterEq
  | -- operadores booleanos
    TokAnd
  | TokOr
  | TokNot
  | -- condicional e let
    TokIf
  | TokThen
  | TokElse
  | TokLet
  | TokIn
  | TokAssign
  | -- cálculo lambda e tipos
    TokLambda
  | TokColon
  | TokArrow
  | TokTInt
  | TokTBool
  | -- listas
    TokNil
  | TokCons
  | TokHead
  | TokTail
  | TokIsEmpty
  | TokOpenBracket
  | TokCloseBracket
  | TokComma
  | -- agrupamento
    TokOpenPar
  | TokClosePar
  deriving (Show, Eq)

-- Árvore de Sintaxe Abstrata (AST)
data Expr
  = Num Int
  | Boolean Bool
  | Sum Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Div Expr Expr
  | Equal Expr Expr
  | NotEqual Expr Expr
  | Less Expr Expr
  | Greater Expr Expr
  | LessEq Expr Expr
  | GreaterEq Expr Expr
  | And Expr Expr
  | Or Expr Expr
  | Not Expr
  | If Expr Expr Expr
  | Var Id
  | Lam Id Ty Expr -- \x : T -> e
  | App Expr Expr
  | Let Id Expr Expr -- let x = e1 in e2
  | Nil Ty -- lista vazia de elementos do tipo Ty
  | Cons Expr Expr -- cabeça :: cauda
  | ListEnd -- fim de uma lista literal [e1, ..., en]
  | Head Expr
  | Tail Expr
  | IsEmpty Expr
  deriving (Show, Eq)

-- Tipos da linguagem
data Ty
  = TInt
  | TBool
  | TFun Ty Ty
  | TList Ty
  deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
-- comentários vão até o fim da linha
lexer ('-' : '-' : cs) = lexer (dropWhile (/= '\n') cs)
-- símbolos de dois caracteres vêm antes dos de um caractere
lexer ('-' : '>' : cs) = TokArrow : lexer cs
lexer ('=' : '=' : cs) = TokEqual : lexer cs
lexer ('!' : '=' : cs) = TokNotEqual : lexer cs
lexer ('<' : '=' : cs) = TokLessEq : lexer cs
lexer ('>' : '=' : cs) = TokGreaterEq : lexer cs
lexer ('&' : '&' : cs) = TokAnd : lexer cs
lexer ('|' : '|' : cs) = TokOr : lexer cs
lexer (':' : ':' : cs) = TokCons : lexer cs
lexer ('+' : cs) = TokSum : lexer cs
lexer ('-' : cs) = TokSub : lexer cs
lexer ('*' : cs) = TokMult : lexer cs
lexer ('/' : cs) = TokDiv : lexer cs
lexer ('<' : cs) = TokLess : lexer cs
lexer ('>' : cs) = TokGreater : lexer cs
lexer ('!' : cs) = TokNot : lexer cs
lexer ('=' : cs) = TokAssign : lexer cs
lexer (':' : cs) = TokColon : lexer cs
lexer ('\\' : cs) = TokLambda : lexer cs
lexer ('(' : cs) = TokOpenPar : lexer cs
lexer (')' : cs) = TokClosePar : lexer cs
lexer ('[' : cs) = TokOpenBracket : lexer cs
lexer (']' : cs) = TokCloseBracket : lexer cs
lexer (',' : cs) = TokComma : lexer cs
lexer (c : cs)
  | isSpace c = lexer cs
  | isDigit c = lexNum (c : cs)
  | isAlpha c = lexWord (c : cs)
  | otherwise = error ("Erro léxico: caractere inválido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of
  (numStr, rest) -> TokNum (read numStr) : lexer rest

-- Lê uma palavra inteira e decide se é palavra reservada ou variável
lexWord :: String -> [Token]
lexWord cs = case span isAlphaNum cs of
  (word, rest) -> keyword word : lexer rest

keyword :: String -> Token
keyword "true" = TokBool True
keyword "false" = TokBool False
keyword "if" = TokIf
keyword "then" = TokThen
keyword "else" = TokElse
keyword "let" = TokLet
keyword "in" = TokIn
keyword "Int" = TokTInt
keyword "Bool" = TokTBool
keyword "nil" = TokNil
keyword "head" = TokHead
keyword "tail" = TokTail
keyword "isEmpty" = TokIsEmpty
keyword name = TokVar name
