module TypeChecker where

import Lexer

-- Contexto de tipagem: associa cada variável ao seu tipo
type Ctx = [(Id, Ty)]

lookupType :: Id -> Ctx -> Either String Ty
lookupType x ctx = case lookup x ctx of
  Just t -> Right t
  Nothing -> Left $ "Variável não declarada: " ++ x

inferType :: Ctx -> Expr -> Either String Ty
-- literais
inferType _ (Num _) = Right TInt
inferType _ (Boolean _) = Right TBool
-- aritméticos: Int x Int -> Int
inferType ctx (Sum e1 e2) = binary ctx "+" TInt TInt e1 e2
inferType ctx (Sub e1 e2) = binary ctx "-" TInt TInt e1 e2
inferType ctx (Mult e1 e2) = binary ctx "*" TInt TInt e1 e2
inferType ctx (Div e1 e2) = binary ctx "/" TInt TInt e1 e2
-- relacionais: Int x Int -> Bool
inferType ctx (Equal e1 e2) = binary ctx "==" TInt TBool e1 e2
inferType ctx (NotEqual e1 e2) = binary ctx "!=" TInt TBool e1 e2
inferType ctx (Less e1 e2) = binary ctx "<" TInt TBool e1 e2
inferType ctx (Greater e1 e2) = binary ctx ">" TInt TBool e1 e2
inferType ctx (LessEq e1 e2) = binary ctx "<=" TInt TBool e1 e2
inferType ctx (GreaterEq e1 e2) = binary ctx ">=" TInt TBool e1 e2
-- booleanos: Bool x Bool -> Bool
inferType ctx (And e1 e2) = binary ctx "&&" TBool TBool e1 e2
inferType ctx (Or e1 e2) = binary ctx "||" TBool TBool e1 e2
inferType ctx (Not e) = do
  t <- inferType ctx e
  if t == TBool
    then Right TBool
    else Left "'!' exige um booleano"
-- condicional
inferType ctx (If e1 e2 e3) = do
  tCond <- inferType ctx e1
  tThen <- inferType ctx e2
  tElse <- inferType ctx e3
  if tCond /= TBool
    then Left "a condição do 'if' deve ser booleana"
    else
      if tThen /= tElse
        then Left "os ramos do 'if' devem ter o mesmo tipo"
        else Right tThen
-- cálculo lambda
inferType ctx (Var x) = lookupType x ctx
inferType ctx (Lam x tArg body) = do
  tBody <- inferType ((x, tArg) : ctx) body
  return (TFun tArg tBody)
inferType ctx (App e1 e2) = do
  tFun <- inferType ctx e1
  tArg <- inferType ctx e2
  case tFun of
    TFun tIn tOut ->
      if tIn == tArg
        then Right tOut
        else Left $ "tipo de argumento incorreto. Esperado: " ++ show tIn ++ " Recebido: " ++ show tArg
    _ -> Left "tentativa de aplicar algo que não é função"
-- let: o tipo de x é o tipo de e1
inferType ctx (Let x e1 e2) = do
  t1 <- inferType ctx e1
  inferType ((x, t1) : ctx) e2
-- listas: todos os elementos têm o mesmo tipo
inferType _ (Nil t) = Right (TList t)
-- último elemento de uma lista literal: o tipo da lista vem dele
inferType ctx (Cons h ListEnd) = TList <$> inferType ctx h
inferType ctx (Cons h t) = do
  tHead <- inferType ctx h
  tTail <- inferType ctx t
  if tTail == TList tHead
    then Right tTail
    else Left $ "lista com tipos incompatíveis. Elemento: " ++ show tHead ++ " Cauda: " ++ show tTail
-- ListEnd só é criado pelo parser dentro de um Cons (caso tratado acima)
inferType _ ListEnd = Left "fim de lista fora de uma lista"
inferType ctx (Head e) = do
  t <- inferType ctx e
  case t of
    TList tElem -> Right tElem
    _ -> Left "'head' exige uma lista"
inferType ctx (Tail e) = do
  t <- inferType ctx e
  case t of
    TList _ -> Right t
    _ -> Left "'tail' exige uma lista"
inferType ctx (IsEmpty e) = do
  t <- inferType ctx e
  case t of
    TList _ -> Right TBool
    _ -> Left "'isEmpty' exige uma lista"

-- Regra comum aos operadores binários:
-- os dois operandos devem ter o tipo tArg e o resultado tem o tipo tRes
binary :: Ctx -> String -> Ty -> Ty -> Expr -> Expr -> Either String Ty
binary ctx op tArg tRes e1 e2 = do
  t1 <- inferType ctx e1
  t2 <- inferType ctx e2
  if t1 == tArg && t2 == tArg
    then Right tRes
    else Left $ "'" ++ op ++ "' exige dois operandos do tipo " ++ show tArg

typecheck :: Expr -> Expr
typecheck e = case inferType [] e of
  Right _ -> e
  Left err -> errorWithoutStackTrace ("Erro de tipo: " ++ err)
