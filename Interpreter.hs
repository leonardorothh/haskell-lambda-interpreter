module Interpreter where

import Lexer

-- Um valor é uma expressão que não pode mais ser reduzida
isValue :: Expr -> Bool
isValue (Num _) = True
isValue (Boolean _) = True
isValue (Lam _ _ _) = True
isValue (Nil _) = True
isValue ListEnd = True
isValue (Cons h t) = isValue h && isValue t
isValue _ = False

-- subst e x v  ->  e[x := v]
-- Não há captura de variáveis: só avaliamos programas fechados e nunca
-- reduzimos dentro de um lambda, então v nunca tem variáveis livres.
subst :: Expr -> Id -> Expr -> Expr
subst (Var y) x v
  | x == y = v
  | otherwise = Var y
subst (Lam y t body) x v
  | x == y = Lam y t body -- x está ligado, não substitui
  | otherwise = Lam y t (subst body x v)
subst (Let y e1 e2) x v
  | x == y = Let y (subst e1 x v) e2 -- o novo x só vale em e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v)
subst (Sum e1 e2) x v = Sum (subst e1 x v) (subst e2 x v)
subst (Sub e1 e2) x v = Sub (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Div e1 e2) x v = Div (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (NotEqual e1 e2) x v = NotEqual (subst e1 x v) (subst e2 x v)
subst (Less e1 e2) x v = Less (subst e1 x v) (subst e2 x v)
subst (Greater e1 e2) x v = Greater (subst e1 x v) (subst e2 x v)
subst (LessEq e1 e2) x v = LessEq (subst e1 x v) (subst e2 x v)
subst (GreaterEq e1 e2) x v = GreaterEq (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v = Or (subst e1 x v) (subst e2 x v)
subst (Not e) x v = Not (subst e x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Cons h t) x v = Cons (subst h x v) (subst t x v)
subst (Head e) x v = Head (subst e x v)
subst (Tail e) x v = Tail (subst e x v)
subst (IsEmpty e) x v = IsEmpty (subst e x v)
subst e@(Num _) _ _ = e
subst e@(Boolean _) _ _ = e
subst e@(Nil _) _ _ = e
subst ListEnd _ _ = ListEnd

-- Semântica de pequeno passo: Nothing significa que não há passo a dar
step :: Expr -> Maybe Expr
-- aritméticos
step (Sum e1 e2) = arith Sum (+) e1 e2
step (Sub e1 e2) = arith Sub (-) e1 e2
step (Mult e1 e2) = arith Mult (*) e1 e2
step (Div (Num _) (Num 0)) = runtimeError "divisão por zero"
step (Div e1 e2) = arith Div div e1 e2
-- relacionais
step (Equal e1 e2) = compareNums Equal (==) e1 e2
step (NotEqual e1 e2) = compareNums NotEqual (/=) e1 e2
step (Less e1 e2) = compareNums Less (<) e1 e2
step (Greater e1 e2) = compareNums Greater (>) e1 e2
step (LessEq e1 e2) = compareNums LessEq (<=) e1 e2
step (GreaterEq e1 e2) = compareNums GreaterEq (>=) e1 e2
-- booleanos (curto-circuito: o lado direito só é avaliado se necessário)
step (And (Boolean False) _) = Just (Boolean False)
step (And (Boolean True) e2) = Just e2
step (And e1 e2) = (\e1' -> And e1' e2) <$> step e1
step (Or (Boolean True) _) = Just (Boolean True)
step (Or (Boolean False) e2) = Just e2
step (Or e1 e2) = (\e1' -> Or e1' e2) <$> step e1
step (Not (Boolean b)) = Just (Boolean (not b))
step (Not e) = Not <$> step e
-- condicional
step (If (Boolean True) e2 _) = Just e2
step (If (Boolean False) _ e3) = Just e3
step (If e1 e2 e3) = (\e1' -> If e1' e2 e3) <$> step e1
-- cálculo lambda: beta-redução em ordem normal (o argumento não é avaliado antes)
step (App (Lam x _ body) arg) = Just (subst body x arg)
step (App e1 e2) = (\e1' -> App e1' e2) <$> step e1
-- let: segue a mesma estratégia da aplicação
step (Let x e1 e2) = Just (subst e2 x e1)
-- listas: avalia primeiro a cabeça e depois a cauda
step (Cons h t)
  | not (isValue h) = (\h' -> Cons h' t) <$> step h
  | otherwise = Cons h <$> step t
step (Head (Nil _)) = runtimeError "head de lista vazia"
step (Head ListEnd) = runtimeError "head de lista vazia"
step (Head l@(Cons h _))
  | isValue l = Just h
step (Head e) = Head <$> step e
step (Tail (Nil _)) = runtimeError "tail de lista vazia"
step (Tail ListEnd) = runtimeError "tail de lista vazia"
step (Tail l@(Cons _ t))
  | isValue l = Just t
step (Tail e) = Tail <$> step e
step (IsEmpty (Nil _)) = Just (Boolean True)
step (IsEmpty ListEnd) = Just (Boolean True)
step (IsEmpty l@(Cons _ _))
  | isValue l = Just (Boolean False)
step (IsEmpty e) = IsEmpty <$> step e
-- valores e variáveis não reduzem
step _ = Nothing

-- Operador sobre dois inteiros: computa se ambos são números;
-- senão reduz o da esquerda e depois o da direita
binaryNum :: (Expr -> Expr -> Expr) -> (Int -> Int -> Expr) -> Expr -> Expr -> Maybe Expr
binaryNum _ f (Num n1) (Num n2) = Just (f n1 n2)
binaryNum con _ (Num n1) e2 = con (Num n1) <$> step e2
binaryNum con _ e1 e2 = (\e1' -> con e1' e2) <$> step e1

arith :: (Expr -> Expr -> Expr) -> (Int -> Int -> Int) -> Expr -> Expr -> Maybe Expr
arith con op = binaryNum con (\a b -> Num (op a b))

compareNums :: (Expr -> Expr -> Expr) -> (Int -> Int -> Bool) -> Expr -> Expr -> Maybe Expr
compareNums con op = binaryNum con (\a b -> Boolean (op a b))

runtimeError :: String -> a
runtimeError msg = errorWithoutStackTrace ("Erro de execução: " ++ msg)

-- Traço completo da execução (útil para demonstrar no GHCi)
execute :: Expr -> [Expr]
execute e = case step e of
  Nothing -> [e]
  Just e' -> e : execute e'

-- Reduz até chegar a um valor
eval :: Expr -> Expr
eval e = maybe e eval (step e)

-- Converte um valor para texto
pretty :: Expr -> String
pretty (Num n) = show n
pretty (Boolean True) = "true"
pretty (Boolean False) = "false"
pretty (Lam _ _ _) = "<função>"
pretty (Nil _) = "[]"
pretty ListEnd = "[]"
pretty l@(Cons _ _) = "[" ++ commas (elements l) ++ "]"
  where
    elements (Cons h t) = pretty h : elements t
    elements _ = []
    commas = foldr1 (\a b -> a ++ ", " ++ b)
pretty e = show e
