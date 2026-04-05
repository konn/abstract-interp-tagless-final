module Language.Interpreter.Concrete.Arith.AST where

data Exp = Const Int | Plus Exp Exp | Mult Exp Exp
  deriving (Show, Eq)

eval :: Exp -> Int
eval (Const n) = n
eval (Plus e1 e2) = eval e1 + eval e2
eval (Mult e1 e2) = eval e1 * eval e2
