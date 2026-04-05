module Language.Interpreter.Tagless.Arith.Class (ArithExp (..)) where

class ArithExp exp where
  const :: Int -> exp
  plus :: exp -> exp -> exp
  mult :: exp -> exp -> exp
