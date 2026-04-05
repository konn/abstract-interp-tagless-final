{-# LANGUAGE DerivingStrategies #-}

module Language.Interpreter.Tagless.Arith.Eval (Eval (..)) where

import Language.Interpreter.Tagless.Arith.Class

newtype Eval = Eval {runEval :: Int}
  deriving newtype (Show, Eq, Ord, Num, Enum, Real, Integral)

instance ArithExp Eval where
  const = Eval
  plus = (+)
  mult = (*)