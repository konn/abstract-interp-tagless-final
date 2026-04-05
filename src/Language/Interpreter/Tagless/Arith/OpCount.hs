{-# LANGUAGE DerivingStrategies #-}

module Language.Interpreter.Tagless.Arith.OpCount (OpCount (..)) where

import Language.Interpreter.Tagless.Arith.Class

newtype OpCount = OpCount {runOpCount :: Int}
  deriving newtype (Num, Show, Eq, Ord, Real, Enum, Integral)

instance ArithExp OpCount where
  const _ = 0
  plus c1 c2 = c1 + c2 + 1
  mult c1 c2 = c1 + c2 + 1
