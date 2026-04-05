{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.Interpreter.Tagless.Arith.Textual (Textual (..)) where

import Data.String (IsString)
import Language.Interpreter.Tagless.Arith.Class

newtype Textual = Textual {runTextual :: String}
  deriving newtype (Show, Eq, Ord, Semigroup, Monoid, IsString)

instance ArithExp Textual where
  const = Textual . show
  plus e1 e2 = "(" <> e1 <> " + " <> e2 <> ")"
  mult e1 e2 = "(" <> e1 <> " * " <> e2 <> ")"
