{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoFieldSelectors #-}

module Language.Interpreter.Tagless.While.Eval (
  Eval,
  EvalState (..),
  BExp (..),
  AExp (..),
  Com (..),
  run,
) where

import Data.Coerce (coerce)
import Data.Function ((&))
import Language.Interpreter.Tagless.While.Class

data EvalState = EvalState {x, y, z :: !Int}
  deriving (Show, Eq)

type data Eval

run :: EvalState -> Com Eval -> EvalState
run = coerce $ (&) @_ @EvalState @EvalState

instance While Eval where
  newtype BExp Eval = BExp {appB :: EvalState -> Bool}
  newtype AExp Eval = AExp {appA :: EvalState -> Int}
  newtype Com Eval = Com {appC :: EvalState -> EvalState}

  konst i = AExp $ \_ -> i
  x = AExp $ \s -> s.x
  y = AExp $ \s -> s.y
  z = AExp $ \s -> s.z
  AExp f .+. AExp g = AExp $ \s -> f s + g s
  neg (AExp f) = AExp $ \s -> -f s

  AExp f .<. AExp g = BExp $ \s -> f s < g s
  true = BExp $ \_ -> True
  not_ (BExp f) = BExp $ \s -> not (f s)
  BExp f .&&. BExp g = BExp $ \s -> f s && g s

  assignX (AExp f) = Com $ \s -> s {x = f s}
  assignY (AExp f) = Com $ \s -> s {y = f s}
  assignZ (AExp f) = Com $ \s -> s {z = f s}
  skip = Com id
  begin cs = Com $ \s -> foldl' (flip (.appC)) s cs

  if_ (BExp b) (Com c1) (Com c2) = Com $ \s -> if b s then c1 s else c2 s

  while (BExp b) (Com c) = Com $ \s ->
    let go s'
          | b s' = go (c s')
          | otherwise = s'
     in go s

deriving via AsWhile (AExp Eval) instance Num (AExp Eval)
