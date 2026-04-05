{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeData #-}

module Language.Interpreter.Tagless.While.AbsInt (
  SignAnalysis,
  AbsInt (..),
  AbsBool (..),
  Semilattice (..),
  State,
  AExp (..),
  BExp (..),
  Com (..),
  run,
  botSt,
  isBot,
  initSt,
  analyze,
) where

import Data.Coerce (coerce)
import Data.Function ((&))
import Language.Interpreter.Tagless.While.Class

type data SignAnalysis

data AbsInt = Bot | Neg | Zero | Pos | Top
  deriving (Show, Eq)

class Semilattice a where
  infixr 2 ⊔
  (⊔) :: a -> a -> a

instance Semilattice AbsInt where
  Bot ⊔ d = d
  d ⊔ Bot = d
  Neg ⊔ Neg = Neg
  Neg ⊔ _ = Top
  _ ⊔ Neg = Top
  Zero ⊔ Zero = Zero
  Zero ⊔ _ = Top
  _ ⊔ Zero = Top
  Pos ⊔ Pos = Pos
  Pos ⊔ _ = Top
  _ ⊔ Pos = Top
  Top ⊔ _ = Top

plus :: AbsInt -> AbsInt -> AbsInt
plus Bot _ = Bot
plus _ Bot = Bot
plus Neg Neg = Neg
plus Neg Zero = Neg
plus Neg Pos = Top
plus Neg Top = Top
plus Pos Neg = Top
plus Pos Zero = Pos
plus Pos Pos = Pos
plus Pos Top = Top
plus Zero a = a
plus Top _ = Top

fromI :: Int -> AbsInt
fromI i
  | i > 0 = Pos
  | i < 0 = Neg
  | otherwise = Zero

ng :: AbsInt -> AbsInt
ng Bot = Bot
ng Neg = Pos
ng Zero = Zero
ng Pos = Neg
ng Top = Top

data AbsBool = Tt | Ff | BotB | TopB
  deriving (Show, Eq, Ord)

instance Semilattice AbsBool where
  BotB ⊔ d = d
  d ⊔ BotB = d
  Tt ⊔ Tt = Tt
  Ff ⊔ Ff = Ff
  _ ⊔ _ = TopB

band :: AbsBool -> AbsBool -> AbsBool
band Tt Tt = Tt
band Ff _ = Ff
band _ Ff = Ff
band _ _ = TopB

bnot :: AbsBool -> AbsBool
bnot Tt = Ff
bnot Ff = Tt
bnot BotB = BotB
bnot TopB = TopB

data State = State {_x, _y, _z :: AbsInt}
  deriving (Show, Eq)

botSt :: State
botSt = State Bot Bot Bot

isBot :: State -> Bool
isBot (State Bot _ _) = True
isBot (State _ Bot _) = True
isBot (State _ _ Bot) = True
isBot _ = False

lt :: AbsInt -> AbsInt -> AbsBool
lt Bot _ = BotB
lt _ Bot = BotB
lt Top _ = TopB
lt _ Top = TopB
lt Neg Neg = TopB
lt Neg Zero = Tt
lt Neg Pos = Tt
lt Zero Neg = Ff
lt Zero Zero = Ff
lt Zero Pos = Tt
lt Pos Neg = Ff
lt Pos Zero = Ff
lt Pos Pos = TopB

instance Semilattice State where
  s1 ⊔ s2 = State (s1._x ⊔ s2._x) (s1._y ⊔ s2._y) (s1._z ⊔ s2._z)

run :: State -> Com SignAnalysis -> State
run = coerce $ (&) @_ @State @State

instance While SignAnalysis where
  newtype AExp SignAnalysis = AExp {appAE :: State -> AbsInt}
  newtype BExp SignAnalysis = BExp {appBE :: State -> AbsBool}
  newtype Com SignAnalysis = Com {appC :: State -> State}

  AExp f .+. AExp g = AExp $ \s -> plus (f s) (g s)
  neg (AExp f) = AExp $ \s -> ng (f s)
  konst i = AExp $ \s -> if isBot s then Bot else fromI i

  AExp f .<. AExp g = BExp $ \s -> lt (f s) (g s)
  true = BExp $ \_ -> Tt
  not_ (BExp f) = BExp $ \s -> bnot (f s)
  BExp f .&&. BExp g = BExp $ \s -> band (f s) (g s)

  assignX (AExp f) = Com $ \s -> s {_x = f s}
  assignY (AExp f) = Com $ \s -> s {_y = f s}
  assignZ (AExp f) = Com $ \s -> s {_z = f s}

  x = AExp $ \s -> s._x
  y = AExp $ \s -> s._y
  z = AExp $ \s -> s._z

  skip = Com id

  begin cs = Com $ \s -> foldl' (flip (.appC)) s cs
  if_ (BExp b) (Com cThen) (Com cElse) = Com $ \s -> case b s of
    BotB -> botSt
    Tt -> cThen s
    Ff -> cElse s
    TopB -> cThen s ⊔ cElse s

  while (BExp b) (Com c) = Com \s0 ->
    let loop s =
          let s'' = case b s of
                BotB -> s
                Ff -> s
                Tt -> s ⊔ c s
                TopB -> s ⊔ c s
           in if s'' == s then s else loop s''
        s' = loop s0
     in case b s' of
          BotB -> botSt
          Tt -> botSt
          Ff -> s'
          TopB -> s'

initSt :: State
initSt = State Zero Zero Zero

analyze :: Com SignAnalysis -> State
analyze = run initSt

deriving via AsWhile (AExp SignAnalysis) instance Num (AExp SignAnalysis)
