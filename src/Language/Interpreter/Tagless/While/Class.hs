{-# LANGUAGE TypeFamilies #-}

module Language.Interpreter.Tagless.While.Class (
  While (..),
  (-.),
  AsWhile (..),
) where

class While lang where
  data AExp lang
  data BExp lang
  data Com lang
  konst :: Int -> AExp lang
  x, y, z :: AExp lang
  (.+.) :: AExp lang -> AExp lang -> AExp lang
  neg :: AExp lang -> AExp lang
  (.<.) :: AExp lang -> AExp lang -> BExp lang
  true :: BExp lang
  not_ :: BExp lang -> BExp lang
  (.&&.) :: BExp lang -> BExp lang -> BExp lang

  assignX :: AExp lang -> Com lang
  assignY :: AExp lang -> Com lang
  assignZ :: AExp lang -> Com lang
  skip :: Com lang
  begin :: [Com lang] -> Com lang
  if_ :: BExp lang -> Com lang -> Com lang -> Com lang
  while :: BExp lang -> Com lang -> Com lang

infixl 6 .+.

infixr 3 .&&.

infix 4 .<.

(-.) :: (While lang) => AExp lang -> AExp lang
(-.) = neg

newtype AsWhile a = AsWhile a

instance (While lang) => Num (AsWhile (AExp lang)) where
  fromInteger = AsWhile . konst . fromIntegral
  AsWhile a + AsWhile b = AsWhile (a .+. b)
  negate (AsWhile a) = AsWhile (neg a)
  _ * _ = error "Multiplication is not supported for ByWhile"
  abs = error "abs is not supported for ByWhile"
  signum = error "signum is not supported for ByWhile"
