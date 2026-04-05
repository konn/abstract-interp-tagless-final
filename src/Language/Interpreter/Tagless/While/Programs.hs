module Language.Interpreter.Tagless.While.Programs (
  module Language.Interpreter.Tagless.While.Programs,
) where

import Language.Interpreter.Tagless.While.Class (While (..))

prog1 :: (While lang) => Com lang
prog1 =
  begin
    [ assignX (konst 2)
    , assignY (konst 0)
    , while (x .<. konst 10) $
        begin
          [ assignY (x .+. y)
          , assignX (x .+. konst 1)
          ]
    ]

addAll :: (While lang) => [Int] -> Com lang
addAll xs = begin $ map (\i -> assignX (x .+. konst i)) xs

sumToN :: (While lang) => Int -> Com lang
sumToN n =
  begin
    [ assignX (konst 0)
    , assignY (konst 1)
    , while (y .<. konst (n + 1)) $
        begin
          [ assignX (x .+. y)
          , assignY (y .+. konst 1)
          ]
    ]

nonTerm :: (While lang) => Com lang
nonTerm = while true skip
