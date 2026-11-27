{-# OPTIONS_GHC "-Wno-orphans" #-}

-- | Средствами Haskell можно сделать задание синтаксических
-- деревьев учебного языка более простым и привычным.
module Embedding where

import Syntax
import Data.Proxy
import GHC.OverloadedLabels
import GHC.TypeLits

unit :: LaExpr
unit = LaUnit

c :: Int -> LaExpr
c = LaConst

v :: LaName -> LaExpr
v = LaVar

infixl 6 .+
infixl 6 .-
infixl 7 .*
infixl 7 ./
infix 4 .<
infix 4 .<=
infix 4 .==
(.+), (.-), (.*), (./), (.<), (.<=), (.==) :: LaExpr -> LaExpr -> LaExpr
(.+) = LaBinOp LaPlus
(.-) = LaBinOp LaMinus
(.*) = LaBinOp LaMult
(./) = LaBinOp LaDiv
(.<) = LaBinOp LaLt
(.<=) = LaBinOp LaLe
(.==) = LaBinOp LaEq

instance Num LaExpr where
  (+) = LaBinOp LaPlus
  (-) = LaBinOp LaMinus
  (*) = LaBinOp LaMult
  negate e = (-1) * e
  abs = undefined
  signum = undefined
  fromInteger = LaConst . fromInteger

instance KnownSymbol name => IsLabel name LaName where
  fromLabel = symbolVal $ Proxy @name

instance KnownSymbol name => IsLabel name LaExpr where
  fromLabel = LaVar $ fromLabel @name

-- ; нельзя использовать как кастомный оператор.
infixl 1 .:
(.:) :: LaExpr -> LaExpr -> LaExpr
(.:) = LaSeq

infix 2 .:=
(.:=) :: LaName -> LaExpr -> LaExpr
(.:=) = LaAssign

infixl 9 @
(@) :: LaExpr -> LaExpr -> LaExpr
(@) = LaApp

lam :: LaName -> LaExpr -> LaExpr
lam = LaLam

if_ :: LaExpr -> LaExpr -> LaExpr -> LaExpr
if_ = LaIf

while :: LaExpr -> LaExpr -> LaExpr
while = LaWhile

break :: LaExpr
break = LaBreak

continue :: LaExpr
continue = LaContinue

gen :: LaExpr -> LaExpr
gen = LaGen

yield :: LaExpr -> LaExpr
yield = LaYield

next :: LaExpr -> LaExpr
next = LaNext

spawn :: LaExpr -> LaExpr
spawn = LaSpawn

suspend :: LaExpr
suspend = LaSuspend
