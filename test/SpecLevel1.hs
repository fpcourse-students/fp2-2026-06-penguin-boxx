module SpecLevel1 where

import Control.Monad (foldM)
import Prelude hiding (break)
import Embedding
import Examples
import Semantics
import Syntax
import Test.Prelude

tests :: NamedTests
tests = nameTests 1 [testTrace, testArithmetic, testGenerators]

testTrace :: Test
testTrace = TestList
  [ propertyToTest "в фокусе находится последний операнд" \x y z ->
      fst (atLastOperand x y z) === c z
  , propertyToTest "стек с готовыми левыми операндами восстанавливает исходный терм" \x y z ->
      let (focus, frames) = atLastOperand x y z in
      foldM plugRight focus frames === Just (c x - (c y + c z))
  ]
  where
    plugRight hole = \case
      BinOpR op (LaNum value) -> Just (LaBinOp op (c value) hole)
      _ -> Nothing

testArithmetic :: Test
testArithmetic = TestList
  [ TestCase $ assertEqual "вложенное вычитание" (LaNum 11) $ eval (15 - (6 - 2))
  , TestCase $ assertEqual "эффекты слева направо и ровно по разу" (LaNum 7) $ eval $
      #x .:= 0 .:
      (#x .:= #x + 1 .: 10) - (#x .:= #x + 2 .: #x)
  , propertyToTest "порядок значений" \(Small x) (Small y) ->
      eval (c x - c y) === LaNum (x - y)
  , testImperative
  , testOrdinaryWhile
  ]

testImperative :: Test
testImperative = TestList
  [ TestCase $ assertEqual "seq" (LaNum 2) $ eval (1 .: 5 - 3)
  , TestCase $ assertEqual "x + y" (LaNum 42) $ eval $
      #x .:= 20 .:
      #y .:= 22 .:
      #x + #y
  , TestCase $ assertEqual "assignment associative" (LaNum 2) $ eval $
      #x .:= 1 .:
      (#x .:= #x + 1 .:
      #x)
  , TestCase $ assertEqual "assign assign" (LaNum 42) $ eval $
      #x .:= (#y .:= 40 .: #y + 2) .:
      #x
  , TestCase $ assertEqual "global state" (LaNum 42) $ eval $
      #x .:= (#y .:= 21 .: #y) .:
      #x + #y
  , TestCase $ assertEqual "mutations" (LaNum 42) $ eval $
      #x .:= 1 .:
      #y .:= 2 .:
      #x .:= #x + 19 .:
      #y .:= #y + 20 .:
      #x + #y
  , TestCase $ assertEqual "redef" (LaNum 2) $ eval $
      #x .:= 1 .:
      #x .:= #x * 2 .:
      #x
  , TestCase $ assertEqual "effects with binops" (LaNum 42) $ eval $
      #y .:= (#x .:= 22 .: 20) .:
      #x + #y
  , TestCase $ assertEqual "effects with if" (LaNum 42) $ eval $
      #y .:= if_ (#x .:= 22 .: #x) 20 unit .:
      #x + #y
  , TestCase $ assertEqual "if and assignment" (LaNum 42) $ eval $
      #x .:= 1 .:
      if_ (#x .== 2) (#x .:= 3) (#x .:= 42) .:
      #x
  ]

testOrdinaryWhile :: Test
testOrdinaryWhile = TestList
  [ TestCase $ assertEqual "while (0)" (LaNum 42) $ eval $
      #x .:= 40 + 2 .:
      #cond .:= 0 .:
      while #cond (#x .:= 1) .:
      #x
  , TestCase $ assertEqual "while (...)" (LaNum 55) $ eval $
      #res .:= 0 .:
      #i .:= 0 .:
      while (#i .<= 10) (
        #res .:= #res .+ #i .:
        #i .:= #i .+ 1
      ) .:
      #res
  , TestCase $ assertEqual "effects with while" (LaNum 42) $ eval $
      while (#x .:= 40 + 2 .: 0) unit .:
      #x
  , propertyToTest "imperative factorial" \(NonNegative (Small n)) ->
      fac' n === product [1..n]
  ]

testGenerators :: Test
testGenerators = TestList
  [ TestCase $ assertEqual "empty generator" (LaNum 0) $ eval $
      next (gen (yield (next (gen 1))))
  , TestCase $ assertEqual "empty generator many next" (LaNum 0) $ eval $
      #g .:= gen (yield 1) .:
      next #g .:
      next #g .+ next #g .+ next #g
  , TestCase $ assertEqual "yield works" (LaNum 3) $ eval $
      #g .:= gen (
        yield 1 .:
        yield 2
      ) .:
      next #g .+ next #g
  , TestCase $ assertEqual "lexical binding" (LaNum 45) $ eval $
      #x .:= 1 .:
      #g .:= gen (
        yield #x .:
        #x .:= #x .+ 1 .:
        yield #x
      ) .:
      #x .:= 42 .:
      next #g .+ next #g .+ #x
  , TestCase $ assertEqual "два yield и два запроса после конца"
      (map LaNum [4, 5, 0, 0]) [eval (pairAt n) | n <- [1..4]]
  , TestCase $ assertEqual "хвост исчерпанного генератора выполняется один раз"
      (LaNum 8) (eval endOnce)
  , TestCase $ assertEqual "yield при возобновлении получает unit" LaUnitValue $ eval $
      #g .:= gen (yield (yield 7)) .: next #g .: next #g
  , TestCase $ assertEqual "внутренний yield возвращает управление внешнему генератору"
      (LaNum 17) $ eval $
        #outer .:= gen (yield (next (gen (yield 7)) + 10)) .: next #outer
  , TestCase $ assertEqual "ноль можно выдать до конца" (LaNum 5) $ eval $
      #g .:= gen (yield 0 .: yield 5) .: next #g .: next #g
  , TestCase $ assertEqual "создание сохраняет тело до первого запроса" (LaNum 9) $ eval $
      #g .:= gen (yield 9 .: yield 3) .: gen (next #g) .: next #g
  , TestCase $ assertEqual "generators" 55 $ sumUpTo 10
  ]
