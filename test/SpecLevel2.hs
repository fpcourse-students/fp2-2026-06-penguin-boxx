module SpecLevel2 where

import Control.Exception (ErrorCall)
import Prelude hiding (break)
import Embedding
import Examples
import Semantics
import Syntax
import Test.Prelude

tests :: NamedTests
tests = nameTests 2 [testFunctions, testWhile, testSplit]

testFunctions :: Test
testFunctions = TestList
  [ TestCase $ assertEqual "function smoke" (LaNum 42) $
      eval $ (lam #x $ 1 .+ #x) @ 41
  , TestCase $ assertEqual "lexical bindings" (LaNum 42) $
      eval $ (lam #x $ lam #y $ #x .+ #y) @ 1 @ 41
  , TestCase $ assertThrows @ErrorCall $
      show $ eval $ (lam #x $ lam #y #y) @ 1 @ #x
  , TestCase $ assertEqual "closure" (LaNum 42) $
      eval $ lam #x (lam #x (lam #_ #x) @ 42) @ 100500 @ 0
  , TestCase $ assertEqual "rebind free" (LaNum 42) $
      eval $ (lam #x $ lam #x $ #x) @ 1 @ 42
  , TestCase $ assertEqual "окружение определения и возврат к вызывающему" (LaNum 47) $ eval $
      #x .:= 5 .: #f .:= lam #_ #x .: #x .:= 42 .: (#f @ unit) + #x
  , TestCase $ assertEqual "displacement works" (LaNum 400) $
      eval $ displacement @ 50 @ 30 @ 2
  , propertyToTest "functional factorial" \(NonNegative (Small n)) ->
      eval (fac @ c n) === LaNum (product [1..n])
  ]

testWhile :: Test
testWhile = TestList
  [ TestCase $ assertEqual "break works" (LaNum 42) $ eval $
      while 1 break .:
      42
  , TestCase $ assertEqual "break" (LaNum 55) $ eval $
      #res .:= 0 .:
      #i .:= 0 .:
      while (#i .<= 11) (
        if_ (#i .<= 10) 0 break .:
        #res .:= #res .+ #i .:
        #i .:= #i .+ 1
      ) .:
      #res
  , TestCase $ assertEqual "nested break inner" (LaNum 56) $ eval $
      #i .:= 0 .:
      #j .:= 0 .:
      while (#i .< 10) (
        while 1 (
          if_ (#j .== 5) break 0 .:
          #i .:= #i .+ 10 .:
          #j .:= #j .+ 1
        ) .:
        #i .:= #i .+ 1
      ) .:
      #i .+ #j
  , TestCase $ assertEqual "nested break outer" (LaNum 6) $ eval $
    #i .:= 0 .:
    #j .:= 0 .:
    while (#i .< 10) (
      if_ (#j .== 5) break 0 .:
      while (#j .< 5) (
        #j .:= #j .+ 1
      ) .:
      #i .:= #i .+ 1
    ) .:
    #i .+ #j
  , TestCase $ assertEqual "continue" (LaNum 50) $ eval $
      #res .:= 0 .:
      #i .:= 0 .:
      while (#i .<= 10) (
        if_ (#i .== 5) (
          #i .:= #i .+ 1 .:
          continue
        ) 0 .:
        #res .:= #res .+ #i .:
        #i .:= #i .+ 1
      ) .:
      #res
  ]

testSplit :: Test
testSplit = TestList
  [ TestCase $ assertEqual "ближайшая граница и порядок фреймов"
      (Just ([Yield, Seq 1], 7, [Seq 2, StopGen 8])) $
      splitWith stop [Yield, Seq 1, StopGen 7, Seq 2, StopGen 8]
  , TestCase $ assertEqual "граница на вершине" (Just ([], 3, [])) $
      splitWith stop [StopGen 3]
  , TestCase $ assertEqual "граница отсутствует" Nothing $ splitWith stop [Yield]
  , TestCase $ assertEqual "произвольный распознаватель" (Just ([Next], "x", [])) $
      splitWith (\case Assign name -> Just name; _ -> Nothing) [Next, Assign "x"]
  ]
  where
    stop = \case
      StopGen addr -> Just addr
      _ -> Nothing
