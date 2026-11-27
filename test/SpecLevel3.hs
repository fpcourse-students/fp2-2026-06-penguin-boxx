module SpecLevel3 where

import Prelude hiding (break)
import Embedding
import Examples
import Semantics
import Test.Prelude

tests :: NamedTests
tests = nameTests 3 [testCoroutines]

testCoroutines :: Test
testCoroutines = TestList
  [ TestCase $ assertEqual "coroutines work" 4020 concurrency
  , TestCase $ assertEqual "родитель восстанавливает x" (LaNum 10) $ eval $
      #x .:= 10 .: spawn (#x .:= 20) .: #x
  , TestCase $ assertEqual "ребёнок видит исходное окружение и свою запись после suspend"
      (LaNum 20) $ eval $
        #x .:= 10 .: spawn (#x .:= #x + 10 .: suspend .: #x) .: #x .:= 100
  , TestCase $ assertEqual "родитель после suspend снова видит 10" (LaNum 10) $ eval $
      #x .:= 10 .: spawn (#x .:= 20 .: suspend .: #x) .: suspend .: #x
  , TestCase $ assertEqual "suspend без соседей" LaUnitValue $ eval suspend
  , TestCase $ assertEqual "FIFO при завершении" (LaNum 20) $ eval $
      spawn (spawn 30 .: 20) .: 10
  , TestCase $ assertEqual "suspend ставит активную корутину в хвост" (LaNum 30) $ eval $
      spawn (spawn (suspend .: 30) .: 20) .: 10
  ]
