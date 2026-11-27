-- | Интерпретатор с явным продолжением в виде стека фреймов.
module Semantics where

import MetaUtils (todo)
import Data.List qualified as List
import Data.Map (Map, (!?))
import Data.Map qualified as Map
import GHC.Stack
import Syntax

-- | Значения мини-языка.
data LaValue
  = LaUnitValue
  | LaNum Int
  | LaRef LaAddr
  | LaClosure LaEnv LaName LaExpr
  deriving stock Eq

instance Show LaValue where
  show = \case
    LaUnitValue -> "unit"
    LaNum value -> show value
    LaRef addr -> "$" <> show addr
    LaClosure env name body ->
      "(" <> show (LaLam name body) <> " | " <> show env <> ")"

unpackNum :: HasCallStack => LaValue -> Int
unpackNum = \case
  LaNum value -> value
  other -> error $ "TYPE_ERROR: Expected number, got " <> show other

unpackRef :: HasCallStack => LaValue -> LaAddr
unpackRef = \case
  LaRef ref -> ref
  other -> error $ "TYPE_ERROR: Expected ref, got " <> show other

unpackClosure :: HasCallStack => LaValue -> (LaEnv, LaName, LaExpr)
unpackClosure = \case
  LaClosure env name body -> (env, name, body)
  other -> error $ "TYPE_ERROR: Expected function, got " <> show other


-- | Локальное состояние.
type LaEnv = Map LaName LaValue


-- | Значения, хранящиеся в куче.
data LaHeapValue
  = LaGenerator LaEnv K
  | Finished
  deriving stock (Eq, Show)


-- | Адреса в куче.
type LaAddr = Int

-- | Куча.
data LaHeap = LaHeap
  { availableAddr :: LaAddr
  , memory :: Map LaAddr LaHeapValue
  }
  deriving stock Show

withAlloc :: (?heap :: LaHeap) => (LaAddr -> LaHeapValue) -> ((?heap :: LaHeap) => LaAddr -> a) -> a
withAlloc mkValue comp =
  let LaHeap{ availableAddr = addr, memory } = ?heap in
  let value = mkValue addr in
  let ?heap = LaHeap { availableAddr = addr + 1, memory = Map.insert addr value memory } in
  comp addr

withUpdate :: (?heap :: LaHeap) => LaAddr -> LaHeapValue -> ((?heap :: LaHeap) => a) -> a
withUpdate addr newValue comp =
  let ?heap = ?heap { memory = Map.insert addr newValue (memory ?heap) } in
  comp

lookupHeap :: (HasCallStack, ?heap :: LaHeap) => LaAddr -> LaHeapValue
lookupHeap addr = case memory ?heap !? addr of
  Nothing -> error $ "Address " <> show addr <> " is not available"
  Just value -> value


data Frame
  = BinOpL LaBinOp LaExpr | BinOpR LaBinOp LaValue
  | If LaExpr LaExpr
  | AppL LaExpr | AppR LaValue
  | SetEnv LaEnv
  | Seq LaExpr
  | Assign LaName
  | WhileCond LaExpr LaExpr | WhileBody LaExpr LaExpr
  | StopGen LaAddr
  | Yield
  | Next
  | Start LaExpr
  deriving stock Eq

instance Show Frame where
  show = \case
    BinOpL op r -> "[] " <> show op <> " " <> show r
    BinOpR op l -> show l <> " " <> show op <> " []"
    If t e -> "if [] then " <> show t <> " else " <> show e
    AppL r -> "[] " <> show r
    AppR l -> show l <> " []"
    SetEnv _ -> "setenv"
    Seq{} -> "[]; ..."
    Assign name -> name <> " := []"
    WhileCond {} -> "while [] { ... }"
    WhileBody {} -> "while (...) { [] }"
    StopGen addr -> "stopgen " <> show addr
    Yield -> "yield []"
    Next -> "next []"
    Start e -> "start " <> show e

type K = [Frame]

data LoopJump = LeaveLoop | RepeatLoop
  deriving stock (Eq, Show)

eval :: LaExpr -> LaValue
eval expr =
  let ?env = Map.empty in
  let ?heap = LaHeap { availableAddr = 0, memory = Map.empty } in
  let ?scheduler = [] in
  evalLaExpr expr []

evalWithInput :: LaExpr -> (Int -> Int)
evalWithInput expr input =
  let ?env = Map.singleton "input" (LaNum input) in
  let ?heap = LaHeap { availableAddr = 0, memory = Map.empty } in
  let ?scheduler = [] in
  unpackNum $ evalLaExpr expr []

-- | Приостановленная корутина. Все корутины используют одну кучу.
data Coroutine = Coroutine LaEnv K
  deriving stock (Eq, Show)

type RuntimeState = (?env :: LaEnv, ?heap :: LaHeap, ?scheduler :: [Coroutine])

evalLaExpr :: (HasCallStack, RuntimeState) => LaExpr -> K -> LaValue
evalLaExpr expr k = case expr of
  LaUnit -> k `appK` LaUnitValue
  LaConst value -> k `appK` LaNum value
  LaVar name -> case ?env !? name of
    Nothing -> error $ "ERROR: Undefined variable '" <> name <> "'"
    Just value -> k `appK` value
  LaBinOp op l r -> enterBinOp op l r k
  LaIf c t e -> evalLaExpr c (If t e : k)
  LaLam name body -> k `appK` LaClosure ?env name body
  LaApp f arg -> evalLaExpr f (AppL arg : k)
  LaSeq l r -> evalLaExpr l (Seq r : k)
  LaAssign name r -> evalLaExpr r (Assign name : k)
  LaWhile cond body -> evalLaExpr cond (WhileCond cond body : k)
  LaBreak -> jumpLoop LeaveLoop k
  LaContinue -> jumpLoop RepeatLoop k
  LaGen e -> withAlloc
    (\addr -> LaGenerator ?env [Start e, StopGen addr])
    (\addr -> k `appK` LaRef addr)
  LaYield e -> evalLaExpr e (Yield : k)
  LaNext e -> evalLaExpr e (Next : k)
  LaSpawn e -> spawnTask e k
  LaSuspend -> suspendTask k

appK :: (HasCallStack, RuntimeState) => K -> LaValue -> LaValue
appK k result = case k of
  [] -> case ?scheduler of
    [] -> result
    next : rest -> resumeTask next rest
  BinOpL op r : k' -> afterLeft op r k' result
  BinOpR op l : k' -> afterRight op l k' result
  If t e : k' ->
    if unpackNum result /= 0 then evalLaExpr t k' else evalLaExpr e k'
  AppL arg : k' -> evalLaExpr arg (AppR result : k')
  AppR f : k' -> applyClosure f result k'
  SetEnv env : k' -> let ?env = env in k' `appK` result
  Seq r : k' -> evalLaExpr r k'
  Assign name : k' ->
    let ?env = Map.insert name result ?env in
    k' `appK` LaUnitValue
  WhileCond cond body : k' -> if unpackNum result == 0 then k' `appK` LaUnitValue else
    evalLaExpr body (WhileBody cond body : k')
  WhileBody cond body : k' -> evalLaExpr cond (WhileCond cond body : k')
  StopGen addr : k' -> withUpdate addr Finished (appK k' (LaNum 0))
  Yield : k' -> yieldValue result k'
  Next : k' -> case lookupHeap (unpackRef result) of
    Finished -> appK k' (LaNum 0)
    LaGenerator env genK ->
      let caller = SetEnv ?env : k' in
      withEnv env (appK (genK ++ caller) LaUnitValue)
  Start e : k' -> evalLaExpr e k'

withEnvUpdate :: (?env :: LaEnv) => (LaEnv -> LaEnv) -> ((?env :: LaEnv) => a) -> a
withEnvUpdate f comp = let ?env = f ?env in comp

withEnv :: (?env :: LaEnv) => LaEnv -> ((?env :: LaEnv) => a) -> a
withEnv newEnv = withEnvUpdate (const newEnv)

-- | Выделить стек генератора до ближайшего StopGen. На вершине списка
-- лежит ближайший фрейм. Граница исключена из обеих частей.
splitGenerator :: K -> (K, LaAddr, K)
splitGenerator k = case List.break isStop k of
  (inside, StopGen addr : outside) -> (inside, addr, outside)
  _ -> error "yield вне генератора"
  where
    isStop StopGen{} = True
    isStop _ = False

-- | Интерпретатор бинарных операций.
evalLaBinOp :: LaBinOp -> LaValue -> LaValue -> LaValue
evalLaBinOp op = case op of
  LaPlus -> wrapNum (+)
  LaMinus -> wrapNum (-)
  LaMult -> wrapNum (*)
  LaDiv -> wrapNum div
  LaLt -> wrapBool (<)
  LaLe -> wrapBool (<=)
  LaEq -> wrapBool (==)
  where
    wrapNum op lhs rhs = LaNum $ unpackNum lhs `op` unpackNum rhs
    wrapBool op lhs rhs = if unpackNum lhs `op` unpackNum rhs then LaNum 1 else LaNum 0


-- Пример. При спуске к 10 в выражении 10 - (2 + 3) фокусом
-- служит константа, а фрейм сохраняет правое подвыражение целиком.
atTen :: (LaExpr, K)
atTen = (LaConst 10, [BinOpL LaMinus (LaBinOp LaPlus (LaConst 2) (LaConst 3))])


-- 1.1. Для выражения x - (y + z), где x, y и z — целые константы,
-- запишите состояние на входе в evalLaExpr при спуске к z.
-- Верните фокус и стек. Ближайший фрейм находится в голове списка.
-- Составьте ответ для произвольных чисел, используя только конструкторы.

atLastOperand :: Int -> Int -> Int -> (LaExpr, K)
atLastOperand = todo "1.1 atLastOperand"


-- 1.2. Напишите три перехода для бинарной операции. enterBinOp получает
-- оператор, оба выражения и внешний стек. afterLeft и afterRight принимают
-- остаток стека и значение, вычисленное на предыдущем шаге. Операнды
-- вычисляются слева направо и ровно по разу, включая их эффекты.
-- Рассматриваем корректно типизированные выражения без деления на ноль.
-- Для самой арифметики дана evalLaBinOp. Начните с 10 - (2 + 3).

enterBinOp :: RuntimeState => LaBinOp -> LaExpr -> LaExpr -> K -> LaValue
enterBinOp = todo "1.2 enterBinOp"

afterLeft :: RuntimeState => LaBinOp -> LaExpr -> K -> LaValue -> LaValue
afterLeft = todo "1.2 afterLeft"

afterRight :: RuntimeState => LaBinOp -> LaValue -> K -> LaValue -> LaValue
afterRight = todo "1.2 afterRight"


-- 1.3. Реализуйте переход для yield. Значение уже вычислено. В стеке
-- найдите ближайший StopGen с помощью splitGenerator. При следующем next
-- выполнение должно начаться сразу после yield с результатом unit, под тем
-- же окружением и с той же границей. Вызывающий next сейчас получает value.
-- gen, next, исчерпание и возврат в окружение вызывающего кода уже даны.

yieldValue :: RuntimeState => LaValue -> K -> LaValue
yieldValue = todo "1.3 yieldValue"


-- 2.1. Вызов замыкания. Функция и аргумент уже вычислены. Получите тело,
-- параметр и окружение определения из замыкания. Запустите тело, связав
-- параметр с аргументом. После тела вызывающий код должен снова увидеть
-- свои переменные. Посмотрите на готовый переход для фрейма SetEnv.

applyClosure :: RuntimeState => LaValue -> LaValue -> K -> LaValue
applyClosure = todo "2.1 applyClosure"


-- 2.2. Выполните break и continue в теле ближайшего while. Оба пропускают
-- остаток текущей итерации. LeaveLoop возвращает unit за границу цикла,
-- RepeatLoop заново проверяет условие. Границу тела отмечает WhileBody.
-- Рассматриваем переходы внутри тела цикла той же функции и генератора.

jumpLoop :: RuntimeState => LoopJump -> K -> LaValue
jumpLoop = todo "2.2 jumpLoop"


-- 2.3. Обобщите разрез по границе. Распознаватель возвращает Just x для
-- подходящего фрейма. Найдите ближайший такой фрейм за один проход,
-- верните Just (фреймы до границы, x, фреймы после границы). Сохраните
-- порядок обеих частей. Если границы нет, верните Nothing.

splitWith :: (Frame -> Maybe a) -> K -> Maybe (K, a, K)
splitWith = todo "2.3 splitWith"


-- 3.1. Реализуйте кооперативный планировщик. spawnTask ставит родителя
-- в конец очереди и сразу запускает тело ребёнка с копией текущего env.
-- suspendTask передаёт ход голове очереди, добавляя текущую корутину
-- в хвост; при пустой очереди она продолжает работу. resumeTask получает
-- выбранную корутину и очередь оставшихся. Восстановите её env и стек,
-- передав unit в точку остановки. Куча общая. При завершении корутины
-- appK уже вызывает resumeTask; последняя завершившаяся даёт ответ eval.

spawnTask :: RuntimeState => LaExpr -> K -> LaValue
spawnTask = todo "3.1 spawnTask"

suspendTask :: RuntimeState => K -> LaValue
suspendTask = todo "3.1 suspendTask"

resumeTask :: RuntimeState => Coroutine -> [Coroutine] -> LaValue
resumeTask = todo "3.1 resumeTask"
