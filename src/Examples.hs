-- | Примеры программ на языке со стеком фреймов.
module Examples where

import Syntax
import Embedding
import Semantics

-- | Вычисляет пройденный путь с равномерным ускорением, если
-- v - конечная скорость, v0 - начальная скорость, a - ускорение.
displacement :: LaExpr
displacement = lam "v" $ lam "v0" $ lam "a" $
  (v "v" .* v "v" .- v "v0" .* v "v0") ./ (c 2 .* v "a")

-- | Или в эмбеддинге получше.
displacement' :: LaExpr
displacement' = lam #v $ lam #v0 $ lam #a $
  (#v * #v - #v0 * #v0) ./ (2 .* #a)

-- | Комбинатор рекурсии Z.
fix :: LaExpr
fix = lam #f (
  (lam #x $ #f @ (lam #y $ #x @ #x @ #y)) @
  (lam #x $ #f @ (lam #y $ #x @ #x @ #y)))

fac :: LaExpr
fac = (fix @) $ lam #rec $ lam #n $
  if_ (#n .<= 1) 1 (#n * (#rec @ (#n - 1)))

-- | Изменяемое состояние в Haskell!
fac' :: Int -> Int
fac' = evalWithInput $
  #res .:= 1 .:
  #n .:= 1 .:
  while (#n .<= #input) (
    #res .:= #res .* #n .:
    #n .:= #n .+ 1
  ) .:
  #res

sumUpTo :: Int -> Int
sumUpTo = evalWithInput $
  #g .:= gen (
    (#i .:= 1) .:
    while (#i .<= #input) (
      yield #i .:
      #i .:= #i + 1
    )
  ) .:
  #curr .:= next #g .:
  #res .:= 0 .:
  while #curr (
    #res .:= #res .+ #curr .:
    #curr .:= next #g
  ) .:
  #res

concurrency :: Int
concurrency = unpackNum $ eval $
  #g .:= gen (
    yield 1 .:
    yield 20 .:
    yield 300 .:
    yield 4000
  ) .:
  spawn (
    next #g .:
    suspend .:
    next #g
  ) .:
  #res .:= next #g .:
  suspend .:
  #res .:= #res .+ next #g .:
  #res

-- | Два yield, три запроса. Удобно разбирать перед задачей 1.3.
pair :: LaExpr
pair = gen (yield 4 .: yield 5)

pairAt :: Int -> LaExpr
pairAt n = #g .:= pair .: foldr (.:) (next #g) (replicate (n - 1) (next #g))

-- | g потребляет один элемент source и завершается. Повторный next g
-- возвращает 0; следующий элемент source по-прежнему 8.
endOnce :: LaExpr
endOnce =
  #source .:= gen (yield 7 .: yield 8) .:
  #g .:= gen (next #source) .:
  next #g .:
  next #g .:
  next #source
