-- Генерация сетки и сдвиг ограниченного окна. Прошлые окна не хранятся.
module Stream (
  Method (..),
  Output (..),
  Outcome (..),
  StreamState,
  initial,
  pushPoint,
  finish,
) where

import Interpolation (LocalSpline, Point (..), linearAt, spline2, spline3, spline4, splineAt)

data Method = Linear | Spline
  deriving (Eq, Show)

data Output = Output Method Rational Rational

data Outcome = NeedPoints | Ready [Output]

data LinearState
  = LinWait
  | LinHold !Point
  | LinRun !Point !Rational

-- S0..S3 — ещё не собрано четыре узла. S4 — текущее окно и уже найденные моменты.
data SplineState
  = S0
  | S1 !Point
  | S2 !Point !Point
  | S3 !Point !Point !Point
  | S4 !Point !Point !Point !Point !LocalSpline !Rational

data StreamState = StreamState
  { stStep :: !Rational
  , stLinear :: Maybe LinearState
  , stSpline :: Maybe SplineState
  }

initial :: Bool -> Bool -> Rational -> StreamState
initial linearOn splineOn stepSize =
  StreamState
    { stStep = stepSize
    , stLinear = if linearOn then Just LinWait else Nothing
    , stSpline = if splineOn then Just S0 else Nothing
    }

pushPoint :: Point -> StreamState -> (StreamState, [Output])
pushPoint point state =
  let (linearState, linearOut) = apply (pushLinear (stStep state) point) (stLinear state)
      (splineState, splineOut) = apply (pushSpline (stStep state) point) (stSpline state)
   in (state{stLinear = linearState, stSpline = splineState}, linearOut ++ splineOut)

-- Линейный метод к EOF уже дошёл до последнего узла, добавлять там нечего.
finish :: StreamState -> Outcome
finish state
  | needPoints state = NeedPoints
  | otherwise = Ready (splineTail state)

apply :: (s -> (s, [Output])) -> Maybe s -> (Maybe s, [Output])
apply _ Nothing = (Nothing, [])
apply f (Just current) =
  let (next, out) = f current
   in (Just next, out)

pushLinear :: Rational -> Point -> LinearState -> (LinearState, [Output])
pushLinear _ point LinWait = (LinHold point, [])
pushLinear stepSize point (LinHold previous) = emitLinear stepSize previous point (px previous)
pushLinear stepSize point (LinRun previous nextX) = emitLinear stepSize previous point nextX

emitLinear :: Rational -> Point -> Point -> Rational -> (LinearState, [Output])
emitLinear stepSize previous point nextX =
  let (xs, nextX') = gridUntil nextX stepSize (px point)
   in (LinRun point nextX', mapOut Linear (linearAt previous point) xs)

pushSpline :: Rational -> Point -> SplineState -> (SplineState, [Output])
pushSpline _ point S0 = (S1 point, [])
pushSpline _ point (S1 a) = (S2 a point, [])
pushSpline _ point (S2 a b) = (S3 a b point, [])
pushSpline stepSize point (S3 a b c) =
  let prepared = spline4 a b c point
      -- Первое окно закрывает левый край до третьего узла включительно.
      (xs, nextX) = gridUntil (px a) stepSize (px c)
   in (S4 a b c point prepared nextX, mapOut Spline (splineAt prepared) xs)
pushSpline stepSize point (S4 _ b c d _ nextX) =
  let prepared = spline4 b c d point
      -- Сдвиг на один узел: печатаем только новую центральную часть (c, d].
      (xs, nextX') = gridUntil nextX stepSize (px d)
   in (S4 b c d point prepared nextX', mapOut Spline (splineAt prepared) xs)

splineTail :: StreamState -> [Output]
splineTail state = case stSpline state of
  Just (S2 a b) ->
    let prepared = spline2 a b
        (xs, _) = gridUntil (px a) (stStep state) (px b)
     in mapOut Spline (splineAt prepared) xs
  Just (S3 a b c) ->
    let prepared = spline3 a b c
        (xs, _) = gridUntil (px a) (stStep state) (px c)
     in mapOut Spline (splineAt prepared) xs
  Just (S4 _ _ _ d prepared nextX) ->
    let (xs, _) = gridUntil nextX (stStep state) (px d)
     in mapOut Spline (splineAt prepared) xs
  _ -> []

needPoints :: StreamState -> Bool
needPoints state = case (stLinear state, stSpline state) of
  (Just LinWait, _) -> True
  (Just (LinHold _), _) -> True
  (_, Just S0) -> True
  (_, Just (S1 _)) -> True
  (Nothing, Nothing) -> True
  _ -> False

mapOut :: Method -> (Rational -> Rational) -> [Rational] -> [Output]
mapOut method f xs = [Output method x (f x) | x <- xs]

-- Точки x, x+step, ... не правее limit и первая координата сетки за limit.
-- Пустой промежуток сразу возвращает прежний курсор.
gridUntil :: Rational -> Rational -> Rational -> ([Rational], Rational)
gridUntil nextX stepSize limit
  | nextX > limit = ([], nextX)
  | otherwise =
      let count = floor ((limit - nextX) / stepSize) + 1
          advanced = nextX + fromInteger count * stepSize
          xs = takeGrid count nextX
       in advanced `seq` (xs, advanced)
 where
  takeGrid 0 _ = []
  takeGrid n x = x : takeGrid (n - 1) (x + stepSize)
