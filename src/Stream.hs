-- | Потоковая интерполяция со скользящим окном.
module Stream (Mode (..), Method (..), Output (..), Stream, initial, previousX, pushPoint, finish) where

import Interpolation (Curve, Point (..), linearAt, spline3, spline4)

data Mode = LinearOnly | SplineOnly | Both deriving (Eq)

data Method = Linear | Spline deriving (Eq, Show)

data Output = Output Method Rational Rational deriving (Eq, Show)

-- Оба метода используют последний узел из Running.
data Stream
  = Empty Mode Rational
  | One Mode Rational Point
  | Running Rational Point !Line !History

data Line = NoLine | Next !Rational

-- В Full сохраняем кривую на случай, если следующий узел не поступит.
data History
  = NoSpline
  | OneBack Point
  | TwoBack Point Point
  | Full Point Point !Rational Curve

-- Шаг должен быть положительным, а абсциссы узлов должны строго возрастать.
initial :: Mode -> Rational -> Stream
initial = Empty

previousX :: Stream -> Maybe Rational
previousX Empty{} = Nothing
previousX (One _ _ a) = Just (px a)
previousX (Running _ a _ _) = Just (px a)

-- | Добавляем очередной узел и возвращаем готовые точки сетки.
pushPoint :: Point -> Stream -> (Stream, [Output])
pushPoint a (Empty mode step) = (One mode step a, [])
pushPoint b (One mode step a) =
  let line = if mode == SplineOnly then NoLine else Next (px a)
      history = if mode == LinearOnly then NoSpline else OneBack a
      (nextLine, out) = pushLine step a b line
   in (Running step b nextLine history, out)
pushPoint b (Running step a line history) =
  let (nextLine, linearOut) = pushLine step a b line
      (nextHistory, splineOut) = pushSpline step a b history
   in (Running step b nextLine nextHistory, linearOut ++ splineOut)

pushLine :: Rational -> Point -> Point -> Line -> (Line, [Output])
pushLine _ _ _ NoLine = (NoLine, [])
pushLine step a b (Next start) =
  let (next, out) = sample Linear (linearAt a b) step start (px b)
   in (Next next, out)

pushSpline :: Rational -> Point -> Point -> History -> (History, [Output])
pushSpline step c d history = case history of
  NoSpline -> (NoSpline, [])
  OneBack b -> (TwoBack b c, [])
  TwoBack a b -> slide a b (px a)
  Full a b start _ -> slide a b start
 where
  slide a b start =
    let curve = spline4 a b c d
        (next, out) = sample Spline curve step start (px c)
     in (Full b c next curve, out)

-- | Возвращаем оставшиеся точки сплайна или Nothing, если узлов меньше двух.
finish :: Stream -> Maybe [Output]
finish Empty{} = Nothing
finish One{} = Nothing
finish (Running step end _ history) = Just $ case history of
  NoSpline -> []
  OneBack a -> remaining (linearAt a end) (px a)
  TwoBack a b -> remaining (spline3 a b end) (px a)
  Full _ _ start curve -> remaining curve start
 where
  remaining curve start = snd (sample Spline curve step start (px end))

-- Координату следующей точки находим без обхода списка.
sample :: Method -> Curve -> Rational -> Rational -> Rational -> (Rational, [Output])
sample method curve step start limit
  | start > limit = (start, [])
  | otherwise =
      let count = floor ((limit - start) / step) + 1
          at k = start + fromInteger k * step
          points = [Output method x (curve x) | k <- [0 .. count - 1], let x = at k]
       in (at count, points)
