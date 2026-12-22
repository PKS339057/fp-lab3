module Stream (Mode (..), Method (..), Output (..), Stream, initial, pushPoint, finish) where

import Interpolation (Curve, Point (..), linearAt, spline3, spline4)

data Mode = LinearOnly | SplineOnly | Both deriving (Eq)

data Method = Linear | Spline deriving (Eq, Show)

data Output = Output Method Rational Rational deriving (Eq, Show)

data Stream
  = Empty Mode Rational
  | One Mode Rational Point
  | Running Rational !Line !Window

data Line = NoLine | From Point !Rational

-- Для сдвига достаточно трёх последних узлов. Кривая нужна на случай EOF.
data Window
  = NoSpline
  | Two Point Point
  | Three Point Point Point
  | Full Point Point Point !Rational Curve

-- Шаг положителен, точки поступают в порядке возрастания x.
initial :: Mode -> Rational -> Stream
initial = Empty

pushPoint :: Point -> Stream -> (Stream, [Output])
pushPoint a (Empty mode step) = (One mode step a, [])
pushPoint b (One mode step a) =
  let line = if mode == SplineOnly then NoLine else From a (px a)
      window = if mode == LinearOnly then NoSpline else Two a b
      (nextLine, out) = pushLine step b line
   in (Running step nextLine window, out)
pushPoint point (Running step line window) =
  let (nextLine, linearOut) = pushLine step point line
      (nextWindow, splineOut) = pushSpline step point window
   in (Running step nextLine nextWindow, linearOut ++ splineOut)

pushLine :: Rational -> Point -> Line -> (Line, [Output])
pushLine _ _ NoLine = (NoLine, [])
pushLine step b (From a start) =
  let (next, out) = sample Linear (linearAt a b) step start (px b)
   in (From b next, out)

pushSpline :: Rational -> Point -> Window -> (Window, [Output])
pushSpline step point window = case window of
  NoSpline -> (NoSpline, [])
  Two a b -> (Three a b point, [])
  Three a b c -> slide (px a) a b c
  Full b c d start _ -> slide start b c d
 where
  slide start a b c =
    let curve = spline4 a b c point
        (next, out) = sample Spline curve step start (px c)
     in (Full b c point next curve, out)

-- Линейный метод уже дошёл до последнего узла. У сплайна остаётся правый край.
finish :: Stream -> Maybe [Output]
finish Empty{} = Nothing
finish One{} = Nothing
finish (Running step _ window) = Just $ case window of
  NoSpline -> []
  Two a b -> remaining (linearAt a b) (px a) b
  Three a b c -> remaining (spline3 a b c) (px a) c
  Full _ _ d start curve -> remaining curve start d
 where
  remaining curve start end = snd (sample Spline curve step start (px end))

-- Считаем первую координату за границей, не проходя для этого весь список.
sample :: Method -> Curve -> Rational -> Rational -> Rational -> (Rational, [Output])
sample method curve step start limit
  | start > limit = (start, [])
  | otherwise =
      let count = floor ((limit - start) / step) + 1
          at k = start + fromInteger k * step
          points = [Output method x (curve x) | k <- [0 .. count - 1], let x = at k]
       in (at count, points)
