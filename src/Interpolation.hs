-- Линейный отрезок и локальный натуральный кубический сплайн.
module Interpolation (
  Point (..),
  LocalSpline,
  linearAt,
  spline2,
  spline3,
  spline4,
  splineAt,
) where

data Point = Point
  { px :: !Rational
  , py :: !Rational
  }

data Segment = Segment
  { segLeft :: !Point
  , segRight :: !Point
  , segMLeft :: !Rational
  , segMRight :: !Rational
  }

-- Хорда — вырожденный сплайн из двух узлов. Cubic2 и Cubic3 уже содержат моменты.
data LocalSpline
  = Chord !Point !Point
  | Cubic2 !Segment !Segment
  | Cubic3 !Segment !Segment !Segment

linearAt :: Point -> Point -> Rational -> Rational
linearAt (Point xA yA) (Point xB yB) x =
  yA + (yB - yA) * (x - xA) / (xB - xA)

-- Два узла не задают кривизну: натуральное условие оставляет хорду.
spline2 :: Point -> Point -> LocalSpline
spline2 = Chord

spline3 :: Point -> Point -> Point -> LocalSpline
spline3 a b c =
  let p = px b - px a
      q = px c - px b
      u = slope a b
      v = slope b c
      -- Концы с нулевой второй производной, внутри остаётся одно уравнение.
      mB = 3 * (v - u) / (p + q)
   in Cubic2 (Segment a b 0 mB) (Segment b c mB 0)

spline4 :: Point -> Point -> Point -> Point -> LocalSpline
spline4 a b c d =
  let p = px b - px a
      q = px c - px b
      r = px d - px c
      u = slope a b
      v = slope b c
      w = slope c d
      a11 = 2 * (p + q)
      a12 = q
      rhs1 = 6 * (v - u)
      a21 = q
      a22 = 2 * (q + r)
      rhs2 = 6 * (w - v)
      det = a11 * a22 - a12 * a21
      -- Длины положительны из-за строгого роста x, матрица с диагональным преобладанием.
      mB = (rhs1 * a22 - a12 * rhs2) / det
      mC = (a11 * rhs2 - rhs1 * a21) / det
   in Cubic3 (Segment a b 0 mB) (Segment b c mB mC) (Segment c d mC 0)

-- x за правым узлом подготовленного окна не запрашивается: сетка обрезается раньше.
splineAt :: LocalSpline -> Rational -> Rational
splineAt (Chord a b) x = linearAt a b x
splineAt (Cubic2 ab bc) x
  | x <= px (segRight ab) = evalSegment ab x
  | otherwise = evalSegment bc x
splineAt (Cubic3 ab bc cd) x
  | x <= px (segRight ab) = evalSegment ab x
  | x <= px (segRight bc) = evalSegment bc x
  | otherwise = evalSegment cd x

evalSegment :: Segment -> Rational -> Rational
evalSegment seg x =
  let Point a ya = segLeft seg
      Point b yb = segRight seg
      h = b - a
      s = (b - x) / h
      t = (x - a) / h
      bend =
        (s ^ (3 :: Int) - s) * segMLeft seg + (t ^ (3 :: Int) - t) * segMRight seg
   in s * ya + t * yb + (h ^ (2 :: Int)) * bend / 6

slope :: Point -> Point -> Rational
slope (Point x1 y1) (Point x2 y2) = (y2 - y1) / (x2 - x1)
