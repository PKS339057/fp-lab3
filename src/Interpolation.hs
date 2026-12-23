-- | Линейная интерполяция и натуральный кубический сплайн.
module Interpolation (Point (..), Curve, linearAt, spline3, spline4) where

data Point = Point {px :: !Rational, py :: !Rational}

-- Узлы упорядочены по возрастанию x. Кривую вычисляем в пределах окна.
type Curve = Rational -> Rational

slope :: Point -> Point -> Rational
slope a b = (py b - py a) / (px b - px a)

-- | Используем один наклон для всех точек отрезка.
linearAt :: Point -> Point -> Curve
linearAt a b =
  let k = slope a b
   in \x -> py a + k * (x - px a)

-- mA и mB — вторые производные на концах отрезка.
segment :: Point -> Point -> Rational -> Rational -> Curve
segment (Point a ya) (Point b yb) mA mB x =
  let h = b - a
      s = (b - x) / h
      t = (x - a) / h
      bend z = z * z * z - z
   in s * ya + t * yb + h * h * (bend s * mA + bend t * mB) / 6

-- | На трёх узлах достаточно найти вторую производную в среднем узле.
spline3 :: Point -> Point -> Point -> Curve
spline3 a b c = curve
 where
  mB = 3 * (slope b c - slope a b) / (px c - px a)
  curve x
    | x <= px b = segment a b 0 mB x
    | otherwise = segment b c mB 0 x

-- | Для четырёх узлов решаем систему из двух уравнений для mB и mC.
spline4 :: Point -> Point -> Point -> Point -> Curve
spline4 a b c d = curve
 where
  p = px b - px a
  q = px c - px b
  r = px d - px c
  u = slope a b
  v = slope b c
  w = slope c d

  -- Оба коэффициента вне главной диагонали равны длине среднего отрезка q.
  diagB = 2 * (p + q)
  diagC = 2 * (q + r)
  rhsB = 6 * (v - u)
  rhsC = 6 * (w - v)
  det = diagB * diagC - q * q
  mB = (rhsB * diagC - q * rhsC) / det
  mC = (diagB * rhsC - q * rhsB) / det

  curve x
    | x <= px b = segment a b 0 mB x
    | x <= px c = segment b c mB mC x
    | otherwise = segment c d mC 0 x
