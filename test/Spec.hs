module Main (main) where

import Control.Monad (forM_, unless)
import Interpolation (Curve, Point (..), linearAt, spline3, spline4)
import Stream (Method (..), Mode (..), Output (..), finish, initial, pushPoint)
import System.Exit (die)

main :: IO ()
main = do
  sequence_ curves
  sequence_ streams
  putStrLn
    ( "Прошли все проверки. Кривые: "
        ++ show (length curves)
        ++ ". Поток: "
        ++ show (length streams)
        ++ "."
    )

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check name expected actual =
  unless (actual == expected) $
    die (name ++ "\nОжидалось: " ++ show expected ++ "\nПолучено: " ++ show actual)

checkCurve :: String -> Curve -> [(Rational, Rational)] -> IO ()
checkCurve name curve points =
  forM_ points $ \(x, y) -> check (name ++ ", x = " ++ show x) y (curve x)

-- Сравниваем выдачу после каждой точки. Завершение обязательно даже при пустом хвосте.
checkStream :: String -> Mode -> Rational -> [(Point, [Output])] -> Maybe [Output] -> IO ()
checkStream name mode step rows atEOF = go (initial mode step) rows
 where
  go state [] = check (name ++ ", EOF") atEOF (finish state)
  go state ((point, expected) : rest) = do
    let (next, actual) = pushPoint point state
    check (name ++ ", после x = " ++ show (px point)) expected actual
    go next rest

curves :: [IO ()]
curves =
  [ checkCurve "отрезок" (linearAt (Point 0 0) (Point 3 9)) [(1, 3), (2, 6)]
  , checkCurve
      "три узла"
      (spline3 (Point 0 0) (Point 1 1) (Point 3 0))
      [(0, 0), (1 / 2, 19 / 32), (1, 1), (2, 7 / 8), (3, 0)]
  , -- Для трёх последовательных окон ниже пары вторых производных во внутренних узлах
    -- равны (-3/22, 9/22), (15/11, -87/22) и (-198/47, 201/47).
    checkCurve
      "первое окно"
      (spline4 a b c d)
      [(0, 0), (1, 0), (2, (-3) / 44), (3, 0), (4, 35 / 88), (5, 1)]
  , checkCurve "первый сдвиг" (spline4 b c d e) [(4, 101 / 88)]
  , checkCurve "второй сдвиг" (spline4 c d e f) [(7, (-335) / 141), (8, 14 / 141)]
  ]
 where
  a = Point 0 0
  b = Point 1 0
  c = Point 3 0
  d = Point 5 1
  e = Point 6 (-2)
  f = Point 9 4

lin, spl :: Rational -> Rational -> Output
lin = Output Linear
spl = Output Spline

streams :: [IO ()]
streams =
  [ checkStream "пустой вход" Both 1 [] Nothing
  , checkStream "одна точка" LinearOnly 1 [(Point 1 1, [])] Nothing
  , checkStream "одна точка" SplineOnly 1 [(Point 0 0, [])] Nothing
  , checkStream
      "хорда"
      SplineOnly
      1
      [(Point 0 0, []), (Point 1 1, [])]
      (Just [spl 0 0, spl 1 1])
  , checkStream
      "три узла до EOF"
      SplineOnly
      1
      [(Point 0 0, []), (Point 1 1, []), (Point 3 0, [])]
      (Just [spl 0 0, spl 1 1, spl 2 (7 / 8), spl 3 0])
  , checkStream
      "ломаная с неравными интервалами"
      LinearOnly
      1
      [ (Point 0 0, [])
      , (Point 2 1, [lin 0 0, lin 1 (1 / 2), lin 2 1])
      , (Point 5 11, [lin 3 (13 / 3), lin 4 (23 / 3), lin 5 11])
      ]
      (Just [])
  , checkStream
      "четыре узла и EOF"
      SplineOnly
      1
      [ (Point 0 0, [])
      , (Point 1 1, [])
      , (Point 3 3, [])
      , (Point 5 5, [spl 0 0, spl 1 1, spl 2 2, spl 3 3])
      ]
      (Just [spl 4 4, spl 5 5])
  , checkStream
      "пятый узел меняет правый край"
      Both
      1
      [ (Point 0 0, [])
      , (Point 1 1, [lin 0 0, lin 1 1])
      , (Point 3 3, [lin 2 2, lin 3 3])
      , (Point 5 5, [lin 4 4, lin 5 5, spl 0 0, spl 1 1, spl 2 2, spl 3 3])
      , (Point 7 1, [lin 6 3, lin 7 1, spl 4 (89 / 20), spl 5 5])
      ]
      (Just [spl 6 (18 / 5), spl 7 1])
  , checkStream
      "два сдвига на неравных интервалах"
      Both
      1
      [ (Point 0 0, [])
      , (Point 1 0, [lin 0 0, lin 1 0])
      , (Point 3 0, [lin 2 0, lin 3 0])
      , (Point 5 1, [lin 4 (1 / 2), lin 5 1, spl 0 0, spl 1 0, spl 2 ((-3) / 44), spl 3 0])
      , (Point 6 (-2), [lin 6 (-2), spl 4 (101 / 88), spl 5 1])
      , (Point 9 4, [lin 7 0, lin 8 2, lin 9 4, spl 6 (-2)])
      ]
      (Just [spl 7 ((-335) / 141), spl 8 (14 / 141), spl 9 4])
  , checkStream
      "последний узел вне сетки"
      LinearOnly
      0.7
      [ (Point 0 0, [])
      , (Point 1 1, [lin 0 0, lin 0.7 0.7])
      , (Point 2 2, [lin 1.4 1.4])
      , (Point 3 3, [lin 2.1 2.1, lin 2.8 2.8])
      ]
      (Just [])
  , checkStream
      "пустой хвост сплайна"
      SplineOnly
      4
      [ (Point 0 0, [])
      , (Point 1 1, [])
      , (Point 3 3, [])
      , (Point 5 5, [spl 0 0])
      , (Point 7 1, [spl 4 (89 / 20)])
      ]
      (Just [])
  , checkStream
      "пустые интервалы"
      LinearOnly
      10
      [(Point 0 0, []), (Point 1 1, [lin 0 0]), (Point 2 2, []), (Point 4 4, [])]
      (Just [])
  , checkStream
      "дробный шаг и отрицательное начало"
      Both
      0.1
      [ (Point (-0.1) (-1), [])
      , (Point 0.2 2, [lin (-0.1) (-1), lin 0 0, lin 0.1 1, lin 0.2 2])
      ]
      (Just [spl (-0.1) (-1), spl 0 0, spl 0.1 1, spl 0.2 2])
  ]
