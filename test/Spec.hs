module Main (main) where

import Control.Monad (unless)
import Data.Ratio ((%))
import Interpolation (Point (..), linearAt, spline3, spline4, splineAt)
import Stream (Method (..), Outcome (..), Output (..), finish, initial, pushPoint)
import System.Exit (exitFailure)

-- Эталоны ниже заданы дробями по уравнениям узлов и не считаются функциями библиотеки.
type Expected = (Method, Rational, Rational)

data Event = Feed Point [Expected] | Stop [Expected] | StopShort

main :: IO ()
main = do
  results <- sequence tests
  let total = length results
      passed = length (filter id results)
  putStrLn ("Итог: " ++ show passed ++ "/" ++ show total)
  unless (passed == total) exitFailure

tests :: [IO Bool]
tests =
  [ linearOnUnequalNodes
  , passesThroughNodes
  , nonlinearInside
  , shortInputs
  , firstWindowAndShifts
  , tailUsesLastWindow
  , stepChoosesGrid
  , bothMethodsBeforeEof
  , finishDoesNotRepeat
  ]

linearOnUnequalNodes :: IO Bool
linearOnUnequalNodes =
  andM
    [ eq "отрезок (0,0)-(3,9) в x=1" (3 % 1) (linearAt (pt 0 0) (pt 3 9) (1 % 1))
    , eq "отрезок (0,0)-(3,9) в x=2" (6 % 1) (linearAt (pt 0 0) (pt 3 9) (2 % 1))
    , play
        "ломаная на узлах с шагами 2 и 3"
        True
        False
        (1 % 1)
        [ Feed (pt 0 0) []
        , Feed (pt 2 1) [lin 0 (0 % 1), lin 1 (1 % 2), lin 2 (1 % 1)]
        , Feed (pt 5 11) [lin 3 (13 % 3), lin 4 (23 % 3), lin 5 (11 % 1)]
        , Stop []
        ]
    ]

passesThroughNodes :: IO Bool
passesThroughNodes =
  andM
    [ eq "сплайн трёх узлов в левом конце" (0 % 1) (at3 (0 % 1))
    , eq "сплайн трёх узлов в среднем узле" (1 % 1) (at3 (1 % 1))
    , eq "сплайн трёх узлов в правом конце" (0 % 1) (at3 (3 % 1))
    , eq "сплайн четырёх узлов в x=0" (0 % 1) (at4 (0 % 1))
    , eq "сплайн четырёх узлов в x=1" (0 % 1) (at4 (1 % 1))
    , eq "сплайн четырёх узлов в x=3" (0 % 1) (at4 (3 % 1))
    , eq "сплайн четырёх узлов в x=5" (1 % 1) (at4 (5 % 1))
    ]
 where
  at3 = splineAt (spline3 (pt 0 0) (pt 1 1) (pt 3 0))
  at4 = splineAt (spline4 (pt 0 0) (pt 1 0) (pt 3 0) (pt 5 1))

nonlinearInside :: IO Bool
nonlinearInside =
  andM
    [ eq "три узла, x=1/2" (19 % 32) (splineAt three (1 % 2))
    , eq "три узла, x=2" (7 % 8) (splineAt three (2 % 1))
    , eq "первое окно, x=2" ((-3) % 44) (splineAt first (2 % 1))
    , eq "первое окно, x=4 ещё на [3,5]" (35 % 88) (splineAt first (4 % 1))
    , eq "окно после сдвига, x=4" (101 % 88) (splineAt shifted (4 % 1))
    , eq "последнее окно, x=7" ((-335) % 141) (splineAt lastWindow (7 % 1))
    , eq "последнее окно, x=8" (14 % 141) (splineAt lastWindow (8 % 1))
    ]
 where
  three = spline3 (pt 0 0) (pt 1 1) (pt 3 0)
  first = spline4 (pt 0 0) (pt 1 0) (pt 3 0) (pt 5 1)
  shifted = spline4 (pt 1 0) (pt 3 0) (pt 5 1) (pt 6 (-2))
  lastWindow = spline4 (pt 3 0) (pt 5 1) (pt 6 (-2)) (pt 9 4)

shortInputs :: IO Bool
shortInputs =
  andM
    [ play "ноль точек, оба метода" True True (1 % 1) [StopShort]
    , play "одна точка, только линейный" True False (1 % 1) [Feed (pt 1 1) [], StopShort]
    , play "одна точка, только сплайн" False True (1 % 1) [Feed (pt 0 0) [], StopShort]
    , play
        "две точки: сплайн — это хорда и только после EOF"
        False
        True
        (1 % 1)
        [Feed (pt 0 0) [], Feed (pt 1 1) [], Stop [spl 0 (0 % 1), spl 1 (1 % 1)]]
    , play
        "три точки: 7/8 в x=2 появляется на EOF"
        False
        True
        (1 % 1)
        [ Feed (pt 0 0) []
        , Feed (pt 1 1) []
        , Feed (pt 3 0) []
        , Stop [spl 0 (0 % 1), spl 1 (1 % 1), spl 2 (7 % 8), spl 3 (0 % 1)]
        ]
    ]

firstWindowAndShifts :: IO Bool
firstWindowAndShifts =
  play
    "основной показ: выдача после каждой точки"
    True
    True
    (1 % 1)
    [ Feed (pt 0 0) []
    , Feed (pt 1 1) [lin 0 (0 % 1), lin 1 (1 % 1)]
    , Feed (pt 3 3) [lin 2 (2 % 1), lin 3 (3 % 1)]
    , Feed
        (pt 5 5)
        [ lin 4 (4 % 1)
        , lin 5 (5 % 1)
        , spl 0 (0 % 1)
        , spl 1 (1 % 1)
        , spl 2 (2 % 1)
        , spl 3 (3 % 1)
        ]
    , Feed
        (pt 7 1)
        [lin 6 (3 % 1), lin 7 (1 % 1), spl 4 (89 % 20), spl 5 (5 % 1)]
    , Stop [spl 6 (18 % 5), spl 7 (1 % 1)]
    ]

tailUsesLastWindow :: IO Bool
tailUsesLastWindow =
  play
    "EOF сразу после четырёх узлов допечатывает прямую, а не следующее окно"
    False
    True
    (1 % 1)
    [ Feed (pt 0 0) []
    , Feed (pt 1 1) []
    , Feed (pt 3 3) []
    , Feed (pt 5 5) [spl 0 (0 % 1), spl 1 (1 % 1), spl 2 (2 % 1), spl 3 (3 % 1)]
    , Stop [spl 4 (4 % 1), spl 5 (5 % 1)]
    ]

stepChoosesGrid :: IO Bool
stepChoosesGrid =
  andM
    [ play
        "шаг 0.7 не добавляет конечный узел мимо сетки"
        True
        False
        (7 % 10)
        [ Feed (pt 0 0) []
        , Feed (pt 1 1) [linR (0 % 1) (0 % 1), linR (7 % 10) (7 % 10)]
        , Feed (pt 2 2) [linR (7 % 5) (7 % 5)]
        , Feed (pt 3 3) [linR (21 % 10) (21 % 10), linR (14 % 5) (14 % 5)]
        , Stop []
        ]
    , play
        "шаг 4 оставляет на сетке только x=0 и x=4"
        False
        True
        (4 % 1)
        [ Feed (pt 0 0) []
        , Feed (pt 1 1) []
        , Feed (pt 3 3) []
        , Feed (pt 5 5) [splR (0 % 1) (0 % 1)]
        , Feed (pt 7 1) [splR (4 % 1) (89 % 20)]
        , Stop []
        ]
    , play
        "пустой промежуток не выдаёт точек и не повторяет курсор"
        True
        False
        (10 % 1)
        [ Feed (pt 0 0) []
        , Feed (pt 1 1) [lin 0 (0 % 1)]
        , Feed (pt 2 2) []
        , Feed (pt 4 4) []
        , Stop []
        ]
    ]

bothMethodsBeforeEof :: IO Bool
bothMethodsBeforeEof =
  play
    "до EOF линейный x=2 равен 0, сплайн равен -3/44"
    True
    True
    (1 % 1)
    [ Feed (pt 0 0) []
    , Feed (pt 1 0) [lin 0 (0 % 1), lin 1 (0 % 1)]
    , Feed (pt 3 0) [lin 2 (0 % 1), lin 3 (0 % 1)]
    , Feed
        (pt 5 1)
        [ lin 4 (1 % 2)
        , lin 5 (1 % 1)
        , spl 0 (0 % 1)
        , spl 1 (0 % 1)
        , spl 2 ((-3) % 44)
        , spl 3 (0 % 1)
        ]
    , Feed (pt 6 (-2)) [lin 6 ((-2) % 1), spl 4 (101 % 88), spl 5 (1 % 1)]
    , Feed
        (pt 9 4)
        [lin 7 (0 % 1), lin 8 (2 % 1), lin 9 (4 % 1), spl 6 ((-2) % 1)]
    , Stop [spl 7 ((-335) % 141), spl 8 (14 % 141), spl 9 (4 % 1)]
    ]

finishDoesNotRepeat :: IO Bool
finishDoesNotRepeat =
  play
    "у двух методов нет повторов x внутри метода"
    True
    True
    (1 % 10)
    [ Feed (Point ((-1) % 10) ((-1) % 1)) []
    , Feed
        (Point (1 % 5) (2 % 1))
        [ linR ((-1) % 10) ((-1) % 1)
        , linR (0 % 1) (0 % 1)
        , linR (1 % 10) (1 % 1)
        , linR (1 % 5) (2 % 1)
        ]
    , Stop
        [ splR ((-1) % 10) ((-1) % 1)
        , splR (0 % 1) (0 % 1)
        , splR (1 % 10) (1 % 1)
        , splR (1 % 5) (2 % 1)
        ]
    ]

play :: String -> Bool -> Bool -> Rational -> [Event] -> IO Bool
play name linearOn splineOn stepSize = go (initial linearOn splineOn stepSize) 1
 where
  go _ _ [] = ok name
  go state n (Feed point expected : rest) =
    let (state', actual) = pushPoint point state
     in if triples actual == expected
          then go state' (n + 1) rest
          else bad name (n, expected, triples actual)
  go state n (Stop expected : _) = case finish state of
    Ready actual
      | triples actual == expected -> ok name
      | otherwise -> bad name (n, expected, triples actual)
    NeedPoints -> bad name (n, expected, [])
  go state n (StopShort : _) = case finish state of
    NeedPoints -> ok name
    Ready actual -> bad name (n, [], triples actual)

eq :: String -> Rational -> Rational -> IO Bool
eq name expected actual
  | expected == actual = ok name
  | otherwise = do
      putStrLn ("FAIL: " ++ name)
      putStrLn ("ожидалось: " ++ show expected)
      putStrLn ("получено:  " ++ show actual)
      pure False

bad :: String -> (Int, [Expected], [Expected]) -> IO Bool
bad name (n, expected, actual) = do
  putStrLn ("FAIL: " ++ name ++ ", шаг " ++ show n)
  putStrLn ("ожидалось: " ++ show expected)
  putStrLn ("получено:  " ++ show actual)
  pure False

ok :: String -> IO Bool
ok name = do
  putStrLn ("ok: " ++ name)
  pure True

andM :: [IO Bool] -> IO Bool
andM actions = do
  results <- sequence actions
  pure (and results)

triples :: [Output] -> [Expected]
triples = map (\(Output method x y) -> (method, x, y))

pt :: Integer -> Integer -> Point
pt x y = Point (x % 1) (y % 1)

lin :: Integer -> Rational -> Expected
lin x y = (Linear, x % 1, y)

spl :: Integer -> Rational -> Expected
spl x y = (Spline, x % 1, y)

linR :: Rational -> Rational -> Expected
linR x y = (Linear, x, y)

splR :: Rational -> Rational -> Expected
splR x y = (Spline, x, y)
