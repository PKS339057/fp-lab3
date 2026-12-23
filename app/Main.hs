module Main (main) where

import Control.Monad (unless, void)
import Interpolation (Point (..))
import Numeric qualified
import Stream (Method (..), Mode (..), Output (..), Stream, finish, initial, previousX, pushPoint)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Error (isEOFError, tryIOError)

-- При одном и том же вводе методы могут дойти до разных x.
data Printed = Printed {lastLinear :: Maybe Double, lastSpline :: Maybe Double}

main :: IO ()
main = do
  args <- getArgs
  stream <- either die pure (parseArgs args)
  hSetBuffering stdout LineBuffering
  consume 1 stream (Printed Nothing Nothing)

-- Номер нужен только при ошибке. Без строгого счётчика копятся отложенные прибавления.
consume :: Int -> Stream -> Printed -> IO ()
consume !lineNo stream printed = do
  input <- tryIOError getLine
  case input of
    Left err
      | isEOFError err -> case finish stream of
          Nothing -> die "ошибка: недостаточно точек"
          Just out -> void (emit printed out)
      | otherwise -> badLine ("не удалось прочитать ввод: " ++ show err)
    Right line -> do
      point <- either badLine pure (parseLine (previousX stream) line)
      -- Вычисляем новое состояние до печати, иначе оно удерживает начало списка.
      case pushPoint point stream of
        (!next, out) -> do
          printed' <- emit printed out
          consume (lineNo + 1) next printed'
 where
  badLine :: String -> IO a
  badLine reason = die ("ошибка: строка " ++ show lineNo ++ ": " ++ reason)

emit :: Printed -> [Output] -> IO Printed
emit printed [] = pure printed
emit printed (Output method x y : rest) = do
  let x' = fromRational x
      y' = fromRational y
      (label, previous, next) = case method of
        Linear -> ("linear", lastLinear printed, printed{lastLinear = Just x'})
        Spline -> ("spline", lastSpline printed, printed{lastSpline = Just x'})
  unless (finite x' && finite y') $
    die "ошибка диапазона: результат выходит за пределы Double"
  unless (maybe True (< x') previous) $
    die ("ошибка диапазона: соседние x для " ++ label ++ " совпадают в Double")
  putStrLn (label ++ ": " ++ show x' ++ " " ++ show y')
  emit next rest

finite :: Double -> Bool
finite z = not (isNaN z || isInfinite z)

parseLine :: Maybe Rational -> String -> Either String Point
parseLine previous line = case words line of
  [rawX, rawY] -> do
    x <- number "x" rawX
    y <- number "y" rawY
    case previous of
      Just old | x <= old -> Left "абсцисса не возрастает"
      _ -> Right (Point x y)
  _ -> Left "нужны два числа"
 where
  number axis token = maybe (Left ("неверное число для " ++ axis)) Right (parseNumber token)

parseArgs :: [String] -> Either String Stream
parseArgs = go Nothing Nothing
 where
  go Nothing _ [] = Left "ошибка: укажите --linear или --spline"
  go _ Nothing [] = Left "ошибка: укажите положительный --step"
  go (Just mode) (Just step) [] = Right (initial mode step)
  go mode step ("--linear" : rest) = case mode of
    Nothing -> go (Just LinearOnly) step rest
    Just SplineOnly -> go (Just Both) step rest
    _ -> Left "ошибка: повтор флага --linear"
  go mode step ("--spline" : rest) = case mode of
    Nothing -> go (Just SplineOnly) step rest
    Just LinearOnly -> go (Just Both) step rest
    _ -> Left "ошибка: повтор флага --spline"
  go _ (Just _) ("--step" : _) = Left "ошибка: повтор флага --step"
  go _ _ ["--step"] = Left "ошибка: после --step нужно положительное число"
  go mode Nothing ("--step" : raw : rest) = case parseNumber raw of
    Just step | step > 0 -> go mode (Just step) rest
    _ -> Left "ошибка: шаг должен быть положительным числом"
  go _ _ (token : _) = Left ("ошибка: неизвестный аргумент " ++ token)

parseNumber :: String -> Maybe Rational
-- readSigned допускает скобки, а readFloat понимает и шестнадцатеричные числа.
parseNumber token
  | all (`elem` "-+.0123456789eE") token = case Numeric.readSigned Numeric.readFloat token of
      [(value, "")] -> Just value
      _ -> Nothing
  | otherwise = Nothing
