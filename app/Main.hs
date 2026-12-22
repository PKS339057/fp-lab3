module Main (main) where

import Control.Monad (unless, void)
import Interpolation (Point (..))
import Numeric qualified
import Stream (Method (..), Mode (..), Output (..), Stream, finish, initial, pushPoint)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (LineBuffering), hSetBuffering, isEOF, stdout)

-- При одном и том же вводе методы могут дойти до разных x.
data Printed = Printed {lastLinear :: Maybe Double, lastSpline :: Maybe Double}

main :: IO ()
main = do
  args <- getArgs
  stream <- either die pure (parseArgs args)
  hSetBuffering stdout LineBuffering
  consume 1 Nothing stream (Printed Nothing Nothing)

-- Номер нужен только при ошибке. Без строгого счётчика копятся отложенные прибавления.
consume :: Int -> Maybe Rational -> Stream -> Printed -> IO ()
consume !lineNo previous stream printed = do
  eof <- isEOF
  if eof
    then case finish stream of
      Nothing -> die "ошибка: недостаточно точек"
      Just out -> void (emit printed out)
    else do
      line <- getLine
      case parseLine previous line of
        Left reason -> die ("ошибка: строка " ++ show lineNo ++ ": " ++ reason)
        -- Вычисляем новое состояние до печати, иначе оно удерживает начало списка.
        Right point -> case pushPoint point stream of
          (!next, out) -> do
            printed' <- emit printed out
            consume (lineNo + 1) (Just (px point)) next printed'

emit :: Printed -> [Output] -> IO Printed
emit printed [] = pure printed
emit printed (Output method x y : rest) = do
  let x' = fromRational x
      y' = fromRational y
      (label, previous, next) = case method of
        Linear -> ("linear", lastLinear printed, printed{lastLinear = Just x'})
        Spline -> ("spline", lastSpline printed, printed{lastSpline = Just x'})
  unless (finite x' && finite y' && maybe True (< x') previous) $
    die "ошибка диапазона: результат не представим различимыми конечными Double"
  putStrLn (label ++ ": " ++ show x' ++ " " ++ show y')
  emit next rest

finite :: Double -> Bool
finite z = not (isNaN z || isInfinite z)

parseLine :: Maybe Rational -> String -> Either String Point
parseLine previous line = case words line of
  [rawX, rawY] -> case (parseNumber rawX, parseNumber rawY) of
    (Just x, Just y)
      | maybe True (< x) previous -> Right (Point x y)
      | otherwise -> Left "абсцисса не возрастает"
    _ -> Left "нужны два конечных числа"
  _ -> Left "нужны два числа"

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
