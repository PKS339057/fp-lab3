module Main (main) where

import Control.Monad (unless)
import Interpolation (Point (..))
import Numeric qualified
import Stream (Method (..), Outcome (..), Output (..), StreamState, finish, initial, pushPoint)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, isEOF, stderr, stdout)

data Config = Config !Bool !Bool !Rational

data Flags = Flags
  { flagLinear :: !Bool
  , flagSpline :: !Bool
  , flagStep :: !(Maybe Rational)
  }

main :: IO ()
main = do
  -- Каждая готовая строка уходит в канал до следующего чтения.
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case parseArgs args of
    Left message -> failWith message
    Right config -> run config

run :: Config -> IO ()
run (Config linearOn splineOn stepSize) =
  consume (initial linearOn splineOn stepSize) 1 Nothing Nothing Nothing

consume :: StreamState -> Int -> Maybe Rational -> Maybe Double -> Maybe Double -> IO ()
consume state !lineNo lastX lastLinear lastSpline = do
  eof <- isEOF
  if eof
    then conclude state lastLinear lastSpline
    else do
      line <- getLine
      case parseLine line of
        Left reason -> reject lineNo reason
        Right point -> case orderFailure lastX point of
          Just reason -> reject lineNo reason
          Nothing -> do
            let (state', outputs) = pushPoint point state
            (lastLinear', lastSpline') <- emit lastLinear lastSpline outputs
            consume state' (lineNo + 1) (Just (px point)) lastLinear' lastSpline'

conclude :: StreamState -> Maybe Double -> Maybe Double -> IO ()
conclude state lastLinear lastSpline = case finish state of
  NeedPoints -> failWith "ошибка: недостаточно точек"
  Ready outputs -> do
    _ <- emit lastLinear lastSpline outputs
    pure ()

-- Ошибочная строка не является штатным EOF: хвост сплайна не допечатываем.
reject :: Int -> String -> IO a
reject lineNo reason = failWith ("ошибка: строка " ++ show lineNo ++ ": " ++ reason)

emit :: Maybe Double -> Maybe Double -> [Output] -> IO (Maybe Double, Maybe Double)
emit lastLinear lastSpline [] = pure (lastLinear, lastSpline)
emit lastLinear lastSpline (Output method x y : rest) = do
  let xDouble = fromRational x
      yDouble = fromRational y
      previous = case method of
        Linear -> lastLinear
        Spline -> lastSpline
  unless (finite xDouble && finite yDouble) rangeError
  case previous of
    Just seen | xDouble <= seen -> rangeError
    _ -> pure ()
  putStrLn (label method ++ show xDouble ++ " " ++ show yDouble)
  case method of
    Linear -> emit (Just xDouble) lastSpline rest
    Spline -> emit lastLinear (Just xDouble) rest

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

rangeError :: IO a
rangeError = failWith "ошибка диапазона: результат не представим различимыми конечными Double"

label :: Method -> String
label Linear = "linear: "
label Spline = "spline: "

orderFailure :: Maybe Rational -> Point -> Maybe String
orderFailure Nothing _ = Nothing
orderFailure (Just previous) point
  | px point > previous = Nothing
  | otherwise = Just "абсцисса не возрастает"

parseLine :: String -> Either String Point
parseLine line = case words line of
  [rawX, rawY] -> case (parseNumber rawX, parseNumber rawY) of
    (Just x, Just y) -> Right (Point x y)
    _ -> Left "нужны два конечных числа"
  _ -> Left "нужны два числа"

parseArgs :: [String] -> Either String Config
parseArgs tokens = go tokens (Flags False False Nothing) >>= complete
 where
  go [] flags = Right flags
  go ("--linear" : rest) flags
    | flagLinear flags = Left "ошибка: повтор флага --linear"
    | otherwise = go rest flags{flagLinear = True}
  go ("--spline" : rest) flags
    | flagSpline flags = Left "ошибка: повтор флага --spline"
    | otherwise = go rest flags{flagSpline = True}
  go ["--step"] _ = Left "ошибка: после --step нужно положительное число"
  go ("--step" : raw : rest) flags
    | hasStep flags = Left "ошибка: повтор флага --step"
    | otherwise = case parseNumber raw of
        Just stepSize | stepSize > 0 -> go rest flags{flagStep = Just stepSize}
        _ -> Left "ошибка: шаг должен быть положительным числом"
  go (token : _) _ = Left ("ошибка: неизвестный аргумент " ++ token)

  hasStep flags = case flagStep flags of
    Just _ -> True
    Nothing -> False

complete :: Flags -> Either String Config
complete flags = case (flagLinear flags, flagSpline flags, flagStep flags) of
  (False, False, _) -> Left "ошибка: укажите --linear или --spline и положительный --step"
  (_, _, Nothing) -> Left "ошибка: укажите положительный --step"
  (linearOn, splineOn, Just stepSize) -> Right (Config linearOn splineOn stepSize)

-- Единственный полный разбор без остатка. NaN и бесконечность для Rational не читаются.
parseNumber :: String -> Maybe Rational
parseNumber token = case Numeric.readSigned Numeric.readFloat token of
  [(value, "")] -> Just value
  _ -> Nothing

failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr message
  exitFailure
