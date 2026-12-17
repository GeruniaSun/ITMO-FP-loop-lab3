module Main (main) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, isEOF, stderr, stdout)
import Text.Read (readMaybe)

import Interpolation (Point (..))
import StreamEngine

data Options = Options {optionMethods :: [Method], optionStep :: Double}

defaultStep :: Double
defaultStep = 1

defaultWindow :: Int
defaultWindow = 4

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    arguments <- getArgs
    case parseOptions arguments of
        Left message -> reportError [message, usage]
        Right Nothing -> putStr usage
        Right (Just options) -> run options

run :: Options -> IO ()
run options = loop 1 initialState
  where
    step = optionStep options
    methods = optionMethods options
    reportRow lineNo message = reportError ["line " ++ show lineNo ++ ": " ++ message]

    loop :: Int -> EngineState -> IO ()
    loop lineNo state = do
        atEnd <- isEOF
        if atEnd
            then either (\message -> reportError [message]) printOutputs (finish step methods state)
            else do
                line <- getLine
                case processLine step methods state line of
                    Left message -> reportRow lineNo message
                    Right Nothing -> loop (lineNo + 1) state
                    Right (Just (nextState, outputs)) -> do
                        printOutputs outputs
                        loop (lineNo + 1) nextState

processLine ::
    Double -> [Method] -> EngineState -> String -> Either String (Maybe (EngineState, [Output]))
processLine step methods state line =
    parseRow line >>= traverse (consumePoint step methods state)

reportError :: [String] -> IO a
reportError [] = exitFailure
reportError (first : rest) = do
    hPutStrLn stderr ("Error: " ++ first)
    mapM_ (hPutStrLn stderr) rest
    exitFailure

printOutputs :: [Output] -> IO ()
printOutputs = mapM_ (putStrLn . renderOutput)

renderOutput :: Output -> String
renderOutput (Output method (Point x y)) = methodName method ++ ": " ++ show x ++ " " ++ show y

parseRow :: String -> Either String (Maybe Point)
parseRow source
    | null stripped = Right Nothing
    | "#" `isPrefixOf` stripped = Right Nothing
    | otherwise = case words (map normalizeSeparator stripped) of
        [rawX, rawY] -> do
            x <- parseFinite "x" rawX
            y <- parseFinite "y" rawY
            pure (Just (Point x y))
        _ -> Left rowFormatMessage
  where
    stripped = trim source

    normalizeSeparator c
        | c `elem` ";,\t" = ' '
        | otherwise = c

rowFormatMessage :: String
rowFormatMessage =
    "expected a line with two numbers x and y, separated by a space, ';', ',' or a tab"

parseFinite :: String -> String -> Either String Double
parseFinite name raw =
    case readMaybe raw of
        Just value | isFinite value -> Right value
        _ -> Left (parseFiniteError name raw)

parseFiniteError :: String -> String -> String
parseFiniteError name raw = "failed to read a finite number for " ++ name ++ ": " ++ raw

isFinite :: Double -> Bool
isFinite value = not (isNaN value || isInfinite value)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

parseOptions :: [String] -> Either String (Maybe Options)
parseOptions = go False False defaultStep defaultWindow
  where
    go linearRequested newtonRequested step window []
        | not (isFinite step) || step <= 0 = Left stepRangeMessage
        | window < 2 = Left windowRangeMessage
        | otherwise =
            Right (Just (Options (collectMethods linearRequested newtonRequested window) step))
    go _ _ _ _ (flag : _)
        | flag `elem` ["--help", "-h"] = Right Nothing
    go _ newtonRequested step window ("--linear" : rest) = go True newtonRequested step window rest
    go linearRequested _ step window ("--newton" : rest) = go linearRequested True step window rest
    go linearRequested newtonRequested _ window ("--step" : rest) = do
        (raw, rest') <- requireValue "--step" "a number" rest
        step <- parseFinite "step" raw
        go linearRequested newtonRequested step window rest'
    go linearRequested newtonRequested step _ (flag : rest)
        | flag `elem` ["-n", "--window"] = do
            (raw, rest') <- requireValue flag "an integer" rest
            window <- parseWindow raw
            go linearRequested newtonRequested step window rest'
    go _ _ _ _ (unknown : _) = Left ("unknown argument: " ++ unknown)

    requireValue flag what [] = Left (flag ++ " requires " ++ what)
    requireValue _ _ (raw : rest) = Right (raw, rest)

    parseWindow raw = case readMaybe raw of
        Just count | count >= 2 -> Right count
        _ -> Left windowRangeMessage

stepRangeMessage :: String
stepRangeMessage = "step must be a finite positive number"

windowRangeMessage :: String
windowRangeMessage = "the Newton window size must be an integer of at least 2"

collectMethods :: Bool -> Bool -> Int -> [Method]
collectMethods linearRequested newtonRequested window =
    [Linear | linearRequested || not newtonRequested] ++ [Newton window | newtonRequested]

usage :: String
usage =
    unlines
        [ "Usage: lab3 [--linear] [--newton] [--step NUMBER] [-n POINTS]"
        , "  --linear       piecewise linear interpolation"
        , "  --newton       Newton polynomial on a sliding window"
        , "  --step NUMBER  output grid step (default 1)"
        , "  -n POINTS      Newton window size (default 4)"
        , "Input: one x y point per line; separators: space, ';', ',' or a tab."
        ]
