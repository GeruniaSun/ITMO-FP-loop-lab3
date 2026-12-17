module Main (main) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (
    BufferMode (LineBuffering),
    hPutStrLn,
    hSetBuffering,
    isEOF,
    stderr,
    stdout,
 )
import Text.Read (readMaybe)

import Interpolation (Point (..))
import StreamEngine

data Options = Options
    { optionMethods :: [Method]
    , optionStep :: Double
    }

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    arguments <- getArgs
    case parseOptions arguments of
        Left message -> do
            hPutStrLn stderr ("Error: " ++ message)
            hPutStrLn stderr usage
            exitFailure
        Right Nothing -> putStr usage
        Right (Just options) -> run options

run :: Options -> IO ()
run options = loop 1 initialState
  where
    step = optionStep options
    methods = optionMethods options

    reportRow lineNo message =
        reportError ("line " ++ show lineNo ++ ": " ++ message)

    loop lineNo state = do
        atEnd <- isEOF
        if atEnd
            then either reportError printOutputs (finish step methods state)
            else do
                line <- getLine
                case processLine options state line of
                    Left message -> reportRow lineNo message
                    Right Nothing -> loop (lineNo + 1) state
                    Right (Just (nextState, outputs)) -> do
                        printOutputs outputs
                        loop (lineNo + 1) nextState

{- | Pure handling of a single input line: parsing and feeding the point
to the engine. Right Nothing means a line without a point (empty or a comment).
-}
processLine ::
    Options ->
    EngineState ->
    String ->
    Either String (Maybe (EngineState, [Output]))
processLine options state line = case parseRow line of
    Left message -> Left message
    Right Nothing -> Right Nothing
    Right (Just point) ->
        Just
            <$> consumePoint (optionStep options) (optionMethods options) state point

reportError :: String -> IO a
reportError message = do
    hPutStrLn stderr ("Error: " ++ message)
    exitFailure

printOutputs :: [Output] -> IO ()
printOutputs = mapM_ (putStrLn . renderOutput)

renderOutput :: Output -> String
renderOutput (Output method (Point x y)) =
    methodName method ++ ": " ++ show x ++ " " ++ show y
  where
    methodName Linear = "linear"
    methodName (Newton _) = "newton"

parseRow :: String -> Either String (Maybe Point)
parseRow source
    | null stripped = Right Nothing
    | "#" `isPrefixOf` stripped = Right Nothing
    | otherwise =
        case words (map normalizeSeparator stripped) of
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
    "expected a line with two numbers x and y, separated by "
        ++ "a space, ';', ',' or a tab"

parseFinite :: String -> String -> Either String Double
parseFinite name raw =
    case readMaybe raw of
        Just value
            | not (isNaN value || isInfinite value) -> Right value
        _ -> Left (parseFiniteError name raw)

parseFiniteError :: String -> String -> String
parseFiniteError name raw =
    "failed to read a finite number for " ++ name ++ ": " ++ raw

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

parseOptions :: [String] -> Either String (Maybe Options)
parseOptions = go False False 1 4
  where
    go linearRequested newtonRequested step window []
        | step <= 0 || isNaN step || isInfinite step =
            Left "--step must be a finite positive number"
        | window < 2 =
            Left "the Newton window size must be at least 2"
        | otherwise =
            let methods = collectMethods linearRequested newtonRequested window
             in Right (Just (Options methods step))
    go _ _ _ _ ("--help" : _) = Right Nothing
    go _ _ _ _ ("-h" : _) = Right Nothing
    go _ newtonRequested step window ("--linear" : rest) =
        go True newtonRequested step window rest
    go linearRequested _ step window ("--newton" : rest) =
        go linearRequested True step window rest
    go linearRequested newtonRequested _ window ("--step" : raw : rest) = do
        step <- parseFinite "step" raw
        go linearRequested newtonRequested step window rest
    go linearRequested newtonRequested step _ ("-n" : raw : rest) = do
        window <- parseWindow raw
        go linearRequested newtonRequested step window rest
    go linearRequested newtonRequested step _ ("--window" : raw : rest) = do
        window <- parseWindow raw
        go linearRequested newtonRequested step window rest
    go _ _ _ _ ["--step"] = Left "--step requires a number"
    go _ _ _ _ ["-n"] = Left "-n requires an integer"
    go _ _ _ _ ["--window"] = Left "--window requires an integer"
    go _ _ _ _ (unknown : _) = Left ("unknown argument: " ++ unknown)

    parseWindow raw =
        case readMaybe raw of
            Just count | count >= 2 -> Right count
            _ -> Left "the window size must be an integer of at least 2"

collectMethods :: Bool -> Bool -> Int -> [Method]
collectMethods linearRequested newtonRequested window =
    [Linear | linearRequested || not newtonRequested]
        ++ [Newton window | newtonRequested]

usage :: String
usage =
    unlines
        [ "Usage: my_lab3 [--linear] [--newton] [--step NUMBER] [-n POINTS]"
        , "  --linear       piecewise linear interpolation"
        , "  --newton       Newton polynomial on a sliding window"
        , "  --step NUMBER  output grid step (default 1)"
        , "  -n POINTS      Newton window size (default 4)"
        , "Input: one x y point per line; separators: space, ';', ',' or a tab."
        ]
