module StreamEngine (
    Method (..),
    Output (..),
    EngineState,
    initialState,
    consumePoint,
    finish,
) where

import Control.Applicative ((<|>))
import Data.Bifunctor (second)
import Data.Maybe (fromMaybe, listToMaybe)

import Interpolation

data Method = Linear | Newton Int deriving (Eq, Show)

data Output = Output Method Point deriving (Eq, Show)

data EngineState = EngineState
    { previousInput :: Maybe Point
    , linearState :: LinearState
    , newtonState :: NewtonState
    }
    deriving (Eq, Show)

data LinearState
    = NoLinearPoints
    | ActiveLinear
        { linearPrevious :: Point
        , linearNextX :: Double
        , linearLastOutputX :: Double
        }
    deriving (Eq, Show)

data NewtonState
    = FillingWindow { newtonWindow :: [Point] }
    | RollingWindow
        { newtonWindow :: [Point]
        , newtonNextX :: Double
        , newtonLastOutputX :: Maybe Double
        , newtonLastPoint :: Point
        }
    deriving (Eq, Show)

data EngineConfig = EngineConfig
    { linearEnabled :: Bool
    , newtonSize :: Maybe Int
    }

engineConfig :: [Method] -> EngineConfig
engineConfig methods =
    EngineConfig
        { linearEnabled = Linear `elem` methods
        , newtonSize = listToMaybe [count | Newton count <- methods]
        }

initialState :: EngineState
initialState =
    EngineState
        { previousInput = Nothing
        , linearState = NoLinearPoints
        , newtonState = FillingWindow []
        }

consumePoint ::
    Double ->
    [Method] ->
    EngineState ->
    Point ->
    Either String (EngineState, [Output])
consumePoint step methods state point = do
    validateOrder (previousInput state) point
    let config = engineConfig methods
    (nextLinear, linearOutputs) <-
        if linearEnabled config
            then second (map (Output Linear)) <$> consumeLinear step (linearState state) point
            else Right (linearState state, [])
    (nextNewton, newtonOutputs) <- case newtonSize config of
        Nothing -> Right (newtonState state, [])
        Just count ->
            second (map (Output (Newton count)))
                <$> consumeNewton step count (newtonState state) point
    pure
        ( state
            { previousInput = Just point
            , linearState = nextLinear
            , newtonState = nextNewton
            }
        , linearOutputs ++ newtonOutputs
        )

finish :: Double -> [Method] -> EngineState -> Either String [Output]
finish step methods state = do
    let config = engineConfig methods
    linearOutputs <-
        if linearEnabled config
            then map (Output Linear) <$> finishLinear (linearState state)
            else Right []
    newtonOutputs <- case newtonSize config of
        Nothing -> Right []
        Just count ->
            map (Output (Newton count)) <$> finishNewton step count (newtonState state)
    pure (linearOutputs ++ newtonOutputs)

validateOrder :: Maybe Point -> Point -> Either String ()
validateOrder Nothing _ = Right ()
validateOrder (Just previous) current
    | pointX current <= pointX previous = Left orderErrorMessage
    | otherwise = Right ()

orderErrorMessage :: String
orderErrorMessage = "x values must strictly increase"

consumeLinear ::
    Double ->
    LinearState ->
    Point ->
    Either String (LinearState, [Point])
consumeLinear step state point =
    case state of
        NoLinearPoints -> do
            next <- advanceByStep step (pointX point)
            pure (ActiveLinear point next (pointX point), [point])
        ActiveLinear previous nextX lastX -> do
            let interpolate = linearValue previous point
            (next, samples, lastSample) <-
                gridUntil step nextX (pointX point) interpolate
            pure (ActiveLinear point next (fromMaybe lastX lastSample), samples)

finishLinear :: LinearState -> Either String [Point]
finishLinear state =
    case state of
        NoLinearPoints -> Right []
        ActiveLinear previous _ lastX
            | pointX previous > lastX -> Right [previous]
            | otherwise -> Right []

consumeNewton ::
    Double ->
    Int ->
    NewtonState ->
    Point ->
    Either String (NewtonState, [Point])
consumeNewton step count state point =
    case state of
        FillingWindow window ->
            let window' = window ++ [point]
             in if length window' < count
                    then Right (FillingWindow window', [])
                    else runWindow window' (pointX (head window')) Nothing
        RollingWindow window start lastX _ ->
            runWindow (drop 1 window ++ [point]) start lastX
  where
    runWindow window start fallback = do
        let boundary = median $ map pointX window
        (next, samples, lastSample) <-
            gridUntil step start boundary (newtonValue window)
        pure
            ( RollingWindow window next (lastSample <|> fallback) point
            , samples
            )

finishNewton :: Double -> Int -> NewtonState -> Either String [Point]
finishNewton step count state =
    case state of
        FillingWindow _ -> Left (newtonPointsError count)
        RollingWindow window start lastX endpoint -> do
            (_, samples, lastSample) <-
                gridUntil step start (pointX endpoint) (newtonValue window)
            let lastX' = lastSample <|> lastX
                endpointSample =
                    case lastX' of
                        Just emitted | pointX endpoint > emitted -> [endpoint]
                        _ -> []
            pure (samples ++ endpointSample)

newtonPointsError :: Int -> String
newtonPointsError count =
    "the Newton method needs at least " ++ show count ++ " points"

gridUntil ::
    Double ->
    Double ->
    Double ->
    (Double -> Double) ->
    Either String (Double, [Point], Maybe Double)
gridUntil step start limit evaluate
    | start > limit + tolerance = Right (start, [], Nothing)
    | start + step <= start =
        Left stepErrorMessage
    | otherwise =
        let count = floor ((limit + tolerance - start) / step) + 1 :: Integer
            sampleAt index = min (start + fromIntegral index * step) limit
            samples =
                [ Point x (evaluate x)
                | index <- [0 .. count - 1]
                , let x = sampleAt index
                ]
            next = start + fromIntegral count * step
            lastSample = Just (sampleAt (count - 1))
         in Right (next, samples, lastSample)
  where
    tolerance = 1e-12 * max 1 (abs limit)

advanceByStep :: Double -> Double -> Either String Double
advanceByStep step x
    | next <= x = Left stepErrorMessage
    | otherwise = Right next
  where
    next = x + step

stepErrorMessage :: String
stepErrorMessage = "step is too small for the current x value"
