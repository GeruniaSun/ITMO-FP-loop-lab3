module Interpolation (
    Point (..),
    linearValue,
    newtonValue,
    median,
) where

data Point = Point {pointX :: Double, pointY :: Double} deriving (Eq, Show)

linearValue :: Point -> Point -> Double -> Double
linearValue left right x
    | x == pointX left = pointY left
    | x == pointX right = pointY right
    | otherwise = pointY left + ratio * (pointY right - pointY left)
  where
    ratio = (x - pointX left) / (pointX right - pointX left)

newtonValue :: [Point] -> Double -> Double
newtonValue points x =
    foldr evaluateTerm 0 (zip (map pointX points) coefficients)
  where
    coefficients = dividedDifferences points
    evaluateTerm (node, coefficient) rest = coefficient + (x - node) * rest

dividedDifferences :: [Point] -> [Double]
dividedDifferences =
    map (value . head)
        . takeWhile (not . null)
        . iterate nextLevel
        . map (\p -> (pointX p, pointX p, pointY p))
  where
    value (_, _, v) = v

    nextLevel level = zipWith step level (tail level)

    step (xLeft, _, v) (_, xRight, v') =
        (xLeft, xRight, (v' - v) / (xRight - xLeft))

median :: [Double] -> Double
median values
    | odd count = values !! middle
    | otherwise = avg (values !! (middle - 1)) (values !! middle)
  where
    count = length values
    middle = count `div` 2
    avg left right = left + (right - left) / 2
