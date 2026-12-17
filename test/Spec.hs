module Main (main) where

import Interpolation
import StreamEngine
import Test.Hspec

main :: IO ()
main = hspec $ do
    describe "Interpolation.linearValue" $ do
        it "returns the value of the left point" $
            linearValue (Point 0 1) (Point 2 5) 0 `shouldBe` 1
        it "returns the value of the right point" $
            linearValue (Point 0 1) (Point 2 5) 2 `shouldBe` 5
        it "interpolates the midpoint of the segment" $
            linearValue (Point 0 1) (Point 2 5) 1 `shouldBe` 3
        it "works with negative values" $
            linearValue (Point (-2) (-4)) (Point 2 4) 0 `shouldBe` 0

    describe "Interpolation.newtonValue" $ do
        it "reproduces a constant" $ do
            let points = [Point 0 5, Point 1 5, Point 2 5]
            newtonValue points 1.5 `shouldBe` 5
        it "reproduces a straight line outside the nodes" $ do
            let points = [Point 0 0, Point 2 4, Point 4 8]
            newtonValue points 3 `shouldBe` 6
        it "reproduces a parabola at a point between the nodes" $ do
            let points = [Point 0 0, Point 1 1, Point 2 4]
            newtonValue points 0.5 `shouldBe` 0.25
        it "returns 0 for an empty list of points" $
            newtonValue [] 1 `shouldBe` 0

    describe "Interpolation.windowBoundary" $ do
        it "takes the middle point for an odd number of points" $ do
            let points = [Point 0 0, Point 1 1, Point 2 4]
            windowBoundary points `shouldBe` 1
        it "takes the average of the two middle x values for an even number of points" $ do
            let points = [Point 0 0, Point 2 1, Point 4 4, Point 6 9]
            windowBoundary points `shouldBe` 3

    describe "StreamEngine.consumePoint" $ do
        it "emits the point itself for the first point with Linear" $
            (snd <$> consumePoint 0.5 [Linear] initialState (Point 0 1))
                `shouldBe` Right [Output Linear (Point 0 1)]
        it "remembers the previous point and rejects a duplicate x" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Linear] initialState (Point 0 1)
            consumePoint 0.5 [Linear] state1 (Point 0 1)
                `shouldBe` Left "x values must strictly increase (duplicate x values are not supported)"
        it "emits values on the step grid for the second point with Linear" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Linear] initialState (Point 0 1)
            (snd <$> consumePoint 0.5 [Linear] state1 (Point 2 3))
                `shouldBe` Right
                    [ Output Linear (Point 0.5 1.5)
                    , Output Linear (Point 1 2)
                    , Output Linear (Point 1.5 2.5)
                    , Output Linear (Point 2 3)
                    ]
        it "rejects non-increasing x values" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Linear] initialState (Point 2 3)
            consumePoint 0.5 [Linear] state1 (Point 2 4)
                `shouldBe` Left "x values must strictly increase (duplicate x values are not supported)"
        it "emits no outputs without methods" $
            (snd <$> consumePoint 0.5 [] initialState (Point 0 1))
                `shouldBe` Right []
        it "accumulates the Newton window and emits values at the third point" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Newton 3] initialState (Point 0 0)
                Right (state2, _) =
                    consumePoint 0.5 [Newton 3] state1 (Point 1 2)
            (snd <$> consumePoint 0.5 [Newton 3] state2 (Point 2 4))
                `shouldBe` Right
                    [ Output (Newton 3) (Point 0 0)
                    , Output (Newton 3) (Point 0.5 1)
                    , Output (Newton 3) (Point 1 2)
                    ]
        it "rejects a too small step" $
            consumePoint 0 [Linear] initialState (Point 0 1)
                `shouldBe` Left "step is too small for the current x value"

    describe "StreamEngine.finish" $ do
        it "emits the last point if it missed the grid" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Linear] initialState (Point 0 1)
                Right (state2, _) =
                    consumePoint 0.5 [Linear] state1 (Point 2 3)
                Right (state3, _) =
                    consumePoint 0.5 [Linear] state2 (Point 2.7 4)
            finish 0.5 [Linear] state3
                `shouldBe` Right [Output Linear (Point 2.7 4)]
        it "emits values on the grid after the window for Newton" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Newton 2] initialState (Point 0 0)
                Right (state2, _) =
                    consumePoint 0.5 [Newton 2] state1 (Point 2 4)
            -- Straight line y = 2x, the window [0, 2] interpolates it exactly.
            finish 0.5 [Newton 2] state2
                `shouldBe` Right
                    [ Output (Newton 2) (Point 1.5 3)
                    , Output (Newton 2) (Point 2 4)
                    ]
        it "reports an error when there are not enough Newton points" $ do
            let Right (state1, _) =
                    consumePoint 0.5 [Newton 3] initialState (Point 0 1)
            finish 0.5 [Newton 3] state1
                `shouldBe` Left "the Newton method needs at least 3 points"
        it "returns an empty list for the initial state" $
            finish 0.5 [Linear] initialState `shouldBe` Right []
