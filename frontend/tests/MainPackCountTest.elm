module MainPackCountTest exposing (suite)

import Expect
import Pages.EnergyFlow.Scene as Scene
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "main bank pack count (scene drawing)"
        [ test "reads the count from the description, else capacity in 4.8 kWh packs, else 4; within 1..8" <|
            \_ ->
                Expect.equal
                    [ Scene.mainPackCount (Just "5 × 15S LiFePO4 · 100 Ah · parallel") (Just 24000)
                    , Scene.mainPackCount (Just "4 x 15S LiFePO4") (Just 19200)
                    , Scene.mainPackCount (Just "LiFePO4 bank") (Just 28800)
                    , Scene.mainPackCount Nothing Nothing
                    , Scene.mainPackCount (Just "20 × packs") (Just 0)
                    ]
                    [ 5, 4, 6, 4, 8 ]
        ]
