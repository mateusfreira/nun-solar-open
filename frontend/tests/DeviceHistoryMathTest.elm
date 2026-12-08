module DeviceHistoryMathTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Time
import Ui.DeviceHistory.Math as M


minute : Int
minute =
    60000


at : Int -> Float -> M.Point
at m v =
    { timestamp = m * minute, value = v }


suite : Test
suite =
    describe "DeviceHistory.Math"
        [ test "kWh in and out around a zero crossing (same numbers as the closed spec)" <|
            \_ ->
                let
                    pts =
                        List.map (\m -> at m 1200) (List.range 0 60) ++ [ at 61 0 ] ++ List.map (\m -> at m -900) (List.range 62 122)
                in
                case M.energyTotals pts (Just "W") of
                    Just t ->
                        Expect.equal ( round (t.inside * 100), round (t.out * 10000), t.unit ) ( 121, 9075, "kWh" )

                    Nothing ->
                        Expect.fail "no totals"
        , test "no energy across a gap; current gives Ah; other units nothing" <|
            \_ ->
                Expect.equal
                    ( M.energyTotals [ at 0 1000, at 30 1000 ] (Just "W") |> Maybe.map .inside
                    , M.energyTotals (List.map (\m -> at m 10) (List.range 0 60)) (Just "A") |> Maybe.map .inside
                    , M.energyTotals [ at 0 1, at 1 2 ] (Just "%")
                    )
                    ( Just 0, Just 10, Nothing )
        , test "opens on the power flow" <|
            \_ ->
                Expect.equal
                    [ M.pickDefaultMetric [ "battery_voltage", "battery_power" ], M.pickDefaultMetric [ "current", "power_consumption" ], M.pickDefaultMetric [ "temperature" ], M.pickDefaultMetric [] ]
                    [ Just "battery_power", Just "power_consumption", Just "temperature", Nothing ]
        , test "today starts at local midnight; 7 d uses evenly spaced points" <|
            \_ ->
                let
                    now =
                        1796000000000 + 15 * 3600000
                in
                Expect.equal
                    ( modBy 86400000 (M.rangeWindow Time.utc M.Today now).from, (M.rangeWindow Time.utc M.Week now).points, M.isSigned [ at 0 1, at 1 -1 ] )
                    ( 0, Just 720, True )
        ]
