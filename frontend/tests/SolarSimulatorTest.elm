module SolarSimulatorTest exposing (suite)

import Expect
import Pages.Planner.Simulator as Sim exposing (TimelinePoint)
import Test exposing (Test, describe, test)


pt : Float -> Float -> Float -> TimelinePoint
pt pv load grid =
    { timestamp = 0, pvElectricity = pv, feedOutput = 0, gridInput = grid, batteryCharging = 0, batteryDischarge = 0, backupLoad = load, meterPower = load, genTotalPower = 0 }


{-| A day: 12 h of 2 kW sun over a 500 W load, then 12 h of darkness.
-}
day : String -> Sim.DayTimeline
day date =
    { date = date, timeline = List.repeat 144 (pt 2000 500 0) ++ List.repeat 144 (pt 0 500 500) }


suite : Test
suite =
    describe "solar-simulator"
        [ test "one point per 5-minute step, indexed across days" <|
            \_ ->
                let
                    r =
                        Sim.simulate [ day "a", day "b" ] 0 0 5 3 1 0
                in
                ( List.length r.points, List.map .index r.points |> List.reverse |> List.head, List.map .dayIndex r.points |> List.maximum )
                    |> Expect.equal ( 576, Just 575, Just 1 )
        , test "no battery: night load comes from the grid, sun covers the day" <|
            \_ ->
                let
                    r =
                        Sim.simulate [ day "a" ] 0 0 0 3 1 0
                in
                ( r.impact.selfSufficiency, r.impact.hoursIndependent, r.impact.maxChargeRateW ) |> Expect.equal ( 50, 12, 0 )
        , test "a big battery carries the night and reduces grid import" <|
            \_ ->
                let
                    r =
                        Sim.simulate [ day "a", day "b" ] 20 0 0 3 1 0
                in
                Expect.all
                    [ \i -> i.selfSufficiency |> Expect.greaterThan 50
                    , \i -> i.gridReduction |> Expect.greaterThan 0
                    , \i -> i.batteryDischargedKwh |> Expect.greaterThan 0
                    , \i -> i.maxChargeRateW |> Expect.equal 5000
                    ]
                    r.impact
        , test "SOC never drops below the 10% BMS floor" <|
            \_ ->
                Sim.simulate [ day "a" ] 5 0 0 3 1 0
                    |> .points
                    |> List.map .batterySoc
                    |> List.minimum
                    |> Maybe.withDefault 0
                    |> Expect.atLeast 10
        , test "extra panels scale PV by (1 + kWp / system kWp)" <|
            \_ ->
                Sim.simulate [ day "a" ] 0 3 0 3 1 0 |> .points |> List.head |> Maybe.map .simPv |> Expect.equal (Just 4000)
        , test "consumption scale and inverter self-consumption add to the load" <|
            \_ ->
                Sim.simulate [ day "a" ] 0 0 0 3 1.5 100 |> .points |> List.head |> Maybe.map .consumption |> Expect.equal (Just 850)
        ]
