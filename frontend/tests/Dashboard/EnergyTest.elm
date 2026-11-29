module Dashboard.EnergyTest exposing (suite)

import Expect
import Pages.Dashboard.Energy as Energy exposing (SocMarkKind(..), TimelinePoint)
import Test exposing (Test, describe, test)
import Time


p : Int -> Float -> ( Int, Float )
p ts v =
    ( ts, v )


base : Int
base =
    -- 2026-09-05T12:00:00Z
    1788609600000


pt : Int -> (TimelinePoint -> TimelinePoint) -> TimelinePoint
pt i over =
    over { timestamp = base + i * 300000, pvElectricity = 0, feedOutput = 0, gridInput = 0, batteryCharging = 0, batteryDischarge = 0, backupLoad = 0, meterPower = 0, genTotalPower = 0 }


close : Float -> Float -> Expect.Expectation
close expected actual =
    Expect.within (Expect.Absolute 1.0e-5) expected actual


suite : Test
suite =
    describe "Dashboard energy arithmetic"
        [ describe "detectSocMarks"
            [ test "marks the moment SoC crosses up to 100% (full)" <|
                \_ -> Energy.detectSocMarks [ p 1 80, p 2 95, p 3 100, p 4 100 ] |> Expect.equal [ { timestamp = 3, kind = Full } ]
            , test "marks the moment SoC crosses down to 0% (empty)" <|
                \_ -> Energy.detectSocMarks [ p 1 20, p 2 5, p 3 0 ] |> Expect.equal [ { timestamp = 3, kind = Empty } ]
            , test "emits a single mark for a sustained plateau at 100%" <|
                \_ -> Energy.detectSocMarks [ p 1 90, p 2 100, p 3 100, p 4 100 ] |> Expect.equal [ { timestamp = 2, kind = Full } ]
            , test "detects both a full then an empty crossing in one series" <|
                \_ -> Energy.detectSocMarks [ p 1 90, p 2 100, p 3 60, p 4 0 ] |> Expect.equal [ { timestamp = 2, kind = Full }, { timestamp = 4, kind = Empty } ]
            , test "re-marks after SoC leaves and returns to 100%" <|
                \_ -> Energy.detectSocMarks [ p 1 80, p 2 100, p 3 70, p 4 100 ] |> Expect.equal [ { timestamp = 2, kind = Full }, { timestamp = 4, kind = Full } ]
            , test "sorts newest-first input before scanning" <|
                \_ -> Energy.detectSocMarks [ p 3 100, p 2 95, p 1 80 ] |> Expect.equal [ { timestamp = 3, kind = Full } ]
            , test "returns nothing when SoC never reaches 100 or 0" <|
                \_ -> Energy.detectSocMarks [ p 1 40, p 2 65, p 3 88, p 4 72 ] |> Expect.equal []
            , test "does not mark a series that starts already at 100" <|
                \_ -> Energy.detectSocMarks [ p 1 100, p 2 100 ] |> Expect.equal []
            , test "ignores non-finite points" <|
                \_ -> Energy.detectSocMarks [ p 1 90, p 2 (0 / 0), p 3 100 ] |> Expect.equal [ { timestamp = 3, kind = Full } ]
            ]
        , describe "computeDailyEnergy consumption"
            [ test "integrates backupLoad into consumptionKwh (12×1000W×5min = 1 kWh)" <|
                \_ ->
                    case Energy.computeDailyEnergy Time.utc (List.map (\i -> pt i (\x -> { x | backupLoad = 1000, pvElectricity = 2000 })) (List.range 0 11)) of
                        [ day ] ->
                            Expect.all [ \d -> close 1 d.consumptionKwh, \d -> close 2 d.pvKwh ] day

                        _ ->
                            Expect.fail "one day"
            , test "consumption is independent of PV" <|
                \_ ->
                    case Energy.computeDailyEnergy Time.utc (List.map (\i -> pt i (\x -> { x | backupLoad = 500 })) (List.range 0 23)) of
                        [ day ] ->
                            Expect.all [ \d -> Expect.equal 0 d.pvKwh, \d -> close 1 d.consumptionKwh ] day

                        _ ->
                            Expect.fail "one day"
            , test "uses backupLoad, not meterPower" <|
                \_ ->
                    Energy.computeDailyEnergy Time.utc (List.map (\i -> pt i (\x -> { x | backupLoad = 1000, meterPower = 9999 })) (List.range 0 11))
                        |> List.map .consumptionKwh
                        |> List.sum
                        |> close 1
            , test "never returns negative consumption" <|
                \_ -> Energy.computeDailyEnergy Time.utc [ pt 0 (\x -> { x | backupLoad = -50 }) ] |> List.map .consumptionKwh |> Expect.equal [ 0 ]
            , test "splits days and sorts them" <|
                \_ -> Energy.computeDailyEnergy Time.utc [ pt 200 identity, pt 0 identity ] |> List.map .date |> Expect.equal [ "2026-09-05", "2026-09-06" ]
            ]
        , describe "other helpers"
            [ test "findPeakPv" <|
                \_ -> Energy.findPeakPv [ pt 0 (\x -> { x | pvElectricity = 10 }), pt 1 (\x -> { x | pvElectricity = 30 }), pt 2 (\x -> { x | pvElectricity = 20 }) ] |> Expect.equal { watts = 30, timestamp = base + 300000 }
            , test "selfConsumptionPct" <|
                \_ -> ( Energy.selfConsumptionPct 10 2.5, Energy.selfConsumptionPct 0 1 ) |> Expect.equal ( 75, 0 )
            , test "computeDailyKwhFromReadings skips gaps over 10 minutes" <|
                \_ ->
                    Energy.computeDailyKwhFromReadings Time.utc [ ( base, 1200 ), ( base + 300000, 1200 ), ( base + 3600000, 1200 ) ]
                        |> List.map .pvKwh
                        |> List.sum
                        |> close 0.1
            , test "interpolateSoc clamps and interpolates" <|
                \_ ->
                    let
                        table =
                            [ ( 52, 100 ), ( 48, 0 ) ]
                    in
                    ( Energy.interpolateSoc 50 table, Energy.interpolateSoc 40 table, Energy.interpolateSoc 60 table ) |> Expect.equal ( 50, 0, 100 )
            , test "toFixed rounds the stored binary value like JavaScript" <|
                \_ -> [ Energy.toFixed 1 0.15, Energy.toFixed 1 0.35, Energy.toFixed 1 0.25, Energy.toFixed 2 1.005, Energy.toFixed 0 2.5, Energy.toFixed 1 -1.26 ] |> Expect.equal [ "0.1", "0.3", "0.3", "1.00", "3", "-1.3" ]
            , test "formatPower" <|
                \_ -> List.map Energy.formatPower [ 0, 850.4, 1500, -2300 ] |> Expect.equal [ "0 W", "850 W", "1.5 kW", "2.3 kW" ]
            , test "compactNumber" <|
                \_ -> List.map Energy.compactNumber [ 1500, 2000, 750, 0.123 ] |> Expect.equal [ "1.5k", "2k", "750", "0.12" ]
            ]
        ]
