module SafetyModelTest exposing (suite)

import Api exposing (Device, Readings)
import Dict
import Expect
import Json.Decode as D
import Json.Encode as E
import Pages.Safety.Model as M exposing (Level(..))
import Test exposing (Test, describe, test)


now : Int
now =
    1800000000000


minute : Int
minute =
    60000


device : String -> String -> Maybe String -> Device
device id name category =
    { id = id
    , name = name
    , kind = "tuya_sensor"
    , connectionInfo = E.object (( "type", E.string "tuya_cloud" ) :: (category |> Maybe.map (\c -> [ ( "category", E.string c ) ]) |> Maybe.withDefault []))
    , enabled = True
    , lastSeen = Nothing
    , metadata = E.null
    }


readings : String -> Int -> List ( String, Float ) -> Readings
readings id age values =
    Dict.singleton id (Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = now - age } )) values))


rule : String -> Bool -> String -> M.Rule
rule id enabled json =
    case D.decodeString M.ruleDecoder ("{\"id\":\"" ++ id ++ "\",\"name\":\"r\",\"enabled\":" ++ (if enabled then "true" else "false") ++ ",\"condition\":" ++ json ++ "}") of
        Ok r ->
            r

        Err e ->
            Debug.todo (D.errorToString e)


suite : Test
suite =
    describe "Safety.Model"
        [ test "a smoke detector: clear, then alarm, low battery and silence are warnings" <|
            \_ ->
                let
                    d =
                        device "s" "Lab smoke" (Just "ywbj")

                    st age values =
                        M.smokeState (readings "s" age values) now d
                in
                [ (st (120 * minute) [ ( "smoke_alarm", 0 ), ( "smoke_battery", 3 ) ]).level
                , (st minute [ ( "smoke_alarm", 1 ) ]).level
                , (st minute [ ( "smoke_battery", 1 ) ]).level
                , (st (660 * minute) [ ( "smoke_battery", 3 ) ]).level
                , (M.smokeState Dict.empty now d).level
                ]
                    |> Expect.equal [ Clear, Alarm, Warn, Warn, Unknown ]
        , test "smoke problems are i18n keys" <|
            \_ ->
                (M.smokeState (readings "s" (660 * minute) [ ( "smoke_battery", 1 ), ( "smoke_fault", 2 ) ]) now (device "s" "x" Nothing)).problems
                    |> Expect.equal [ "safety.smoke.problem.battery", "safety.smoke.problem.fault", "safety.smoke.problem.silent" ]
        , test "a gas detector: leak and CO are alarms, a little gas and offline are warnings" <|
            \_ ->
                let
                    d =
                        device "g" "Gas sensor" (Just "rqbj")

                    st values =
                        M.gasState (readings "g" (2 * minute) values) now d
                in
                [ (st [ ( "gas_alarm", 0 ), ( "gas_level", 0 ), ( "gas_online", 1 ) ]).level
                , (st [ ( "gas_alarm", 1 ), ( "gas_level", 22 ) ]).level
                , (st [ ( "co_alarm", 1 ) ]).level
                , (st [ ( "gas_level", 3 ) ]).level
                , (st [ ( "gas_online", 0 ) ]).level
                ]
                    |> Expect.equal [ Clear, Alarm, Alarm, Warn, Warn ]
        , test "gas problems, in order" <|
            \_ ->
                (M.gasState (readings "g" (200 * minute) [ ( "gas_level", 3 ), ( "gas_online", 0 ), ( "gas_fault", 1 ), ( "gas_self_test", 0 ), ( "gas_preheat", 1 ) ]) now (device "g" "x" Nothing)).problems
                    |> Expect.equal [ "safety.gas.problem.level", "safety.gas.problem.offline", "safety.gas.problem.silent", "safety.gas.problem.fault", "safety.gas.problem.selfTest", "safety.gas.problem.preheat" ]
        , test "detectors are found by category or by their readings" <|
            \_ ->
                [ M.isSmokeDetector Dict.empty (device "a" "a" (Just "ywbj"))
                , M.isSmokeDetector (readings "b" 0 [ ( "smoke_alarm", 0 ) ]) (device "b" "b" Nothing)
                , M.isGasDetector Dict.empty (device "c" "c" (Just "rqbj"))
                , M.isGasDetector Dict.empty (device "d" "d" (Just "ywbj"))
                ]
                    |> Expect.equal [ True, True, True, False ]
        , test "the alerts match existing rules by condition, not by name" <|
            \_ ->
                let
                    rules =
                        [ rule "r1" True "{\"type\":\"change\",\"deviceId\":\"g\",\"metricName\":\"gas_last_alarm_at\",\"direction\":\"up\"}"
                        , rule "r2" False "{\"deviceId\":\"g\",\"metricName\":\"gas_level\",\"operator\":\">=\",\"value\":5}"
                        , rule "r3" True "{\"type\":\"stale\",\"deviceId\":\"s\",\"metricName\":\"smoke_battery\",\"staleMinutes\":600}"
                        ]
                in
                [ M.gasRule rules "gas" "g" |> Maybe.map .id
                , M.gasRule rules "level" "g" |> Maybe.map .id
                , M.gasRule rules "co" "g" |> Maybe.map .id
                , M.smokeRule rules "silent" "s" |> Maybe.map .id
                , M.smokeRule rules "silent" "other" |> Maybe.map .id
                ]
                    |> Expect.equal [ Just "r1", Just "r2", Nothing, Just "r3", Nothing ]
        , test "cooldowns: none for alarms, long for slow problems" <|
            \_ ->
                ( List.map M.gasCooldown M.gasAlertKinds, List.map M.smokeCooldown M.smokeAlertKinds )
                    |> Expect.equal ( [ 0, 0, 1800000, 21600000, 86400000, 10800000, 43200000 ], [ 0, 86400000, 0, 21600000, 43200000 ] )
        , test "a gas rule as stored" <|
            \_ ->
                M.buildGasRule "silent" "g" { name = "n", message = "m" }
                    |> E.encode 0
                    |> Expect.equal "{\"name\":\"n\",\"enabled\":true,\"condition\":{\"type\":\"stale\",\"deviceId\":\"g\",\"metricName\":\"gas_online\",\"staleMinutes\":180},\"actions\":[{\"type\":\"telegram_message\",\"payload\":{\"message\":\"m\",\"chatId\":\"\"}}],\"cooldownMs\":43200000}"
        , test "temperatures: grouped, set-points and nozzle left out, a limit rule colours the row" <|
            \_ ->
                let
                    inv =
                        { id = "inv", name = "Felicity Solar", kind = "felicity_inverter", connectionInfo = E.object [], enabled = True, lastSeen = Nothing, metadata = E.null }

                    all =
                        Dict.union (readings "inv" minute [ ( "inverter_stage_temperature", 67 ), ( "inverter_temperature_2", 58 ), ( "ac_set_temp", 24 ), ( "nozzle_temp", 220 ) ])
                            (readings "uni" minute [ ( "battery_temperature", 27 ) ])

                    uni =
                        { inv | id = "uni", name = "Unipower bank" }

                    rules =
                        [ rule "r" True "{\"deviceId\":\"inv\",\"metricName\":\"inverter_stage_temperature\",\"operator\":\">\",\"value\":65}" ]
                in
                M.tempRows [ inv, uni ] all rules now
                    |> List.map (\r -> ( r.key, r.level, ( r.group, r.unit, r.limit ) ))
                    |> Expect.equal
                        [ ( "uni:battery_temperature", "ok", ( "batteries", Nothing, Nothing ) )
                        , ( "inv:inverter_stage_temperature", "hot", ( "power", Nothing, Just 65 ) )
                        , ( "inv:inverter_temperature_2", "near", ( "power", Just 2, Nothing ) )
                        ]
        , test "the banner level: any alarm or hot row is an alarm, else warnings count" <|
            \_ ->
                let
                    smoke age values =
                        M.smokeState (readings "s" age values) now (device "s" "s" Nothing)
                in
                [ (M.overall [ smoke minute [ ( "smoke_alarm", 0 ) ] ] [] []).level
                , (M.overall [ smoke minute [ ( "smoke_alarm", 1 ) ] ] [] []).level
                , (M.overall [ smoke minute [ ( "smoke_battery", 1 ) ] ] [] []).level
                ]
                    |> Expect.equal [ Clear, Alarm, Warn ]
        , test "hero tiles: the worst detector (first among equals) and the temperatures level" <|
            \_ ->
                let
                    gas id values =
                        M.gasState (readings id (2 * minute) values) now (device id id (Just "rqbj"))

                    a =
                        gas "a" [ ( "gas_alarm", 0 ), ( "gas_level", 0 ), ( "gas_online", 1 ) ]

                    b =
                        gas "b" [ ( "gas_level", 3 ) ]

                    c =
                        gas "c" [ ( "gas_alarm", 1 ), ( "gas_level", 22 ) ]

                    row key level value stale =
                        { key = key, device = device key key Nothing, metric = "m", unit = Nothing, group = "power", label = "l", value = value, at = now, stale = stale, suggested = 60, rule = Nothing, limit = Nothing, level = level }
                in
                Expect.all
                    [ \_ -> [ a, b, c ] |> M.worst .level |> Maybe.map (.device >> .id) |> Expect.equal (Just "c")
                    , \_ -> [ a, b, gas "d" [ ( "gas_level", 4 ) ] ] |> M.worst .level |> Maybe.map (.device >> .id) |> Expect.equal (Just "b")
                    , \_ -> M.worst .level (List.drop 3 [ a, b, c ]) |> Expect.equal Nothing
                    , \_ -> List.map M.tempLevel [ [], [ row "x" "ok" 30 False ], [ row "x" "ok" 30 False, row "y" "near" 55 False ], [ row "y" "near" 55 False, row "z" "hot" 70 False ] ] |> Expect.equal [ Unknown, Clear, Warn, Alarm ]
                    , \_ -> M.hottest [ row "x" "ok" 30 False, row "old" "stale" 90 True, row "y" "near" 55 False, row "y2" "near" 55 False ] |> Maybe.map .key |> Expect.equal (Just "y")
                    , \_ -> M.hottest [ row "old" "stale" 90 True ] |> Expect.equal Nothing
                    , \_ -> List.map M.tempBarWidth [ row "x" "ok" 30 False, row "y" "hot" 90 False, row "z" "ok" 0 False ] |> Expect.equal [ 50, 100, 2 ]
                    ]
                    ()
        , test "alerts on: only rules that exist and are enabled count" <|
            \_ ->
                M.alertsOn [ Just (rule "a" True "{}"), Just (rule "b" False "{}"), Nothing, Just (rule "c" True "{}") ]
                    |> Expect.equal 2
        , test "the gas meter: 0–20 % LEL, the tone by level" <|
            \_ ->
                let
                    st values =
                        M.gasGauge (M.gasState (readings "g" (2 * minute) values) now (device "g" "g" (Just "rqbj")))
                in
                [ st [ ( "gas_level", 0 ) ], st [ ( "gas_level", 3 ) ], st [ ( "gas_level", 5 ) ], st [ ( "gas_alarm", 1 ), ( "gas_level", 22 ) ], st [] ]
                    |> Expect.equal [ ( 0, "" ), ( 15, " is-some" ), ( 25, " is-warn" ), ( 100, " is-alarm" ), ( 0, "" ) ]
        , test "alarm starts: each time the metric goes to 1" <|
            \_ ->
                M.alarmStarts "smoke_alarm" [ ( 50, 0 ), ( 10, 1 ), ( 20, 1 ), ( 30, 0 ), ( 40, 1 ) ]
                    |> List.map .at
                    |> Expect.equal [ 10, 40 ]
        , test "ago like the original" <|
            \_ ->
                List.map M.fmtAgo [ 5000, 1200000, 7200000, -10 ]
                    |> Expect.equal [ "5 s", "20 min", "2 h", "0 s" ]
        ]
