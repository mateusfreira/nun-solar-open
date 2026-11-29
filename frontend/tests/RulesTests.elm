module RulesTests exposing (suite)

import Expect
import Json.Decode as D
import Json.Encode as E
import Pages.Rules.Types as T exposing (Cond(..))
import Test exposing (Test, describe, test)
import Ui.RulesMetrics as M


devices : List { id : String, name : String }
devices =
    [ { id = "felicity-1", name = "Main Inverter" } ]


suite : Test
suite =
    describe "Rules"
        [ describe "metric labels"
            [ test "known metric" <| \_ -> Expect.equal "Battery SOC (%)" (M.metricLabel "battery_soc")
            , test "per-inverter metric" <| \_ -> Expect.equal "PV Power (W) — inverter 2" (M.metricLabel "pv_power_2")
            , test "cell voltage" <| \_ -> Expect.equal "Cell 3 Voltage (V)" (M.metricLabel "cell_voltage_3")
            , test "unknown metric keeps its name" <| \_ -> Expect.equal "egg_total" (M.metricLabel "egg_total")
            , test "short label drops the unit" <| \_ -> Expect.equal "Battery SOC" (M.shortLabel "battery_soc")
            , test "short label keeps the inverter suffix" <| \_ -> Expect.equal "PV Power — inverter 2" (M.shortLabel "pv_power_2")
            , test "unit" <| \_ -> Expect.equal "%" (M.metricUnit "battery_soc")
            , test "unit before a comma" <| \_ -> Expect.equal "W" (M.metricUnit "battery_power")
            , test "options: known first, then the others sorted" <|
                \_ ->
                    Expect.equal [ "pv_power", "battery_soc", "a_metric", "z_metric" ]
                        (List.map Tuple.first (M.metricOptions [ "z_metric", "battery_soc", "a_metric", "pv_power" ]))
            , test "weather device metrics by id" <| \_ -> Expect.equal True (List.member "rain_prob_next_10h" (M.deviceMetrics "weather" (Just "virtual")))
            , test "tuya plug metrics by type" <| \_ -> Expect.equal [ "switch_state", "power_consumption", "grid_voltage" ] (M.deviceMetrics "x" (Just "tuya_plug"))
            ]
        , describe "summaries"
            [ test "threshold" <|
                \_ -> Expect.equal "Main Inverter.battery_soc < 20" (T.conditionSummary devices (Single { deviceId = "felicity-1", metricName = "battery_soc", operator = "<", value = 20 }))
            , test "stale" <|
                \_ -> Expect.equal "Main Inverter no data 60m" (T.conditionSummary devices (Stale { deviceId = "felicity-1", metricName = Nothing, staleMinutes = 60 }))
            , test "change with min delta" <|
                \_ -> Expect.equal "unknown-.egg_count went up by ≥ 2" (T.conditionSummary devices (Change { deviceId = "unknown-device", metricName = "egg_count", direction = "up", minDelta = Just 2 }))
            , test "telegram action, truncated and with photo" <|
                \_ ->
                    Expect.equal ("Telegram: " ++ String.repeat 40 "a" ++ "... 📷")
                        (T.actionSummary devices { kind = "telegram_message", targetDeviceId = Nothing, payload = [ ( "message", E.string (String.repeat 50 "a") ), ( "photoDeviceId", E.string "cam" ) ], config = Nothing, onFailure = T.Fallbacks [] })
            ]
        , describe "failure handling"
            [ test "defaults" <|
                \_ ->
                    T.describeFailureBehavior "stop" 300000 0 0
                        |> Expect.all
                            [ String.contains "the rule STOPS" >> Expect.equal True
                            , String.contains "no per-step fallback is configured" >> Expect.equal True
                            , String.contains "retries in 5 min" >> Expect.equal True
                            ]
            , test "plurals and continue" <|
                \_ ->
                    T.describeFailureBehavior "continue" 900000 2 1
                        |> Expect.all
                            [ String.contains "the rule CONTINUES" >> Expect.equal True
                            , String.contains "that step's own 1 fallback step run first" >> Expect.equal True
                            , String.contains "then the 2 \"if any step fails\" steps below run" >> Expect.equal True
                            , String.contains "retries in 15 min" >> Expect.equal True
                            ]
            , test "unlisted retry delay" <| \_ -> Expect.equal "2 min" (T.retryLabel 120000)
            , test "unlisted cooldown" <| \_ -> Expect.equal "1234ms" (T.cooldownLabel 1234)
            ]
        , describe "validation"
            [ test "device action without target" <|
                \_ -> Expect.equal (Just "Steps: all device actions must have a target device") (T.validateActions [ T.emptyAction ] "Steps")
            , test "fallback without message" <|
                \_ ->
                    Expect.equal (Just "Steps → fallback: Telegram actions must have a message")
                        (T.validateActions [ T.withFallbacks [ T.telegramStep ] { kind = "log_event", targetDeviceId = Nothing, payload = [], config = Nothing, onFailure = T.Fallbacks [] } ] "Steps")
            , test "complete steps" <|
                \_ -> Expect.equal Nothing (T.validateActions [ T.setPayload "message" (Just (E.string "hi")) T.telegramStep ] "Steps")
            ]
        , describe "JSON"
            [ test "rule round-trip keeps conditions, fallbacks and the EcoFlow config" <|
                \_ ->
                    let
                        json =
                            """{"id":"r","name":"n","condition":{"logic":"OR","conditions":[{"type":"time","after":"08:00","before":"18:00"},{"type":"stale","deviceId":"d","staleMinutes":30}]},
                               "actions":[{"type":"ecoflow_set_quota","payload":{},"config":{"deviceId":"e","moduleType":5,"operateType":"acOutCfg","params":{"enabled":1,"xboost":255}},
                               "onFailure":[{"type":"telegram_message","payload":{"message":"failed"}}]}],"enabled":true,"cooldownMs":60000}"""
                    in
                    case D.decodeString T.ruleDecoder json of
                        Ok r ->
                            Expect.all
                                [ \_ -> Expect.equal "stop" r.onFailurePolicy
                                , \_ -> Expect.equal 300000 r.retryAfterMs
                                , \_ -> Expect.equal ( 2, "OR" ) (T.flatten r.condition |> Tuple.mapFirst List.length)
                                , \_ ->
                                    Expect.equal """{"type":"ecoflow_set_quota","payload":{},"config":{"deviceId":"e","moduleType":5,"operateType":"acOutCfg","params":{"enabled":1,"xboost":255}},"onFailure":[{"type":"telegram_message","payload":{"message":"failed"}}]}"""
                                        (List.map (T.encodeAction >> E.encode 0) r.actions |> String.concat)
                                ]
                                ()

                        Err e ->
                            Expect.fail (D.errorToString e)
            , test "force-trigger toast lists the failures" <|
                \_ ->
                    Expect.equal ( False, "Rule \"X\" had errors — tuya_set_state: Device offline" )
                        (T.triggerToast "X" { success = False, results = [ { kind = "log_event", ok = True, error = Nothing }, { kind = "tuya_set_state", ok = False, error = Just "Device offline" } ] })
            ]
        ]
