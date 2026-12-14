module RulesAcTests exposing (suite)

import Expect
import Json.Encode as E
import Pages.Rules.Ac as Ac
import Pages.Rules.Types as T
import Test exposing (Test, describe, test)
import Ui.RulesMetrics as M


enc : List ( String, E.Value ) -> String
enc payload =
    E.encode 0 (E.object payload)


acStep : String -> List ( String, E.Value ) -> T.Action
acStep target payload =
    { kind = "tcl_set_state", targetDeviceId = Just target, payload = payload, config = Nothing, onFailure = T.emptyAction.onFailure }


suite : Test
suite =
    describe "AC rule step (tcl_set_state)"
        [ test "turning on with mode, setpoint and fan builds the command codes the TCL connector accepts" <|
            \_ ->
                Expect.equal
                    """{"commands":[{"code":"power","value":true},{"code":"mode","value":"cool"},{"code":"temp","value":24},{"code":"fan","value":"auto"}]}"""
                    (enc (Ac.toPayload { power = True, mode = Just "cool", temp = Just 24, fan = Just "auto" }))
        , test "turning off sends only the power command" <|
            \_ ->
                Expect.equal """{"commands":[{"code":"power","value":false}]}"""
                    (enc (Ac.toPayload { power = False, mode = Just "heat", temp = Just 22, fan = Nothing }))
        , test "the setpoint is clamped to 16-31" <|
            \_ -> Expect.equal (Just 31) (Ac.fromPayload [ ( "code", E.string "temp" ), ( "value", E.int 40 ) ]).temp
        , test "round-trips through the stored payload" <|
            \_ ->
                let
                    s =
                        { power = True, mode = Just "dehumidify", temp = Just 26, fan = Just "high" }
                in
                Expect.equal s (Ac.fromPayload (Ac.toPayload s))
        , test "reads hand-written payloads (single code/value, raw ints)" <|
            \_ ->
                Expect.equal
                    [ { power = False, temp = Nothing, mode = Nothing, fan = Nothing }
                    , { power = True, temp = Just 23, mode = Nothing, fan = Nothing }
                    , { power = True, temp = Nothing, mode = Just "heat", fan = Just "mid" }
                    ]
                    [ Ac.fromPayload [ ( "code", E.string "switch_1" ), ( "value", E.bool False ) ]
                    , Ac.fromPayload [ ( "code", E.string "ac_set_temp" ), ( "value", E.string "23" ) ]
                    , Ac.fromPayload [ ( "commands", E.list identity [ E.object [ ( "code", E.string "ac_mode" ), ( "value", E.int 4 ) ], E.object [ ( "code", E.string "windSpeed" ), ( "value", E.int 3 ) ] ] ) ]
                    ]
        , test "summary" <|
            \_ ->
                Expect.equal [ "ON · Cool · 24°C · fan Auto", "ON", "OFF" ]
                    [ Ac.summary { power = True, mode = Just "cool", temp = Just 24, fan = Just "auto" }
                    , Ac.summary { power = True, mode = Nothing, temp = Nothing, fan = Nothing }
                    , Ac.summary { power = False, mode = Nothing, temp = Nothing, fan = Nothing }
                    ]
        , test "the rule list summary names the AC" <|
            \_ ->
                Expect.equal "❄️ Office AC -> ON · Heat · 22°C"
                    (T.actionSummary [ { id = "ac", name = "Office AC" } ] (acStep "ac" (Ac.toPayload { power = True, mode = Just "heat", temp = Just 22, fan = Nothing })))
        , test "an AC step needs an air conditioner" <|
            \_ ->
                Expect.equal (Just "Steps: air conditioner actions must have an air conditioner selected")
                    (T.validateActions [ acStep "" (Ac.toPayload { power = False, mode = Nothing, temp = Nothing, fan = Nothing }) ] "Steps")
        , test "AC metrics are offered as conditions, with labels" <|
            \_ ->
                Expect.equal ( True, "AC Room Temp (C)" )
                    ( List.member "ac_room_temp" (M.deviceMetrics "x" (Just "tcl_ac")), M.metricLabel "ac_room_temp" )
        ]
