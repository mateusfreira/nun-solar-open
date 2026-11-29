module Pages.EnergyFlow.Srne exposing
    ( Fault
    , Health
    , HealthState(..)
    , Problem(..)
    , Snapshot
    , chargeKeys
    , classify
    , decodeFaults
    , healthDecoder
    , loadKeys
    , problems
    , stateFromString
    , stateKey
    , voltageKeys
    , voltsToRaw
    )

{-| SRNE MPPT controller health (fault bits → stuck / battery disconnected / …)
and the parameter-block validation rules, ported from the shared TypeScript.
-}

import Bitwise
import Dict exposing (Dict)
import Json.Decode as D


type alias Fault =
    { bit : Int, key : String, severity : String }


faultBits : Dict Int ( String, String )
faultBits =
    Dict.fromList
        [ ( 0, ( "battery_over_discharge", "warning" ) )
        , ( 1, ( "battery_overvoltage", "warning" ) )
        , ( 2, ( "under_voltage_warning", "warning" ) )
        , ( 3, ( "load_short_circuit", "error" ) )
        , ( 4, ( "load_overcurrent", "error" ) )
        , ( 6, ( "over_temperature", "error" ) )
        , ( 7, ( "pv_over_power", "warning" ) )
        , ( 8, ( "pv_short_circuit", "error" ) )
        , ( 9, ( "pv_overvoltage", "error" ) )
        , ( 10, ( "pv_countercurrent", "error" ) )
        , ( 11, ( "pv_working_point_overvoltage", "error" ) )
        , ( 12, ( "pv_reverse", "error" ) )
        , ( 23, ( "battery_not_detected", "error" ) )
        , ( 26, ( "bms_overcharge_protection", "error" ) )
        , ( 27, ( "battery_low_temperature", "warning" ) )
        , ( 28, ( "battery_reverse", "error" ) )
        , ( 31, ( "load_open_circuit", "warning" ) )
        ]


stuckBit : Int
stuckBit =
    26


decodeFaults : Maybe Float -> List Fault
decodeFaults bits =
    case bits of
        Nothing ->
            []

        Just b ->
            if b == 0 then
                []

            else
                let
                    n =
                        Bitwise.shiftRightZfBy 0 (truncate b)
                in
                List.range 0 31
                    |> List.filterMap
                        (\bit ->
                            if Bitwise.and (Bitwise.shiftRightZfBy bit n) 1 == 0 then
                                Nothing

                            else
                                case Dict.get bit faultBits of
                                    Just ( key, sev ) ->
                                        Just { bit = bit, key = key, severity = sev }

                                    Nothing ->
                                        Just { bit = bit, key = "bit_" ++ String.fromInt bit, severity = "warning" }
                        )


type HealthState
    = Ok
    | Warning
    | FaultState
    | Stuck
    | BatteryDisconnected
    | WrongSystemVoltage


stateKey : HealthState -> String
stateKey s =
    case s of
        Ok ->
            "ok"

        Warning ->
            "warning"

        FaultState ->
            "fault"

        Stuck ->
            "stuck"

        BatteryDisconnected ->
            "battery_disconnected"

        WrongSystemVoltage ->
            "wrong_system_voltage"


stateFromString : String -> HealthState
stateFromString s =
    case s of
        "warning" ->
            Warning

        "fault" ->
            FaultState

        "stuck" ->
            Stuck

        "battery_disconnected" ->
            BatteryDisconnected

        "wrong_system_voltage" ->
            WrongSystemVoltage

        _ ->
            Ok


type alias Health =
    { state : HealthState, faults : List Fault, canRestart : Bool }


healthDecoder : D.Decoder Health
healthDecoder =
    D.map3 Health
        (D.field "state" (D.map stateFromString D.string))
        (D.oneOf
            [ D.field "faults"
                (D.list
                    (D.map3 Fault
                        (D.field "bit" D.int)
                        (D.field "key" D.string)
                        (D.oneOf [ D.field "severity" D.string, D.succeed "warning" ])
                    )
                )
            , D.succeed []
            ]
        )
        (D.oneOf [ D.field "canRestart" D.bool, D.succeed False ])


type alias Snapshot =
    { faultBits : Maybe Float
    , batteryVoltage : Maybe Float
    , pvVoltage : Maybe Float
    , pvPower : Maybe Float
    , chargingState : Maybe Float
    , systemVoltageDetected : Maybe Float
    }


noBatteryV : Float
noBatteryV =
    10


fullV : Float
fullV =
    26


classify : Snapshot -> Health
classify s =
    let
        faults =
            decodeFaults s.faultBits

        bv =
            s.batteryVoltage

        disconnected =
            case bv of
                Just v ->
                    v < noBatteryV

                Nothing ->
                    False

        wrongSys =
            case ( s.systemVoltageDetected, bv ) of
                ( Just sys, Just v ) ->
                    sys > 0 && v > sys * 1.5

                _ ->
                    False

        belowFull =
            case bv of
                Nothing ->
                    True

                Just v ->
                    v < fullV

        latched =
            List.any (\f -> f.bit == stuckBit) faults

        pvIdle =
            case ( s.pvVoltage, bv ) of
                ( Just pv, Just v ) ->
                    pv > v + 5 && Maybe.withDefault 0 s.pvPower == 0

                _ ->
                    False
    in
    if disconnected then
        { state = BatteryDisconnected, faults = faults, canRestart = False }

    else if wrongSys then
        { state = WrongSystemVoltage, faults = faults, canRestart = False }

    else if belowFull && (latched || (pvIdle && s.chargingState == Just 0 && List.isEmpty faults)) then
        { state = Stuck, faults = faults, canRestart = not latched }

    else if List.any (\f -> f.severity == "error") faults then
        { state = FaultState, faults = faults, canRestart = True }

    else if not (List.isEmpty faults) then
        { state = Warning, faults = faults, canRestart = False }

    else
        { state = Ok, faults = faults, canRestart = False }



-- Settings (parameter block E001)


{-| Voltage thresholds from highest to lowest, the order the firmware requires.
-}
voltageKeys : List String
voltageKeys =
    [ "overVoltage", "chargeLimit", "equalize", "boost", "float", "boostReturn", "overDischargeReturn", "underVoltageWarning", "overDischarge", "dischargeLimit" ]


loadKeys : List String
loadKeys =
    [ "overDischarge", "overDischargeReturn", "underVoltageWarning", "dischargeLimit" ]


chargeKeys : List String
chargeKeys =
    [ "overVoltage", "chargeLimit", "equalize", "boost", "float", "boostReturn" ]


rawMin : Float
rawMin =
    70


rawMax : Float
rawMax =
    170


chain : List ( String, String, Bool )
chain =
    -- (upper, lower, allowEqual)
    [ ( "overVoltage", "chargeLimit", False )
    , ( "chargeLimit", "equalize", False )
    , ( "equalize", "boost", True )
    , ( "boost", "float", False )
    , ( "float", "boostReturn", False )
    , ( "boostReturn", "overDischargeReturn", False )
    , ( "overDischargeReturn", "underVoltageWarning", False )
    , ( "underVoltageWarning", "overDischarge", False )
    , ( "overDischarge", "dischargeLimit", True )
    ]


r1 : Float -> Float
r1 v =
    toFloat (round (v * 10)) / 10


{-| Volts → raw word at the given nominal system voltage.
-}
voltsToRaw : Float -> Float -> Float
voltsToRaw volts systemVoltage =
    toFloat (round ((volts / (systemVoltage / 12)) * 10))


type Problem
    = Range { key : String, volts : Float, min : Float, max : Float }
    | Order { upper : String, lower : String, upperVolts : Float, lowerVolts : Float, allowEqual : Bool }


{-| Chain/range problems of a full set of raw values (empty = valid).
-}
problems : Dict String Float -> Float -> List Problem
problems raw systemVoltage =
    let
        mult =
            systemVoltage / 12

        get k =
            Dict.get k raw |> Maybe.withDefault (0 / 0)

        v k =
            r1 ((get k / 10) * mult)

        ranges =
            voltageKeys
                |> List.filterMap
                    (\k ->
                        let
                            x =
                                get k
                        in
                        if isNaN x || isInfinite x || x < rawMin || x > rawMax then
                            Just (Range { key = k, volts = v k, min = r1 (7 * mult), max = r1 (17 * mult) })

                        else
                            Nothing
                    )

        orders =
            chain
                |> List.filterMap
                    (\( hi, lo, ge ) ->
                        let
                            ok =
                                if ge then
                                    get hi >= get lo

                                else
                                    get hi > get lo
                        in
                        if ok then
                            Nothing

                        else
                            Just (Order { upper = hi, lower = lo, upperVolts = v hi, lowerVolts = v lo, allowEqual = ge })
                    )
    in
    ranges ++ orders
