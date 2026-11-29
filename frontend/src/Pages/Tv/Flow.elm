module Pages.Tv.Flow exposing
    ( BatteryState(..)
    , FlowModel
    , FlowNode
    , SrneFault
    , SrneHealth
    , build
    , classifySrne
    , decodeSrneFaults
    , fmt
    , idleWatts
    , isNetwork
    , isPlug24
    , staleMs
    , toFixed
    )

{-| The Energy Flow page's model of the off-grid house, as flows between
systems (React components/energyflow/flow-model.ts + shared srne/health.ts):

    sun → Felicity inverter ⇄ Felicity battery (48V)
          Felicity AC out → house appliances
                          → EcoFlow (AC input)
                          → smart plug "Felicity Sistema 24v" → 24V battery charger
    sun → SRNE controller ⇄ 24V battery
          SRNE load output → EcoFlow DC (XT60) input
    EcoFlow AC out → network (Starlink + office network)

-}

import Api exposing (Device, Readings)
import Bitwise
import Dict exposing (Dict)


{-| Cloud-polled devices report every ~5 min; allow a missed poll.
-}
staleMs : Int
staleMs =
    15 * 60000


idleWatts : Float
idleWatts =
    5


type BatteryState
    = Charging
    | Discharging
    | Idle


type alias FlowNode =
    { id : Maybe String, updatedAt : Maybe Int, stale : Bool }


type alias SrneFault =
    { bit : Int, key : String, severity : String }


type alias SrneHealth =
    { state : String, faults : List SrneFault, canRestart : Bool }


type alias FlowModel =
    { sunToFelicity : Float
    , sunToSrne : Float
    , felicityToBattery : Float
    , felicityToHouse : Float
    , felicityToEcoflow : Float
    , felicityToPlug24 : Float
    , plug24On : Bool
    , srneToBattery : Float
    , srneToEcoflow : Float
    , ecoflowToNetwork : Float
    , felicity : { node : FlowNode, soc : Maybe Float, batteryState : BatteryState, acOut : Float }
    , ecoflow : { node : FlowNode, soc : Maybe Float, batteryState : BatteryState, inW : Float, outW : Float }
    , srne : { node : FlowNode, soc : Maybe Float, batteryState : BatteryState, generatedTodayKwh : Maybe Float, health : Maybe SrneHealth, batteryVoltage : Maybe Float }
    , plug24 : { node : FlowNode, name : String }
    , network : { ids : List String, names : List String, measuredW : Float }
    }


type alias Metrics =
    Dict String Api.Reading


val : Maybe Metrics -> String -> Maybe Float
val m key =
    m
        |> Maybe.andThen (Dict.get key)
        |> Maybe.map .value
        |> Maybe.andThen
            (\v ->
                if isNaN v || isInfinite v then
                    Nothing

                else
                    Just v
            )


newest : Maybe Metrics -> Maybe Int
newest m =
    m |> Maybe.map Dict.values |> Maybe.withDefault [] |> List.map .timestamp |> List.maximum


node : Maybe String -> Readings -> Int -> FlowNode
node id latest now =
    let
        updatedAt =
            id |> Maybe.andThen (\i -> newest (Dict.get i latest))
    in
    { id = id
    , updatedAt = updatedAt
    , stale =
        case updatedAt of
            Nothing ->
                True

            Just u ->
                now - u > staleMs
    }


stateOf : Float -> Float -> BatteryState
stateOf idleW netW =
    if netW > idleW then
        Charging

    else if netW < -idleW then
        Discharging

    else
        Idle


{-| The EcoFlow's inverter loses ~10–25 W converting, so output > input while
passing power through is normal — only call it discharging/charging beyond that.
-}
ecoflowLossW : Float
ecoflowLossW =
    30


{-| `/24\s*v/i`: "24" then optional spaces then "v".
-}
has24v : String -> Bool
has24v name =
    let
        lower =
            String.toLower name

        after i =
            String.dropLeft (i + 2) lower |> String.trimLeft |> String.startsWith "v"
    in
    List.any after (String.indexes "24" lower)


isPlug24 : Device -> Bool
isPlug24 d =
    String.startsWith "tuya_" d.kind && has24v d.name


isNetwork : Device -> Bool
isNetwork d =
    let
        lower =
            String.toLower d.name
    in
    String.startsWith "tuya_" d.kind && List.any (\w -> String.contains w lower) [ "network", "starlink", "rede" ]


find : (Device -> Bool) -> List Device -> Maybe Device
find f =
    List.filter f >> List.head


build : Readings -> List Device -> Int -> FlowModel
build latest devices now =
    let
        enabled =
            List.filter .enabled devices

        fel =
            find (\d -> d.kind == "felicity_inverter") enabled

        eco =
            find (\d -> d.kind == "ecoflow_delta") enabled

        srn =
            find (\d -> d.kind == "srne_controller") enabled

        plug =
            find isPlug24 enabled

        net =
            List.filter isNetwork enabled

        metricsOf d =
            d |> Maybe.andThen (\x -> Dict.get x.id latest)

        f =
            metricsOf fel

        e =
            metricsOf eco

        s =
            metricsOf srn

        p =
            metricsOf plug

        felicity =
            node (Maybe.map .id fel) latest now

        ecoflow =
            node (Maybe.map .id eco) latest now

        srne =
            node (Maybe.map .id srn) latest now

        plugNode =
            node (Maybe.map .id plug) latest now

        -- A stale source must not animate as if it were live.
        live n w =
            if n.stale then
                0

            else
                case w of
                    Just x ->
                        max 0 x

                    Nothing ->
                        0

        plug24On =
            Maybe.withDefault 0 (val p "switch_state") > 0

        felicityToPlug24 =
            if plug24On then
                live plugNode (val p "power_consumption")

            else
                0

        srneLoad =
            live srne (val s "load_power")

        ecoIn =
            live ecoflow (val e "input_power")

        ecoOut =
            live ecoflow (val e "output_power")

        srneToEcoflow =
            max srneLoad (live ecoflow (val e "pv_power"))

        felicityToEcoflow =
            max 0 (ecoIn - srneToEcoflow)

        acOut =
            live felicity (val f "ac_output_power")

        felicityToHouse =
            max 0 (acOut - felicityToPlug24 - felicityToEcoflow)

        fBatt =
            if felicity.stale then
                0

            else
                Maybe.withDefault 0 (val f "battery_power")

        srneCharge =
            live srne (val s "battery_charge_power")

        srnePv =
            live srne (val s "pv_power")

        srneToBattery =
            if srneCharge > idleWatts then
                srneCharge

            else if srneLoad > srnePv then
                -(srneLoad - srnePv)

            else
                0

        plugCharging =
            felicityToPlug24 > idleWatts
    in
    { sunToFelicity = live felicity (val f "pv_power")
    , sunToSrne = srnePv
    , felicityToBattery = fBatt
    , felicityToHouse = felicityToHouse
    , felicityToEcoflow = felicityToEcoflow
    , felicityToPlug24 = felicityToPlug24
    , plug24On = plug24On
    , srneToBattery = srneToBattery
    , srneToEcoflow = srneToEcoflow
    , ecoflowToNetwork = ecoOut
    , felicity = { node = felicity, soc = val f "battery_soc", batteryState = stateOf idleWatts fBatt, acOut = acOut }
    , ecoflow = { node = ecoflow, soc = val e "battery_soc", batteryState = stateOf ecoflowLossW (ecoIn - ecoOut), inW = ecoIn, outW = ecoOut }
    , srne =
        { node = srne
        , soc = val s "battery_soc"
        , batteryState =
            if plugCharging then
                Charging

            else
                stateOf idleWatts srneToBattery
        , generatedTodayKwh = s |> Maybe.map (\_ -> Maybe.withDefault 0 (val s "generation_today_wh") / 1000)
        , health =
            if s /= Nothing && not srne.stale && val s "fault_bits" /= Nothing then
                Just
                    (classifySrne
                        { faultBits = val s "fault_bits"
                        , batteryVoltage = val s "battery_voltage"
                        , pvVoltage = val s "pv_voltage"
                        , pvPower = val s "pv_power"
                        , chargingState = val s "charging_state"
                        , systemVoltageDetected = val s "system_voltage_detected"
                        }
                    )

            else
                Nothing
        , batteryVoltage = val s "battery_voltage"
        }
    , plug24 = { node = plugNode, name = plug |> Maybe.map .name |> Maybe.withDefault "24V charger plug" }
    , network =
        { ids = List.map .id net
        , names = List.map .name net
        , measuredW = List.foldl (\d acc -> acc + Maybe.withDefault 0 (val (Dict.get d.id latest) "power_consumption")) 0 net
        }
    }


fmt : Float -> String
fmt w =
    if abs w >= 1000 then
        toFixed 1 (w / 1000) ++ " kW"

    else
        String.fromInt (round w) ++ " W"


{-| JavaScript's Number.toFixed: rounds the exact binary value (so 3.05 → "3.0",
because the double 3.05 is a hair below it); a true tie goes up.
-}
toFixed : Int -> Float -> String
toFixed digits x =
    let
        factor =
            toFloat (10 ^ digits)

        a =
            abs x

        ( p, err ) =
            twoProduct a factor

        fl =
            toFloat (floor p)

        n =
            if p - fl == 0.5 then
                if err < 0 then
                    floor p

                else
                    floor p + 1

            else
                round p

        f =
            round factor

        sign =
            if x < 0 && n /= 0 then
                "-"

            else
                ""
    in
    if digits == 0 then
        sign ++ String.fromInt n

    else
        sign ++ String.fromInt (n // f) ++ "." ++ String.padLeft digits '0' (String.fromInt (modBy f n))


{-| a × b as a float plus its exact rounding error (Dekker).
-}
twoProduct : Float -> Float -> ( Float, Float )
twoProduct a b =
    let
        split v =
            let
                c =
                    134217729 * v

                hi =
                    c - (c - v)
            in
            ( hi, v - hi )

        prod =
            a * b

        ( ah, al ) =
            split a

        ( bh, bl ) =
            split b
    in
    ( prod, ((ah * bh - prod) + ah * bl + al * bh) + al * bl )



-- SRNE controller health (shared/src/srne/health.ts)


faultBits : List ( Int, ( String, String ) )
faultBits =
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


decodeSrneFaults : Maybe Float -> List SrneFault
decodeSrneFaults bits =
    case bits of
        Nothing ->
            []

        Just b ->
            let
                n =
                    round b
            in
            if n == 0 then
                []

            else
                List.range 0 31
                    |> List.filter (\bit -> Bitwise.and (Bitwise.shiftRightZfBy bit n) 1 == 1)
                    |> List.map
                        (\bit ->
                            case List.filter (\( k, _ ) -> k == bit) faultBits of
                                ( _, ( key, sev ) ) :: _ ->
                                    { bit = bit, key = key, severity = sev }

                                [] ->
                                    { bit = bit, key = "bit_" ++ String.fromInt bit, severity = "warning" }
                        )


classifySrne :
    { faultBits : Maybe Float
    , batteryVoltage : Maybe Float
    , pvVoltage : Maybe Float
    , pvPower : Maybe Float
    , chargingState : Maybe Float
    , systemVoltageDetected : Maybe Float
    }
    -> SrneHealth
classifySrne snap =
    let
        faults =
            decodeSrneFaults snap.faultBits

        bv =
            snap.batteryVoltage

        wrongSystem =
            case ( snap.systemVoltageDetected, bv ) of
                ( Just sys, Just v ) ->
                    sys > 0 && v > sys * 1.5

                _ ->
                    False

        belowFull =
            case bv of
                Nothing ->
                    True

                Just v ->
                    v < 26

        latched =
            List.any (\x -> x.bit == 26) faults

        pvIdle =
            case ( snap.pvVoltage, bv ) of
                ( Just pv, Just v ) ->
                    pv > v + 5 && Maybe.withDefault 0 snap.pvPower == 0

                _ ->
                    False
    in
    if Maybe.withDefault 99 bv < 10 then
        { state = "battery_disconnected", faults = faults, canRestart = False }

    else if wrongSystem then
        { state = "wrong_system_voltage", faults = faults, canRestart = False }

    else if belowFull && (latched || (pvIdle && snap.chargingState == Just 0 && List.isEmpty faults)) then
        { state = "stuck", faults = faults, canRestart = not latched }

    else if List.any (\x -> x.severity == "error") faults then
        { state = "fault", faults = faults, canRestart = True }

    else if not (List.isEmpty faults) then
        { state = "warning", faults = faults, canRestart = False }

    else
        { state = "ok", faults = faults, canRestart = False }
