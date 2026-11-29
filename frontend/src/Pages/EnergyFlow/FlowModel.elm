module Pages.EnergyFlow.FlowModel exposing
    ( BatteryState(..)
    , FlowModel
    , NodeInfo
    , build
    , idleWatts
    , isNetwork
    , isPlug24
    , stateName
    , staleMs
    , val
    )

{-| The real wiring of the off-grid setup, expressed as flows between systems:

    sun → Felicity inverter ⇄ Felicity battery (48V)
          Felicity AC out → house appliances
                          → EcoFlow (AC input)
                          → smart plug "Felicity Sistema 24v" → 24V battery charger
    sun → SRNE controller ⇄ 24V battery
          SRNE load output → EcoFlow DC (XT60) input
    EcoFlow AC out → network (Starlink + office network)

-}

import Api exposing (Device, Readings)
import Dict
import Pages.EnergyFlow.Srne as Srne


{-| Cloud-polled devices (Tuya, FSolar) report every ~5 min; allow a missed poll.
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


stateName : BatteryState -> String
stateName s =
    case s of
        Charging ->
            "charging"

        Discharging ->
            "discharging"

        Idle ->
            "idle"


type alias NodeInfo =
    { id : Maybe String, updatedAt : Maybe Int, stale : Bool }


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
    , felicity : { node : NodeInfo, soc : Maybe Float, batteryState : BatteryState, acOut : Float }
    , ecoflow : { node : NodeInfo, soc : Maybe Float, batteryState : BatteryState, inW : Float, outW : Float }
    , srne :
        { node : NodeInfo
        , soc : Maybe Float
        , batteryState : BatteryState
        , generatedTodayKwh : Maybe Float
        , health : Maybe Srne.Health
        , batteryVoltage : Maybe Float
        }
    , plug24 : { node : NodeInfo, name : String }
    , network : { ids : List String, names : List String, measuredW : Float }
    }


val : Maybe String -> String -> Readings -> Maybe Float
val id metric latest =
    id
        |> Maybe.andThen (\i -> Api.metric i metric latest)
        |> Maybe.map .value
        |> Maybe.andThen
            (\v ->
                if isNaN v || isInfinite v then
                    Nothing

                else
                    Just v
            )


newest : String -> Readings -> Maybe Int
newest id latest =
    Dict.get id latest |> Maybe.andThen (Dict.values >> List.map .timestamp >> List.maximum)


node : Maybe String -> Readings -> Int -> NodeInfo
node id latest now =
    let
        updatedAt =
            id |> Maybe.andThen (\i -> newest i latest)
    in
    { id = id
    , updatedAt = updatedAt
    , stale =
        case updatedAt of
            Nothing ->
                True

            Just t ->
                now - t > staleMs
    }


stateOf : Float -> Float -> BatteryState
stateOf idle netW =
    if netW > idle then
        Charging

    else if netW < -idle then
        Discharging

    else
        Idle


{-| The EcoFlow's inverter loses ~10–25 W converting.
-}
ecoflowLossW : Float
ecoflowLossW =
    30


{-| `/24\s*v/i`
-}
has24v : String -> Bool
has24v name =
    let
        lower =
            String.toLower name
    in
    String.indexes "24" lower
        |> List.any (\i -> String.dropLeft (i + 2) lower |> String.trimLeft |> String.startsWith "v")


isPlug24 : Device -> Bool
isPlug24 d =
    String.startsWith "tuya_" d.kind && has24v d.name


isNetwork : Device -> Bool
isNetwork d =
    let
        n =
            String.toLower d.name
    in
    String.startsWith "tuya_" d.kind && (String.contains "network" n || String.contains "starlink" n || String.contains "rede" n)


find : (a -> Bool) -> List a -> Maybe a
find f xs =
    List.filter f xs |> List.head


build : Readings -> List Device -> Int -> FlowModel
build latest devices now =
    let
        enabled =
            List.filter .enabled devices

        felId =
            find (\d -> d.kind == "felicity_inverter") enabled |> Maybe.map .id

        ecoId =
            find (\d -> d.kind == "ecoflow_delta") enabled |> Maybe.map .id

        srnId =
            find (\d -> d.kind == "srne_controller") enabled |> Maybe.map .id

        plug =
            find isPlug24 enabled

        plugId =
            Maybe.map .id plug

        net =
            List.filter isNetwork enabled

        felicity =
            node felId latest now

        ecoflow =
            node ecoId latest now

        srne =
            node srnId latest now

        plugNode =
            node plugId latest now

        live n w =
            if n.stale then
                0

            else
                case w of
                    Just x ->
                        max 0 x

                    Nothing ->
                        0

        f m =
            val felId m latest

        e m =
            val ecoId m latest

        s m =
            val srnId m latest

        p m =
            val plugId m latest

        plug24On =
            Maybe.withDefault 0 (p "switch_state") > 0

        felicityToPlug24 =
            if plug24On then
                live plugNode (p "power_consumption")

            else
                0

        srneLoad =
            live srne (s "load_power")

        ecoIn =
            live ecoflow (e "input_power")

        ecoOut =
            live ecoflow (e "output_power")

        srneToEcoflow =
            max srneLoad (live ecoflow (e "pv_power"))

        felicityToEcoflow =
            max 0 (ecoIn - srneToEcoflow)

        acOut =
            live felicity (f "ac_output_power")

        felicityToHouse =
            max 0 (acOut - felicityToPlug24 - felicityToEcoflow)

        fBatt =
            if felicity.stale then
                0

            else
                Maybe.withDefault 0 (f "battery_power")

        srneCharge =
            live srne (s "battery_charge_power")

        srnePv =
            live srne (s "pv_power")

        srneToBattery =
            if srneCharge > idleWatts then
                srneCharge

            else if srneLoad > srnePv then
                -(srneLoad - srnePv)

            else
                0

        plugCharging =
            felicityToPlug24 > idleWatts

        hasS =
            srnId |> Maybe.map (\i -> Dict.member i latest) |> Maybe.withDefault False
    in
    { sunToFelicity = live felicity (f "pv_power")
    , sunToSrne = srnePv
    , felicityToBattery = fBatt
    , felicityToHouse = felicityToHouse
    , felicityToEcoflow = felicityToEcoflow
    , felicityToPlug24 = felicityToPlug24
    , plug24On = plug24On
    , srneToBattery = srneToBattery
    , srneToEcoflow = srneToEcoflow
    , ecoflowToNetwork = ecoOut
    , felicity = { node = felicity, soc = f "battery_soc", batteryState = stateOf idleWatts fBatt, acOut = acOut }
    , ecoflow = { node = ecoflow, soc = e "battery_soc", batteryState = stateOf ecoflowLossW (ecoIn - ecoOut), inW = ecoIn, outW = ecoOut }
    , srne =
        { node = srne
        , soc = s "battery_soc"
        , batteryState =
            if plugCharging then
                Charging

            else
                stateOf idleWatts srneToBattery
        , generatedTodayKwh =
            if hasS then
                Just (Maybe.withDefault 0 (s "generation_today_wh") / 1000)

            else
                Nothing
        , health =
            if hasS && not srne.stale && s "fault_bits" /= Nothing then
                Just
                    (Srne.classify
                        { faultBits = s "fault_bits"
                        , batteryVoltage = s "battery_voltage"
                        , pvVoltage = s "pv_voltage"
                        , pvPower = s "pv_power"
                        , chargingState = s "charging_state"
                        , systemVoltageDetected = s "system_voltage_detected"
                        }
                    )

            else
                Nothing
        , batteryVoltage = s "battery_voltage"
        }
    , plug24 = { node = plugNode, name = plug |> Maybe.map .name |> Maybe.withDefault "24V charger plug" }
    , network =
        { ids = List.map .id net
        , names = List.map .name net
        , measuredW = net |> List.map (\d -> val (Just d.id) "power_consumption" latest |> Maybe.withDefault 0) |> List.sum
        }
    }
