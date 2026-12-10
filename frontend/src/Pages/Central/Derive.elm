module Pages.Central.Derive exposing
    ( Alert
    , CarDevice
    , ClimateDevice
    , ControllableDevice
    , Snapshot
    , acModes
    , deriveAlerts
    , deriveDomains
    , findCarDevices
    , findClimateDevices
    , findControllableDevices
    , findPrimaryInverter
    , findQualityDevice
    , findTankDevice
    , num
    , sensorLine
    , staleMs
    )

{-| Pure domain derivations for the Central Dashboard: raw devices + latest
readings → the domain snapshot, alerts and self-sufficiency the gadgets render
(port of central-derive.ts).
-}

import Api exposing (Device, Readings)


num : Readings -> Maybe String -> String -> Maybe Float
num r id metric =
    id |> Maybe.andThen (\i -> Api.metric i metric r) |> Maybe.map .value


{-| A channel unseen for 15 min is "stale".
-}
staleMs : Int
staleMs =
    15 * 60 * 1000


find : (a -> Bool) -> List a -> Maybe a
find f l =
    List.filter f l |> List.head


findPrimaryInverter : List Device -> Maybe Device
findPrimaryInverter devices =
    case find (\d -> d.kind == "felicity_inverter") devices of
        Just d ->
            Just d

        Nothing ->
            find (\d -> d.kind == "srne_controller") devices


{-| Device reporting water\_level (the ultrasonic tank sensor).
-}
findTankDevice : List Device -> Readings -> Maybe Device
findTankDevice devices r =
    find (\d -> num r (Just d.id) "water_level" /= Nothing) devices


{-| Device reporting water\_ph (the 5-in-1 quality tester).
-}
findQualityDevice : List Device -> Readings -> Maybe Device
findQualityDevice devices r =
    find (\d -> num r (Just d.id) "water_ph" /= Nothing) devices


type alias ControllableDevice =
    { id : String
    , name : String
    , on : Maybe Bool
    , reachable : Bool
    }


{-| Tuya switches/plugs can be toggled on/off via the command API.
-}
findControllableDevices : List Device -> Readings -> List ControllableDevice
findControllableDevices devices r =
    devices
        |> List.filter (\d -> d.enabled && List.member d.kind [ "tuya_switch", "tuya_plug" ])
        |> List.map
            (\d ->
                let
                    state =
                        num r (Just d.id) "switch_state"
                in
                { id = d.id, name = d.name, on = Maybe.map (\s -> s == 1) state, reachable = state /= Nothing }
            )


{-| ac\_mode integer ↔ label (TCL connector encoding).
-}
acModes : List String
acModes =
    [ "auto", "cool", "dehumidify", "fan", "heat" ]


type alias ClimateDevice =
    { id : String
    , name : String
    , on : Maybe Bool
    , setTemp : Maybe Float
    , roomTemp : Maybe Float
    , mode : Maybe Float
    , fan : Maybe Float
    , reachable : Bool

    -- The unit dropped off its cloud (ac_online = 0): its values are old and commands cannot reach it.
    , offline : Bool
    }


findClimateDevices : List Device -> Readings -> List ClimateDevice
findClimateDevices devices r =
    devices
        |> List.filter (\d -> d.enabled && d.kind == "tcl_ac")
        |> List.map
            (\d ->
                let
                    v =
                        num r (Just d.id)

                    power =
                        v "ac_power"

                    offline =
                        v "ac_online" == Just 0
                in
                { id = d.id
                , name = d.name
                , on = Maybe.map (\p -> p == 1) power
                , setTemp = v "ac_set_temp"
                , roomTemp = v "ac_room_temp"
                , mode = v "ac_mode"
                , fan = v "ac_fan"
                , reachable = power /= Nothing && not offline
                , offline = offline
                }
            )


type alias CarDevice =
    { id : String
    , name : String
    , soc : Maybe Float
    , range : Maybe Float
    , fuel : Maybe Float
    , locked : Maybe Bool
    , reachable : Bool
    }


findCarDevices : List Device -> Readings -> List CarDevice
findCarDevices devices r =
    devices
        |> List.filter (\d -> d.enabled && d.kind == "byd_car")
        |> List.map
            (\d ->
                let
                    v =
                        num r (Just d.id)

                    soc =
                        v "car_soc"
                in
                { id = d.id
                , name = d.name
                , soc = soc
                , range = v "car_range"
                , fuel = v "car_fuel"
                , locked = v "car_locked" |> Maybe.map (\l -> l == 1)
                , reachable = soc /= Nothing
                }
            )


type alias Snapshot =
    { solarW : Maybe Float
    , consumptionW : Maybe Float
    , batterySoc : Maybe Float
    , batteryFlowW : Float
    , batteryState : String
    , gridW : Maybe Float
    , selfSufficiencyPct : Int
    , tankPct : Maybe Float
    , tankDepth : Maybe Float
    , tankUnit : Maybe String
    , ph : Maybe Float
    , primaryId : Maybe String
    , tankId : Maybe String
    , qualityId : Maybe String
    , carId : Maybe String
    , carName : Maybe String
    , carSoc : Maybe Float
    , carRange : Maybe Float
    , carFuel : Maybe Float
    , carLocked : Maybe Bool
    }


orElse : Maybe a -> Maybe a -> Maybe a
orElse b a =
    case a of
        Just _ ->
            a

        Nothing ->
            b


deriveDomains : List Device -> Readings -> Maybe Float -> Snapshot
deriveDomains devices r batterySoc =
    let
        pid =
            findPrimaryInverter devices |> Maybe.map .id

        tank =
            findTankDevice devices r

        tankId =
            Maybe.map .id tank

        quality =
            findQualityDevice devices r

        car =
            findCarDevices devices r |> List.head

        p =
            num r pid

        consumptionW =
            p "ac_output_power" |> orElse (p "load_power")

        charge =
            p "battery_charge_power" |> Maybe.withDefault 0

        discharge =
            p "battery_discharge_power" |> Maybe.withDefault 0

        gridW =
            p "grid_input_power" |> orElse (p "grid_meter_power")

        cons =
            Maybe.withDefault 0 consumptionW

        selfSufficiency =
            case gridW of
                Just g ->
                    if g > 0 && cons > 0 then
                        max 0 (round ((1 - g / cons) * 100))

                    else
                        100

                Nothing ->
                    100
    in
    { solarW = p "pv_power"
    , consumptionW = consumptionW
    , batterySoc = batterySoc |> orElse (p "battery_soc")
    , batteryFlowW = charge - discharge
    , batteryState =
        if charge > 10 then
            "Charging"

        else if discharge > 10 then
            "Discharging"

        else
            "Idle"
    , gridW = gridW
    , selfSufficiencyPct = selfSufficiency
    , tankPct = num r tankId "water_level"
    , tankDepth = num r tankId "water_depth"
    , tankUnit = tankId |> Maybe.andThen (\i -> Api.metric i "water_depth" r) |> Maybe.andThen .unit
    , ph = num r (Maybe.map .id quality) "water_ph"
    , primaryId = pid
    , tankId = tankId
    , qualityId = Maybe.map .id quality
    , carId = Maybe.map .id car
    , carName = Maybe.map .name car
    , carSoc = car |> Maybe.andThen .soc
    , carRange = car |> Maybe.andThen .range
    , carFuel = car |> Maybe.andThen .fuel
    , carLocked = car |> Maybe.andThen .locked
    }


type alias Alert =
    { key : String
    , severity : String
    , text : String
    }


isStale : Int -> Device -> Bool
isStale now d =
    case d.lastSeen of
        Just ls ->
            now - ls > staleMs

        Nothing ->
            False


{-| Tank-below-threshold + stale-channel alerts ("NEEDS ATTENTION").
-}
deriveAlerts : List Device -> Readings -> Snapshot -> Int -> List Alert
deriveAlerts devices r snap now =
    let
        tankAlert =
            case snap.tankPct of
                Just pct ->
                    let
                        low =
                            num r snap.tankId "tuya_mini_set" |> Maybe.withDefault 20
                    in
                    if pct <= low then
                        [ { key = "tank"
                          , severity =
                                if pct <= low / 2 then
                                    "critical"

                                else
                                    "warn"
                          , text = "Water tank low at " ++ String.fromInt (round pct) ++ "%"
                          }
                        ]

                    else
                        []

                Nothing ->
                    []

        stale =
            List.filter (\d -> d.enabled && isStale now d) devices

        staleAlert =
            if List.isEmpty stale then
                []

            else
                let
                    n =
                        List.length stale
                in
                [ { key = "stale"
                  , severity = "warn"
                  , text =
                        String.fromInt n
                            ++ " sensor"
                            ++ (if n > 1 then
                                    "s"

                                else
                                    ""
                               )
                            ++ " stale: "
                            ++ (stale |> List.map .name |> List.take 3 |> String.join ", ")
                  }
                ]
    in
    tankAlert ++ staleAlert


sensorLine : List Device -> Int -> String
sensorLine devices now =
    let
        active =
            List.filter .enabled devices

        stale =
            List.filter (isStale now) active
    in
    String.fromInt (List.length active) ++ " sensors · " ++ String.fromInt (List.length stale) ++ " stale"

