module Pages.EnergyFlow.Storage exposing
    ( Analysis
    , Anchor
    , BankSoc
    , BankView
    , Banks
    , BmsState(..)
    , Estimate
    , Inputs
    , Row
    , SocSource(..)
    , StorageConfig
    , StorageRuntime
    , analysisDecoder
    , bankDeviceFor
    , bankList
    , bankSoc
    , bmsFreshMs
    , bmsHeldMs
    , compute
    , estimateDecoder
    , forecastDecoder
    , interpolateSoc
    , lifepo4Map
    , mainBankDeviceFor
    , mainBatteryDevice
    , readStorageConfig
    , rowsDecoder
    )

{-| Battery banks, configured per device in `metadata.storage`:

  - main bank → the battery device linked to the inverter (role "battery")
  - 24V bank → the SRNE controller; with socSource "bank" its % comes from a
    `battery_bank` device (the estimate made from the batteries that can be read)
  - main bank with socSource "bank" → its % comes from the `unipower_bms`
    device named by `bankDeviceId` (the bank's own BMS, every pack measured)
  - EcoFlow → the EcoFlow device

-}

import Api exposing (Device, Readings)
import Dict exposing (Dict)
import Json.Decode as D
import Pages.EnergyFlow.BatteryBank as BatteryBank
import Pages.EnergyFlow.Forecast as Forecast
import Pages.EnergyFlow.Runtime as Runtime exposing (BankState, SimResult)
import Time


type alias StorageConfig =
    { capacityWh : Float
    , cellsSeries : Maybe Float
    , cutoffPct : Float
    , socSource : String
    , bankDeviceId : Maybe String
    , description : Maybe String
    }


type SocSource
    = Coulomb
    | VoltageMap
    | DeviceSoc
    | Bms
      -- The batteries' BMS went silent (over an hour): its last value, kept instead of a voltage guess.
    | BmsLast
    | WhatIf


type alias Anchor =
    { kind : String, timestamp : Int, voltage : Float, socPct : Float }


type alias Estimate =
    { socPct : Maybe Float
    , anchor : Maybe Anchor
    , chargeWh : Float
    , dischargeWh : Float
    , chargeEfficiency : Float
    }


type BmsState
    = Fresh
    | Held
    | Silent


type alias BankSoc =
    { deviceId : String
    , state : BmsState
    , socPct : Maybe Float
    , updatedAt : Maybe Int
    , reporting : Int
    , total : Int

    -- True when every battery of the bank is read (a Unipower master reports the
    -- whole bank): the % is measured, not estimated from some of the batteries.
    , measured : Bool

    -- The bank's voltage from the same device (Nothing when it has none).
    , voltageV : Maybe Float
    }


type alias BankView =
    { key : String
    , deviceId : String
    , description : String
    , capacityWh : Float
    , cutoffPct : Float
    , socPct : Maybe Float
    , socSource : SocSource
    , liveSocPct : Maybe Float
    , liveSocSource : SocSource
    , counted : Maybe Estimate
    , noAnchor : Bool
    , bms : Maybe BankSoc
    , storedWh : Float
    , usableWh : Float
    }


type alias Banks =
    { main : Maybe BankView, b24 : Maybe BankView, eco : Maybe BankView }


type alias StorageRuntime =
    { banks : Banks
    , totalCapacityWh : Float
    , totalStoredWh : Float
    , totalUsableWh : Float
    , totalPct : Float
    , sim : Maybe SimResult
    , currentDraw : { mainW : Float, houseOutInMs : Maybe Int }
    , avgDailyUseKwh : Maybe Float
    , forecastUntil : Maybe Int
    , bmsSoc : Maybe Float
    , controllerSoc : Maybe Float
    , flow : Maybe Forecast.Summary -- learned from the main bank's BMS
    , bmsRate : Maybe Forecast.RateEta -- what the BMS measures now, held flat (live only)
    }


type alias Row =
    { timestamp : Int, value : Float }


type alias Analysis =
    { avgDailyUseKwh : Maybe Float, points : List { timestamp : Int, pv : Float, load : Float } }


bmsFreshMs : Int
bmsFreshMs =
    5 * 60000


bmsHeldMs : Int
bmsHeldMs =
    60 * 60000


bankList : Banks -> List BankView
bankList b =
    List.filterMap identity [ b.main, b.b24, b.eco ]



-- Decoders


num : D.Decoder Float
num =
    D.oneOf [ D.float, D.string |> D.andThen (\s -> String.toFloat s |> Maybe.map D.succeed |> Maybe.withDefault (D.fail "nan")) ]


optional : String -> D.Decoder a -> D.Decoder (Maybe a)
optional name dec =
    D.oneOf [ D.field name (D.nullable dec), D.succeed Nothing ]


rowsDecoder : D.Decoder (List Row)
rowsDecoder =
    D.list (D.map2 Row (D.field "timestamp" D.int) (D.field "value" D.float))


estimateDecoder : D.Decoder Estimate
estimateDecoder =
    D.map5 Estimate
        (optional "socPct" D.float)
        (optional "anchor"
            (D.map4 Anchor
                (D.field "kind" D.string)
                (D.field "timestamp" D.int)
                (D.oneOf [ D.field "voltage" D.float, D.succeed 0 ])
                (D.oneOf [ D.field "socPct" D.float, D.succeed 0 ])
            )
        )
        (D.oneOf [ D.field "chargeWh" D.float, D.succeed 0 ])
        (D.oneOf [ D.field "dischargeWh" D.float, D.succeed 0 ])
        (D.oneOf [ D.field "chargeEfficiency" D.float, D.succeed 1 ])


analysisDecoder : D.Decoder Analysis
analysisDecoder =
    D.map2 Analysis
        (D.oneOf [ D.at [ "summary", "avgDailyConsumptionKwh" ] (D.nullable D.float), D.succeed Nothing ])
        (D.oneOf
            [ D.field "weekTimelines"
                (D.list
                    (D.oneOf
                        [ D.field "timeline"
                            (D.list
                                (D.map3 (\t pv load -> { timestamp = t, pv = pv, load = load })
                                    (D.field "timestamp" D.int)
                                    (D.oneOf [ D.field "pvElectricity" D.float, D.succeed (0 / 0) ])
                                    (D.oneOf [ D.field "backupLoad" D.float, D.succeed (0 / 0) ])
                                )
                            )
                        , D.succeed []
                        ]
                    )
                )
                |> D.map List.concat
            , D.succeed []
            ]
        )


{-| `{forecast: {watts: {"YYYY-MM-DD HH:mm:ss": W}}}`
-}
forecastDecoder : D.Decoder (List ( String, Float ))
forecastDecoder =
    D.oneOf
        [ D.at [ "forecast", "watts" ] (D.keyValuePairs D.float)
        , D.succeed []
        ]



-- Config


readStorageConfig : Device -> Maybe StorageConfig
readStorageConfig d =
    let
        dec =
            D.field "storage"
                (D.map6
                    (\cap cells cut src bank desc ->
                        { capacityWh = cap
                        , cellsSeries = cells
                        , cutoffPct = Maybe.withDefault 0 cut
                        , socSource = Maybe.withDefault "device" src
                        , bankDeviceId =
                            bank
                                |> Maybe.andThen
                                    (\b ->
                                        if b == "" then
                                            Nothing

                                        else
                                            Just b
                                    )
                        , description = desc
                        }
                    )
                    (D.oneOf [ D.field "capacityWh" num, D.succeed 0 ])
                    (optional "cellsSeries" num)
                    (optional "cutoffPct" num)
                    (optional "socSource" D.string)
                    (D.oneOf [ D.field "bankDeviceId" (D.nullable D.string), D.succeed Nothing ])
                    (optional "description" D.string)
                )
    in
    case D.decodeValue dec d.metadata of
        Ok cfg ->
            if cfg.capacityWh > 0 then
                Just cfg

            else
                Nothing

        Err _ ->
            Nothing


lifepo4Map : Float -> List ( Float, Float )
lifepo4Map cellsSeries =
    [ ( 42.0, 0 ), ( 45.0, 10 ), ( 48.0, 20 ), ( 48.45, 30 ), ( 48.75, 40 ), ( 48.9, 50 ), ( 49.2, 60 ), ( 49.5, 70 ), ( 49.95, 80 ), ( 50.25, 90 ), ( 54.0, 100 ) ]
        |> List.map (\( v, soc ) -> ( toFloat (round ((v * cellsSeries / 15) * 100)) / 100, soc ))


{-| Linear interpolation through a voltage→SOC table, clamped at its ends.
-}
interpolateSoc : Float -> List ( Float, Float ) -> Float
interpolateSoc voltage map =
    let
        sorted =
            List.sortBy Tuple.first map

        go pts =
            case pts of
                ( lv, ls ) :: ((( hv, hs ) :: _) as rest) ->
                    if voltage >= lv && voltage <= hv then
                        ls + ((voltage - lv) / (hv - lv)) * (hs - ls)

                    else
                        go rest

                [ ( _, s ) ] ->
                    s

                [] ->
                    0
    in
    case ( List.head sorted, List.head (List.reverse sorted) ) of
        ( Just ( lv, ls ), Just ( hv, hs ) ) ->
            if voltage <= lv then
                ls

            else if voltage >= hv then
                hs

            else
                go sorted

        _ ->
            0


stateByAge : Int -> Maybe Int -> BmsState
stateByAge now at =
    case at of
        Just t ->
            if now - t <= bmsFreshMs then
                Fresh

            else if now - t <= bmsHeldMs then
                Held

            else
                Silent

        Nothing ->
            Silent


{-| A `unipower_bms` bank: its master reports the whole bank, every pack included.
-}
unipowerSoc : Readings -> Device -> Int -> BankSoc
unipowerSoc latest dev now =
    let
        soc =
            Api.metric dev.id "battery_soc" latest

        packs =
            Api.metric dev.id "bms_pack_count" latest |> Maybe.map (.value >> round >> max 0) |> Maybe.withDefault 0
    in
    { deviceId = dev.id
    , state = stateByAge now (Maybe.map .timestamp soc)
    , socPct = Maybe.map .value soc
    , updatedAt = Maybe.map .timestamp soc
    , reporting = packs
    , total = packs
    , measured = True
    , voltageV = Api.metric dev.id "battery_voltage" latest |> Maybe.map .value
    }


{-| The estimate of a battery_bank device (or the measured % of a
`unipower_bms` bank), judged by its age.
-}
bankSoc : Readings -> Maybe Device -> Int -> Maybe BankSoc
bankSoc latest bankDev now =
    bankDev
        |> Maybe.andThen
            (\dev ->
              if dev.kind == "unipower_bms" then
                Just (unipowerSoc latest dev now)

              else
                BatteryBank.readConfig dev.metadata
                    |> Maybe.map
                        (\cfg ->
                            let
                                cov =
                                    BatteryBank.coverage cfg

                                soc =
                                    Api.metric dev.id "battery_soc" latest

                                age =
                                    soc |> Maybe.map (\r -> now - r.timestamp)

                                reporting =
                                    Api.metric dev.id "bank_batteries_reporting" latest |> Maybe.map .value
                            in
                            { deviceId = dev.id
                            , state =
                                case age of
                                    Just a ->
                                        if a <= bmsFreshMs then
                                            Fresh

                                        else if a <= bmsHeldMs then
                                            Held

                                        else
                                            Silent

                                    Nothing ->
                                        Silent
                            , socPct = Maybe.map .value soc
                            , updatedAt = Maybe.map .timestamp soc
                            , reporting =
                                case reporting of
                                    Just r ->
                                        min cov.monitored (max 0 (round r))

                                    Nothing ->
                                        cov.monitored
                            , total = cov.batteries
                            , measured = False
                            , voltageV = Api.metric dev.id "battery_voltage" latest |> Maybe.map .value
                            }
                        )
            )



-- The whole storage picture


type alias Inputs =
    { latest : Readings
    , devices : List Device
    , overrides : Maybe (Dict String Float)
    , now : Int
    , zone : Time.Zone
    , estimate : Maybe Estimate
    , v24Hist : Maybe (List Row)
    , analysis : Maybe Analysis
    , netHist : Maybe (List Row)
    , srnePvHist : Maybe (List Row)
    , forecast : Maybe (List ( String, Float ))
    , energyForecast : Maybe Forecast.Summary
    , live : Bool
    }


find : (a -> Bool) -> List a -> Maybe a
find f xs =
    List.filter f xs |> List.head


mainBatteryDevice : List Device -> Maybe Device
mainBatteryDevice devices =
    let
        felId =
            find (\d -> d.enabled && d.kind == "felicity_inverter") devices |> Maybe.map .id
    in
    find
        (\d ->
            Api.metaString [ "role" ] d == Just "battery" && Api.metaString [ "linkedInverterId" ] d == felId && felId /= Nothing
        )
        devices


{-| The battery_bank device the 24 V bank takes its % from (socSource "bank").
-}
bankDeviceFor : List Device -> Maybe Device
bankDeviceFor devices =
    let
        enabled =
            List.filter .enabled devices
    in
    find (\d -> d.kind == "srne_controller") enabled
        |> Maybe.andThen readStorageConfig
        |> Maybe.andThen
            (\cfg ->
                if cfg.socSource /= "bank" then
                    Nothing

                else
                    case cfg.bankDeviceId of
                        Just id ->
                            find (\d -> d.id == id) enabled

                        Nothing ->
                            find (\d -> d.kind == "battery_bank") enabled
            )


{-| The device the main bank takes its % from: socSource "bank" on the main
battery device, `bankDeviceId` naming it (a `unipower_bms` read over RS485, or
a `battery_bank`); without an id, the first enabled one of those types.
-}
mainBankDeviceFor : List Device -> Maybe Device
mainBankDeviceFor devices =
    let
        enabled =
            List.filter .enabled devices
    in
    mainBatteryDevice devices
        |> Maybe.andThen readStorageConfig
        |> Maybe.andThen
            (\cfg ->
                if cfg.socSource /= "bank" then
                    Nothing

                else
                    case cfg.bankDeviceId of
                        Just id ->
                            find (\d -> d.id == id) enabled

                        Nothing ->
                            find (\d -> List.member d.kind [ "battery_bank", "unipower_bms" ]) enabled
            )


median : List Float -> Maybe Float
median xs =
    let
        s =
            List.sort xs

        n =
            List.length s
    in
    if n == 0 then
        Nothing

    else if modBy 2 n == 1 then
        List.drop ((n - 1) // 2) s |> List.head

    else
        case List.drop (n // 2 - 1) s of
            a :: b :: _ ->
                Just ((a + b) / 2)

            _ ->
                Nothing


compute : Inputs -> StorageRuntime
compute inp =
    let
        enabled =
            List.filter .enabled inp.devices

        fel =
            find (\d -> d.kind == "felicity_inverter") enabled

        eco =
            find (\d -> d.kind == "ecoflow_delta") enabled

        srn =
            find (\d -> d.kind == "srne_controller") enabled

        batteryDev =
            mainBatteryDevice inp.devices

        mainCfg =
            batteryDev |> Maybe.andThen readStorageConfig

        b24Cfg =
            srn |> Maybe.andThen readStorageConfig

        ecoCfg =
            eco |> Maybe.andThen readStorageConfig

        val id m =
            id |> Maybe.andThen (\i -> Api.metric i m inp.latest) |> Maybe.map .value

        socFor cfg deviceId voltageRows mapOverride bms =
            let
                deviceSoc noAnchor =
                    { soc = val (Just deviceId) "battery_soc", source = DeviceSoc, counted = Nothing, noAnchor = noAnchor }

                voltageOr noAnchor =
                    if cfg.socSource /= "device" then
                        let
                            map =
                                case mapOverride of
                                    Just m ->
                                        Just m

                                    Nothing ->
                                        cfg.cellsSeries |> Maybe.map lifepo4Map

                            recent =
                                voltageRows
                                    |> Maybe.withDefault []
                                    |> List.filter (\r -> r.timestamp >= inp.now - 15 * 60000)
                                    |> List.map .value

                            v =
                                case median recent of
                                    Just x ->
                                        Just x

                                    Nothing ->
                                        val (Just deviceId) "battery_voltage"
                        in
                        case ( map, v ) of
                            ( Just mp, Just volts ) ->
                                { soc = Just (interpolateSoc volts mp), source = VoltageMap, counted = Nothing, noAnchor = noAnchor }

                            _ ->
                                deviceSoc noAnchor

                    else
                        deviceSoc noAnchor
            in
            if cfg.socSource == "bank" then
                case bms of
                    Just b ->
                        if b.state /= Silent && b.socPct /= Nothing then
                            { soc = b.socPct, source = Bms, counted = Nothing, noAnchor = False }

                        else if b.socPct /= Nothing then
                            -- Silent for long: the last value the batteries gave, labelled with its age. The device's
                            -- own % is a voltage guess (an SRNE reads 100 % while charging a third-full bank).
                            { soc = b.socPct, source = BmsLast, counted = Nothing, noAnchor = False }

                        else
                            deviceSoc False

                    Nothing ->
                        deviceSoc False

            else if cfg.socSource == "inverter" then
                case inp.estimate of
                    Just est ->
                        case ( est.socPct, est.anchor ) of
                            ( Just s, Just _ ) ->
                                { soc = Just s, source = Coulomb, counted = Just est, noAnchor = False }

                            _ ->
                                voltageOr True

                    Nothing ->
                        voltageOr False

            else
                voltageOr False

        bank key cfgM devM socDeviceId voltageRows mapOverride bms =
            case ( cfgM, devM, socDeviceId ) of
                ( Just cfg, Just dev, Just sid ) ->
                    let
                        live =
                            socFor cfg sid voltageRows mapOverride bms

                        override =
                            inp.overrides
                                |> Maybe.andThen (Dict.get key)
                                |> Maybe.andThen
                                    (\o ->
                                        if isNaN o || isInfinite o then
                                            Nothing

                                        else
                                            Just o
                                    )

                        ( soc, source ) =
                            case override of
                                Just o ->
                                    ( Just (max 0 (min 100 o)), WhatIf )

                                Nothing ->
                                    ( live.soc, live.source )

                        st =
                            { capacityWh = cfg.capacityWh, socPct = Maybe.withDefault 0 soc, cutoffPct = cfg.cutoffPct }
                    in
                    Just
                        { key = key
                        , deviceId = dev.id
                        , description = Maybe.withDefault "" cfg.description
                        , capacityWh = cfg.capacityWh
                        , cutoffPct = cfg.cutoffPct
                        , socPct = soc
                        , socSource = source
                        , liveSocPct = live.soc
                        , liveSocSource = live.source
                        , counted = live.counted
                        , noAnchor = live.noAnchor
                        , bms = bms
                        , storedWh =
                            if soc == Nothing then
                                0

                            else
                                Runtime.storedWh st
                        , usableWh =
                            if soc == Nothing then
                                0

                            else
                                Runtime.usableWh st
                        }

                _ ->
                    Nothing

        mainMap =
            batteryDev
                |> Maybe.andThen
                    (\d ->
                        D.decodeValue (D.field "voltageSocMap" (D.list (D.map2 Tuple.pair (D.field "voltage" D.float) (D.field "soc" D.float)))) d.metadata
                            |> Result.toMaybe
                    )

        mainBankDev =
            mainBankDeviceFor inp.devices

        flow =
            inp.energyForecast |> Maybe.andThen (\f -> if f.bankDeviceId /= Nothing && f.bankDeviceId == Maybe.map .id mainBankDev then Just f else Nothing)

        banks =
            { main = bank "main" mainCfg batteryDev (Maybe.map .id fel) Nothing mainMap (bankSoc inp.latest mainBankDev inp.now)
            , b24 = bank "b24" b24Cfg srn (Maybe.map .id srn) inp.v24Hist Nothing (bankSoc inp.latest (bankDeviceFor inp.devices) inp.now)
            , eco = bank "eco" ecoCfg eco (Maybe.map .id eco) Nothing Nothing Nothing
            }

        list =
            bankList banks

        totalCapacityWh =
            List.map .capacityWh list |> List.sum

        totalStoredWh =
            List.map .storedWh list |> List.sum

        totalUsableWh =
            List.map .usableWh list |> List.sum

        points =
            inp.analysis |> Maybe.map .points |> Maybe.withDefault []

        mainDemandW =
            Runtime.hourlyProfile inp.zone (List.map (\p -> ( p.timestamp, p.load )) points)

        typicalSolarW =
            Runtime.hourlyProfile inp.zone (List.map (\p -> ( p.timestamp, p.pv )) points)

        solar =
            Runtime.solarFromForecast inp.zone (Maybe.withDefault [] inp.forecast) typicalSolarW

        mainW =
            val (Maybe.map .id fel) "ac_output_power" |> Maybe.withDefault 0

        asState b =
            case b of
                Just v ->
                    { capacityWh = v.capacityWh, socPct = Maybe.withDefault 0 v.socPct, cutoffPct = v.cutoffPct }

                Nothing ->
                    { capacityWh = 0, socPct = 0, cutoffPct = 0 }

        rowsOf rows =
            rows |> Maybe.withDefault [] |> List.map (\r -> ( r.timestamp, r.value ))

        sim =
            case ( banks.main, inp.netHist ) of
                ( Just m, Just net ) ->
                    if m.socPct /= Nothing && not (List.isEmpty points) then
                        Just
                            (Runtime.simulate
                                { start = inp.now
                                , main = asState banks.main
                                , b24 = asState banks.b24
                                , eco = asState banks.eco
                                , mainDemandW = mainDemandW
                                , networkDemandW = Runtime.hourlyProfile inp.zone (rowsOf (Just net))
                                , srneSolarW = Runtime.hourlyProfile inp.zone (rowsOf inp.srnePvHist)
                                , mainSolarW = solar.fn
                                , flow = Maybe.map .model flow
                                , hours = 72
                                , zone = inp.zone
                                }
                            )

                    else
                        Nothing

                _ ->
                    Nothing
    in
    { banks = banks
    , totalCapacityWh = totalCapacityWh
    , totalStoredWh = totalStoredWh
    , totalUsableWh = totalUsableWh
    , totalPct =
        if totalCapacityWh > 0 then
            (totalStoredWh / totalCapacityWh) * 100

        else
            0
    , sim = sim
    , currentDraw =
        { mainW = mainW
        , houseOutInMs =
            case banks.main of
                Just m ->
                    if mainW > 5 then
                        Just (round ((m.usableWh / mainW) * 3600000))

                    else
                        Nothing

                Nothing ->
                    Nothing
        }
    , avgDailyUseKwh = inp.analysis |> Maybe.andThen .avgDailyUseKwh
    , forecastUntil = solar.forecastUntil
    , bmsSoc = val (Maybe.map .id fel) "battery_soc"
    , controllerSoc = val (Maybe.map .id srn) "battery_soc"
    , flow = flow
    , bmsRate =
        case ( mainBankDev |> Maybe.andThen (\bd -> Api.metric bd.id "battery_power" inp.latest), banks.main, flow ) of
            ( Just w, Just mb, Just f ) ->
                if inp.live && inp.now - w.timestamp < 600000 && mb.liveSocSource == Bms then
                    Maybe.map (\soc -> Forecast.rateEta f.model mb.capacityWh soc mb.cutoffPct w.value) mb.liveSocPct

                else
                    Nothing

            _ ->
                Nothing
    }
