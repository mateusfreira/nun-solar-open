module Pages.Tv.Storage exposing
    ( Analysis
    , BankState
    , BankView
    , Estimate
    , Inputs
    , SimPoint
    , SimResult
    , StorageConfig
    , StorageRuntime
    , analysisDecoder
    , bankSocPct
    , compute
    , devicesFor
    , estimateDecoder
    , fmtDuration
    , forecastDecoder
    , historyDecoder
    , hourlyProfile
    , interpolateSoc
    , lifepo4Map
    , readStorageConfig
    , simulate
    , solarFromForecast
    , storedWh
    , usableWh
    )

{-| Stored energy and "how long can we last" (React energyflow/storage.ts +
runtime.ts): the three banks, each configured in its device's
`metadata.storage`, and an hour-by-hour simulation of the next 3 days.

  - main bank → the battery device linked to the inverter (role "battery"),
    its % counted by the server (`/soc-estimate`)
  - 24V bank → the SRNE controller; with socSource "bank" its % comes from a
    `battery_bank` device while that estimate is recent
  - main bank with socSource "bank" → the % of a `unipower_bms` (or
    `battery_bank`) device while it is recent
  - EcoFlow → the EcoFlow device

-}

import Api exposing (Device, Readings)
import Dict
import Json.Decode as D
import Pages.Tv.Clock as Clock
import Time exposing (Zone)


type alias StorageConfig =
    { capacityWh : Float
    , cellsSeries : Maybe Float
    , cutoffPct : Float
    , socSource : String
    , bankDeviceId : Maybe String
    , description : String
    }


readStorageConfig : Device -> Maybe StorageConfig
readStorageConfig d =
    let
        num =
            D.oneOf [ D.float, D.string |> D.andThen (\s -> String.toFloat s |> Maybe.map D.succeed |> Maybe.withDefault (D.fail "nan")) ]

        dec =
            D.field "storage"
                (D.map6 StorageConfig
                    (D.field "capacityWh" num)
                    (D.maybe (D.field "cellsSeries" num))
                    (D.oneOf [ D.field "cutoffPct" num, D.succeed 0 ])
                    (D.oneOf [ D.field "socSource" D.string, D.succeed "device" ])
                    (D.maybe (D.field "bankDeviceId" D.string) |> D.map (Maybe.andThen (\s -> if s == "" then Nothing else Just s)))
                    (D.oneOf [ D.field "description" D.string, D.succeed "" ])
                )
    in
    case D.decodeValue dec d.metadata of
        Ok c ->
            if c.capacityWh > 0 then
                Just c

            else
                Nothing

        Err _ ->
            Nothing


{-| A `battery_bank` device with a usable `metadata.bank` (branches of batteries in series).
-}
hasBankConfig : Device -> Bool
hasBankConfig d =
    let
        member =
            D.field "ah" D.float |> D.andThen (\ah -> if ah > 0 then D.succeed () else D.fail "ah")

        branch =
            D.field "series" (D.list member) |> D.andThen (\l -> if List.isEmpty l then D.fail "empty" else D.succeed ())
    in
    case D.decodeValue (D.at [ "bank", "branches" ] (D.list branch)) d.metadata of
        Ok l ->
            not (List.isEmpty l)

        Err _ ->
            False


bmsFreshMs : Int
bmsFreshMs =
    5 * 60000


bmsHeldMs : Int
bmsHeldMs =
    60 * 60000


{-| The battery_bank estimate. `stale` once it is over an hour old: the last value the batteries
gave, kept (and marked) rather than the controller's or inverter's voltage guess.
-}
bankSocPct : Readings -> Maybe Device -> Int -> Maybe { pct : Float, stale : Bool }
bankSocPct latest bankDev now =
    case bankDev of
        Just dev ->
            if hasBankConfig dev || dev.kind == "unipower_bms" then
                Api.metric dev.id "battery_soc" latest
                    |> Maybe.map (\r -> { pct = r.value, stale = now - r.timestamp > bmsHeldMs })

            else
                Nothing

        Nothing ->
            Nothing



-- Server answers


type alias Estimate =
    { socPct : Maybe Float, hasAnchor : Bool }


estimateDecoder : D.Decoder Estimate
estimateDecoder =
    D.map2 Estimate
        (D.oneOf [ D.field "socPct" (D.nullable D.float), D.succeed Nothing ])
        (D.oneOf [ D.field "anchor" (D.nullable D.value) |> D.map ((/=) Nothing), D.succeed False ])


type alias Analysis =
    { avgDailyKwh : Maybe Float
    , points : List { timestamp : Int, pv : Float, load : Float }
    }


analysisDecoder : D.Decoder Analysis
analysisDecoder =
    let
        num =
            D.oneOf [ D.float, D.null 0 ]

        point =
            D.map3 (\t pv load -> { timestamp = t, pv = pv, load = load })
                (D.field "timestamp" D.int)
                (D.oneOf [ D.field "pvElectricity" num, D.succeed 0 ])
                (D.oneOf [ D.field "backupLoad" num, D.succeed 0 ])
    in
    D.map2 Analysis
        (D.maybe (D.at [ "summary", "avgDailyConsumptionKwh" ] D.float))
        (D.oneOf [ D.field "weekTimelines" (D.list (D.oneOf [ D.field "timeline" (D.list point), D.succeed [] ])) |> D.map List.concat, D.succeed [] ])


historyDecoder : D.Decoder (List ( Int, Float ))
historyDecoder =
    D.list (D.map2 Tuple.pair (D.field "timestamp" D.int) (D.oneOf [ D.field "value" D.float, D.succeed 0 ]))


forecastDecoder : D.Decoder (List ( String, Float ))
forecastDecoder =
    D.oneOf [ D.at [ "forecast", "watts" ] (D.keyValuePairs D.float), D.succeed [] ]



-- Banks


type alias BankView =
    { key : String
    , deviceId : String
    , capacityWh : Float
    , cutoffPct : Float
    , socPct : Maybe Float

    -- The batteries went silent: socPct is their last value.
    , stale : Bool
    , storedWh : Float
    , usableWh : Float
    }


type alias StorageRuntime =
    { main : Maybe BankView
    , b24 : Maybe BankView
    , eco : Maybe BankView
    , totalCapacityWh : Float
    , totalStoredWh : Float
    , totalPct : Float
    , sim : Maybe SimResult
    }


type alias Inputs =
    { estimate : Maybe Estimate
    , v24Hist : Maybe (List ( Int, Float ))
    , analysis : Maybe Analysis
    , netHist : Maybe (List ( Int, Float ))
    , srnePvHist : Maybe (List ( Int, Float ))
    , forecast : Maybe (List ( String, Float ))
    }


{-| The devices the storage picture is made from: inverter, EcoFlow, SRNE, the main battery, the 24 V bank estimate.
-}
devicesFor : List Device -> { fel : Maybe Device, eco : Maybe Device, srn : Maybe Device, battery : Maybe Device, bank : Maybe Device, mainBank : Maybe Device }
devicesFor devices =
    let
        enabled =
            List.filter .enabled devices

        first f =
            List.filter f enabled |> List.head

        fel =
            first (\d -> d.kind == "felicity_inverter")

        srn =
            first (\d -> d.kind == "srne_controller")

        roleOf d =
            Api.metaString [ "role" ] d

        battery =
            devices
                |> List.filter (\d -> roleOf d == Just "battery" && Api.metaString [ "linkedInverterId" ] d == Maybe.map .id fel)
                |> List.head

        bank =
            case srn |> Maybe.andThen readStorageConfig of
                Just cfg ->
                    if cfg.socSource == "bank" then
                        case cfg.bankDeviceId of
                            Just id ->
                                first (\d -> d.id == id)

                            Nothing ->
                                first (\d -> d.kind == "battery_bank")

                    else
                        Nothing

                Nothing ->
                    Nothing

        -- The main bank read through its batteries' BMS (a unipower_bms on RS485), when set up to use one.
        mainBank =
            case battery |> Maybe.andThen readStorageConfig of
                Just cfg ->
                    if cfg.socSource == "bank" then
                        case cfg.bankDeviceId of
                            Just id ->
                                first (\d -> d.id == id)

                            Nothing ->
                                first (\d -> List.member d.kind [ "battery_bank", "unipower_bms" ])

                    else
                        Nothing

                Nothing ->
                    Nothing
    in
    { fel = fel, eco = first (\d -> d.kind == "ecoflow_delta"), srn = srn, battery = battery, bank = bank, mainBank = mainBank }


median : List Float -> Maybe Float
median xs =
    let
        s =
            List.sort xs

        n =
            List.length s

        nth i =
            s |> List.drop i |> List.head
    in
    if n == 0 then
        Nothing

    else if modBy 2 n == 1 then
        nth ((n - 1) // 2)

    else
        Maybe.map2 (\a b -> (a + b) / 2) (nth (n // 2 - 1)) (nth (n // 2))


interpolateSoc : Float -> List ( Float, Float ) -> Float
interpolateSoc voltage map =
    let
        sorted =
            List.sortBy Tuple.first map

        go pts =
            case pts of
                ( v1, s1 ) :: (( v2, s2 ) as next) :: rest ->
                    if voltage >= v1 && voltage <= v2 then
                        s1 + (voltage - v1) / (v2 - v1) * (s2 - s1)

                    else
                        go (next :: rest)

                [ ( _, s ) ] ->
                    s

                [] ->
                    0
    in
    case ( List.head sorted, List.head (List.reverse sorted) ) of
        ( Just ( vLo, sLo ), Just ( vHi, sHi ) ) ->
            if voltage <= vLo then
                sLo

            else if voltage >= vHi then
                sHi

            else
                go sorted

        _ ->
            0


lifepo4Map : Float -> List ( Float, Float )
lifepo4Map cells =
    [ ( 42.0, 0 ), ( 45.0, 10 ), ( 48.0, 20 ), ( 48.45, 30 ), ( 48.75, 40 ), ( 48.9, 50 ), ( 49.2, 60 ), ( 49.5, 70 ), ( 49.95, 80 ), ( 50.25, 90 ), ( 54.0, 100 ) ]
        |> List.map (\( v, s ) -> ( toFloat (round (v * cells / 15 * 100)) / 100, s ))


voltageMapOf : Device -> Maybe (List ( Float, Float ))
voltageMapOf d =
    D.decodeValue (D.field "voltageSocMap" (D.list (D.map2 Tuple.pair (D.field "voltage" D.float) (D.field "soc" D.float)))) d.metadata
        |> Result.toMaybe


compute : Zone -> Int -> Readings -> List Device -> Inputs -> StorageRuntime
compute zone now latest devices inputs =
    let
        ds =
            devicesFor devices

        val id m =
            id |> Maybe.andThen (\i -> Api.metric i m latest) |> Maybe.map .value

        socFor cfg deviceId voltageRows mapOverride bms =
            if cfg.socSource == "bank" then
                case bms of
                    Just p ->
                        Just p.pct

                    Nothing ->
                        val (Just deviceId) "battery_soc"

            else
                let
                    counted =
                        if cfg.socSource == "inverter" then
                            inputs.estimate
                                |> Maybe.andThen
                                    (\e ->
                                        if e.hasAnchor then
                                            e.socPct

                                        else
                                            Nothing
                                    )

                        else
                            Nothing
                in
                case counted of
                    Just c ->
                        Just c

                    Nothing ->
                        let
                            byVoltage =
                                if cfg.socSource /= "device" then
                                    let
                                        map =
                                            case mapOverride of
                                                Just m ->
                                                    Just m

                                                Nothing ->
                                                    Maybe.map lifepo4Map cfg.cellsSeries

                                        recent =
                                            voltageRows |> Maybe.withDefault [] |> List.filter (\( t, _ ) -> t >= now - 15 * 60000) |> List.map Tuple.second

                                        v =
                                            case median recent of
                                                Just x ->
                                                    Just x

                                                Nothing ->
                                                    val (Just deviceId) "battery_voltage"
                                    in
                                    Maybe.map2 interpolateSoc v map

                                else
                                    Nothing
                        in
                        case byVoltage of
                            Just x ->
                                Just x

                            Nothing ->
                                val (Just deviceId) "battery_soc"

        bank key dev socDevice voltageRows mapOverride bms =
            case ( dev |> Maybe.andThen readStorageConfig, dev, socDevice ) of
                ( Just cfg, Just d, Just sd ) ->
                    let
                        soc =
                            socFor cfg sd.id voltageRows mapOverride bms

                        st =
                            { capacityWh = cfg.capacityWh, socPct = Maybe.withDefault 0 soc, cutoffPct = cfg.cutoffPct }
                    in
                    Just
                        { key = key
                        , deviceId = d.id
                        , capacityWh = cfg.capacityWh
                        , cutoffPct = cfg.cutoffPct
                        , socPct = soc
                        , stale = cfg.socSource == "bank" && (bms |> Maybe.map .stale |> Maybe.withDefault False)
                        , storedWh =
                            if soc == Nothing then
                                0

                            else
                                storedWh st
                        , usableWh =
                            if soc == Nothing then
                                0

                            else
                                usableWh st
                        }

                _ ->
                    Nothing

        main =
            bank "main" ds.battery ds.fel Nothing (ds.battery |> Maybe.andThen voltageMapOf) (bankSocPct latest ds.mainBank now)

        b24 =
            bank "b24" ds.srn ds.srn inputs.v24Hist Nothing (bankSocPct latest ds.bank now)

        eco =
            bank "eco" ds.eco ds.eco Nothing Nothing Nothing

        list =
            List.filterMap identity [ main, b24, eco ]

        totalCapacityWh =
            List.sum (List.map .capacityWh list)

        totalStoredWh =
            List.sum (List.map .storedWh list)

        points =
            inputs.analysis |> Maybe.map .points |> Maybe.withDefault []

        hod t =
            Clock.hour zone t

        mainDemandW =
            hourlyProfile hod (List.map (\p -> ( p.timestamp, p.load )) points)

        typicalSolarW =
            hourlyProfile hod (List.map (\p -> ( p.timestamp, p.pv )) points)

        solar =
            solarFromForecast zone (Maybe.withDefault [] inputs.forecast) typicalSolarW

        asState b =
            case b of
                Just x ->
                    { capacityWh = x.capacityWh, socPct = Maybe.withDefault 0 x.socPct, cutoffPct = x.cutoffPct }

                Nothing ->
                    { capacityWh = 0, socPct = 0, cutoffPct = 0 }

        sim =
            case ( main |> Maybe.andThen .socPct, inputs.netHist ) of
                ( Just _, Just net ) ->
                    if List.isEmpty points then
                        Nothing

                    else
                        Just
                            (simulate
                                { start = now
                                , main = asState main
                                , b24 = asState b24
                                , eco = asState eco
                                , mainDemandW = mainDemandW
                                , networkDemandW = hourlyProfile hod net
                                , srneSolarW = hourlyProfile hod (Maybe.withDefault [] inputs.srnePvHist)
                                , mainSolarW = solar
                                , hours = 72
                                , hourOf = hod
                                }
                            )

                _ ->
                    Nothing
    in
    { main = main
    , b24 = b24
    , eco = eco
    , totalCapacityWh = totalCapacityWh
    , totalStoredWh = totalStoredWh
    , totalPct =
        if totalCapacityWh > 0 then
            totalStoredWh / totalCapacityWh * 100

        else
            0
    , sim = sim
    }



-- Runtime maths (runtime.ts)


type alias BankState =
    { capacityWh : Float, socPct : Float, cutoffPct : Float }


storedWh : BankState -> Float
storedWh b =
    b.capacityWh * clamp 0 100 b.socPct / 100


usableWh : BankState -> Float
usableWh b =
    max 0 (b.capacityWh * (min 100 b.socPct - b.cutoffPct) / 100)


floorWh : BankState -> Float
floorWh b =
    b.capacityWh * b.cutoffPct / 100


type alias SimPoint =
    { t : Int, mainWh : Float, b24Wh : Float, ecoWh : Float, mainSolarW : Float }


type alias SimResult =
    { points : List SimPoint
    , houseOutAt : Maybe Int
    , networkOutAt : Maybe Int
    , mainFullAt : Maybe Int
    , hours : Int
    }


hourMs : Float
hourMs =
    3600000


at : Int -> List Float -> Float
at i l =
    l |> List.drop i |> List.head |> Maybe.withDefault 0


simulate :
    { start : Int
    , main : BankState
    , b24 : BankState
    , eco : BankState
    , mainDemandW : List Float
    , networkDemandW : List Float
    , srneSolarW : List Float
    , mainSolarW : Int -> Float
    , hours : Int
    , hourOf : Int -> Int
    }
    -> SimResult
simulate input =
    let
        stepH =
            0.25

        steps =
            round (toFloat input.hours / stepH)

        mainFloor =
            floorWh input.main

        b24Floor =
            floorWh input.b24

        ecoFloor =
            floorWh input.eco

        main0 =
            storedWh input.main

        first =
            { t = input.start, mainWh = main0, b24Wh = storedWh input.b24, ecoWh = storedWh input.eco, mainSolarW = input.mainSolarW input.start }

        loop i st =
            if i >= steps then
                st

            else
                let
                    t =
                        input.start + round (toFloat i * stepH * hourMs)

                    hod =
                        input.hourOf t

                    solar =
                        max 0 (input.mainSolarW t)

                    mainDemand =
                        at hod input.mainDemandW

                    netDemand =
                        at hod input.networkDemandW

                    srneSolar =
                        at hod input.srneSolarW

                    mainAlive =
                        st.main > mainFloor + 1.0e-6

                    mainNet =
                        (solar
                            - (if mainAlive then
                                mainDemand

                               else
                                0
                              )
                        )
                            * stepH

                    before =
                        st.main

                    main1 =
                        min input.main.capacityWh (st.main + mainNet)

                    ( main2, houseOut ) =
                        if mainNet < 0 && main1 <= mainFloor then
                            ( mainFloor
                            , if st.houseOutAt == Nothing && before > mainFloor then
                                Just (t + round ((before - mainFloor) / (-mainNet / stepH) * hourMs))

                              else
                                st.houseOutAt
                            )

                        else
                            ( main1, st.houseOutAt )

                    mainFull =
                        if st.mainFullAt == Nothing && main2 >= input.main.capacityWh - 1.0e-6 && before < input.main.capacityWh - 1.0e-6 then
                            Just (t + round (stepH * hourMs))

                        else
                            st.mainFullAt

                    b24a =
                        min input.b24.capacityWh (st.b24 + srneSolar * stepH)

                    ( b24b, eco1, netOut ) =
                        if main2 <= mainFloor + 1.0e-6 then
                            let
                                need0 =
                                    netDemand * stepH

                                from24 =
                                    min need0 (max 0 (b24a - b24Floor))

                                need1 =
                                    need0 - from24

                                fromEco =
                                    min need1 (max 0 (st.eco - ecoFloor))

                                need2 =
                                    need1 - fromEco
                            in
                            ( b24a - from24
                            , st.eco - fromEco
                            , if need2 > 1.0e-6 && st.networkOutAt == Nothing then
                                Just (t + round ((1 - need2 / (netDemand * stepH)) * stepH * hourMs))

                              else
                                st.networkOutAt
                            )

                        else
                            ( b24a, st.eco, st.networkOutAt )

                    next =
                        t + round (stepH * hourMs)

                    pts =
                        if modBy (round (1 / stepH)) (i + 1) == 0 then
                            { t = next, mainWh = main2, b24Wh = b24b, ecoWh = eco1, mainSolarW = input.mainSolarW next } :: st.points

                        else
                            st.points
                in
                loop (i + 1) { main = main2, b24 = b24b, eco = eco1, houseOutAt = houseOut, networkOutAt = netOut, mainFullAt = mainFull, points = pts }

        final =
            loop 0
                { main = main0
                , b24 = first.b24Wh
                , eco = first.ecoWh
                , houseOutAt =
                    if main0 <= mainFloor then
                        Just input.start

                    else
                        Nothing
                , networkOutAt = Nothing
                , mainFullAt = Nothing
                , points = [ first ]
                }
    in
    { points = List.reverse final.points
    , houseOutAt = final.houseOutAt
    , networkOutAt = final.networkOutAt
    , mainFullAt = final.mainFullAt
    , hours = input.hours
    }


{-| Average W per hour-of-day from raw (timestamp, W) samples; missing hours fall back to the overall mean.
-}
hourlyProfile : (Int -> Int) -> List ( Int, Float ) -> List Float
hourlyProfile hourOf samples =
    let
        acc =
            List.foldl
                (\( ts, v ) d ->
                    if isNaN v || isInfinite v then
                        d

                    else
                        Dict.update (hourOf ts) (\e -> Just (Maybe.withDefault ( 0, 0 ) e |> (\( s, n ) -> ( s + max 0 v, n + 1 )))) d
                )
                Dict.empty
                samples

        total =
            Dict.values acc |> List.map Tuple.first |> List.sum

        count =
            Dict.values acc |> List.map Tuple.second |> List.sum

        mean =
            if count > 0 then
                total / toFloat count

            else
                0
    in
    List.range 0 23
        |> List.map
            (\h ->
                case Dict.get h acc of
                    Just ( s, n ) ->
                        s / toFloat n

                    Nothing ->
                        mean
            )


endOfDay : Zone -> Int -> Int
endOfDay zone t =
    let
        p =
            Time.millisToPosix t
    in
    Clock.localMillis zone
        { year = Time.toYear zone p
        , month = (Clock.dayKey zone t |> String.slice 5 7 |> String.toInt |> Maybe.withDefault 1)
        , day = Time.toDay zone p
        , hour = 23
        , minute = 59
        , second = 59
        }
        + 999


{-| Solar W at time t: forecast where available (hourly keys "YYYY-MM-DD HH:mm:ss"), else the typical-day profile.
-}
solarFromForecast : Zone -> List ( String, Float ) -> List Float -> Int -> Float
solarFromForecast zone watts typical =
    let
        pts =
            watts
                |> List.filterMap (\( k, w ) -> Clock.parseLocal zone k |> Maybe.map (\t -> ( t, w )))
                |> List.sortBy Tuple.first

        firstT =
            List.head pts |> Maybe.map Tuple.first

        lastEnd =
            List.head (List.reverse pts) |> Maybe.map (Tuple.first >> endOfDay zone)

        typicalAt t =
            at (Clock.hour zone t) typical
    in
    \t ->
        case ( firstT, lastEnd ) of
            ( Just f, Just e ) ->
                if t < f || t > e then
                    typicalAt t

                else
                    let
                        go prev rest =
                            case rest of
                                ( bt, bw ) :: more ->
                                    if bt > t then
                                        case prev of
                                            Nothing ->
                                                0

                                            Just ( atT, aw ) ->
                                                if toFloat (bt - atT) > 3 * hourMs then
                                                    0

                                                else
                                                    aw + (bw - aw) * toFloat (t - atT) / toFloat (bt - atT)

                                    else
                                        go (Just ( bt, bw )) more

                                [] ->
                                    0
                    in
                    go Nothing pts

            _ ->
                typicalAt t


fmtDuration : Int -> String
fmtDuration ms =
    let
        h =
            max 0 (round (toFloat ms / hourMs))
    in
    if h < 1 then
        "under 1 h"

    else if h < 24 then
        String.fromInt h ++ " h"

    else
        let
            d =
                h // 24

            r =
                modBy 24 h
        in
        if r > 0 then
            String.fromInt d ++ " d " ++ String.fromInt r ++ " h"

        else
            String.fromInt d ++ " d"
