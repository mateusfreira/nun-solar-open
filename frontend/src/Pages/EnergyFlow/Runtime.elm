module Pages.EnergyFlow.Runtime exposing
    ( BankState
    , SimInput
    , SimPoint
    , SimResult
    , Solar
    , hourlyProfile
    , simulate
    , solarFromForecast
    , storedWh
    , usableWh
    )

{-| Pure battery-runtime maths: hour-by-hour simulation of the three banks.

  - The main (Felicity) bank powers everything on the inverter's AC output.
  - While the main bank is alive the network is fed through the EcoFlow's AC
    input, so the EcoFlow and the 24V bank hold their charge.
  - Once the main bank hits its cut-off the house goes dark; the network then
    drains the 24V bank first and the EcoFlow battery last.

Hours of the day are in the given (browser) zone.

-}

import Array exposing (Array)
import Pages.EnergyFlow.Forecast as Forecast exposing (FlowModel)
import Pages.EnergyFlow.LocalTime as LocalTime
import Time


type alias BankState =
    { capacityWh : Float, socPct : Float, cutoffPct : Float }


type alias SimInput =
    { start : Int
    , main : BankState
    , b24 : BankState
    , eco : BankState
    , mainDemandW : List Float
    , networkDemandW : List Float
    , srneSolarW : List Float
    , mainSolarW : Int -> Float
    , flow : Maybe FlowModel -- learned from the main bank's BMS; without it the bank gains solar − load
    , hours : Int
    , zone : Time.Zone
    }


type alias SimPoint =
    { t : Int, mainWh : Float, b24Wh : Float, ecoWh : Float, mainSolarW : Float }


type alias SimResult =
    { points : List SimPoint
    , houseOutAt : Maybe Int
    , networkOutAt : Maybe Int
    , mainFullAt : Maybe Int
    , hours : Int
    }


hourMs : Int
hourMs =
    3600000


clampF : Float -> Float -> Float -> Float
clampF lo hi v =
    min hi (max lo v)


storedWh : BankState -> Float
storedWh b =
    (b.capacityWh * clampF 0 100 b.socPct) / 100


usableWh : BankState -> Float
usableWh b =
    max 0 ((b.capacityWh * (min 100 b.socPct - b.cutoffPct)) / 100)


floorWh : BankState -> Float
floorWh b =
    (b.capacityWh * b.cutoffPct) / 100


at : Array Float -> Int -> Float
at arr i =
    Array.get i arr |> Maybe.withDefault 0


type alias Acc =
    { main : Float
    , b24 : Float
    , eco : Float
    , houseOutAt : Maybe Int
    , networkOutAt : Maybe Int
    , mainFullAt : Maybe Int
    , points : List SimPoint
    }


simulate : SimInput -> SimResult
simulate input =
    let
        stepH =
            0.25

        steps =
            round (toFloat input.hours / stepH)

        mainDemand =
            Array.fromList input.mainDemandW

        netDemandA =
            Array.fromList input.networkDemandW

        srneSolarA =
            Array.fromList input.srneSolarW

        mainFloor =
            floorWh input.main

        b24Floor =
            floorWh input.b24

        ecoFloor =
            floorWh input.eco

        cap =
            input.main.capacityWh

        start =
            { main = storedWh input.main
            , b24 = storedWh input.b24
            , eco = storedWh input.eco
            , houseOutAt =
                if storedWh input.main <= mainFloor then
                    Just input.start

                else
                    Nothing
            , networkOutAt = Nothing
            , mainFullAt = Nothing
            , points = [ { t = input.start, mainWh = storedWh input.main, b24Wh = storedWh input.b24, ecoWh = storedWh input.eco, mainSolarW = input.mainSolarW input.start } ]
            }

        step i acc =
            let
                t =
                    input.start + round (toFloat i * stepH * toFloat hourMs)

                hod =
                    LocalTime.hourOf input.zone t

                solar =
                    max 0 (input.mainSolarW t)

                demand =
                    at mainDemand hod

                netDemand =
                    at netDemandA hod

                srneSolar =
                    at srneSolarA hod

                mainAlive =
                    acc.main > mainFloor + 1.0e-6

                -- With the flow learned from the BMS: losses, idle draw, slowdown near full.
                mainNet =
                    (case input.flow of
                        Just f ->
                            Forecast.batteryW f (acc.main / cap * 100) mainAlive solar demand

                        Nothing ->
                            solar - (if mainAlive then demand else 0)
                    )
                        * stepH

                before =
                    acc.main

                main1 =
                    min cap (acc.main + mainNet)

                ( main2, houseOut ) =
                    if mainNet < 0 && main1 <= mainFloor then
                        ( min before mainFloor
                        , case acc.houseOutAt of
                            Nothing ->
                                if before > mainFloor then
                                    Just (t + round (min 1 ((before - mainFloor) / -mainNet) * stepH * toFloat hourMs))

                                else
                                    Nothing

                            x ->
                                x
                        )

                    else
                        ( main1, acc.houseOutAt )

                full =
                    case acc.mainFullAt of
                        Nothing ->
                            if main2 >= cap - 1.0e-6 && before < cap - 1.0e-6 then
                                Just (t + round (min 1 ((cap - before) / max 1.0e-9 mainNet) * stepH * toFloat hourMs))

                            else
                                Nothing

                        x ->
                            x

                b24a =
                    min input.b24.capacityWh (acc.b24 + srneSolar * stepH)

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
                                min need1 (max 0 (acc.eco - ecoFloor))

                            need2 =
                                need1 - fromEco
                        in
                        ( b24a - from24
                        , acc.eco - fromEco
                        , if need2 > 1.0e-6 && acc.networkOutAt == Nothing then
                            let
                                served =
                                    1 - need2 / (netDemand * stepH)
                            in
                            Just (t + round (served * stepH * toFloat hourMs))

                          else
                            acc.networkOutAt
                        )

                    else
                        ( b24a, acc.eco, acc.networkOutAt )

                next =
                    t + round (stepH * toFloat hourMs)

                points =
                    if modBy (round (1 / stepH)) (i + 1) == 0 then
                        { t = next, mainWh = main2, b24Wh = b24b, ecoWh = eco1, mainSolarW = input.mainSolarW next } :: acc.points

                    else
                        acc.points
            in
            { main = main2, b24 = b24b, eco = eco1, houseOutAt = houseOut, networkOutAt = netOut, mainFullAt = full, points = points }

        final =
            List.foldl step start (List.range 0 (steps - 1))
    in
    { points = List.reverse final.points
    , houseOutAt = final.houseOutAt
    , networkOutAt = final.networkOutAt
    , mainFullAt = final.mainFullAt
    , hours = input.hours
    }


{-| Average W per hour-of-day from raw (timestamp, W) samples; missing hours
fall back to the overall mean.
-}
hourlyProfile : Time.Zone -> List ( Int, Float ) -> List Float
hourlyProfile zone samples =
    let
        ( sums, counts ) =
            List.foldl
                (\( ts, v ) ( s, n ) ->
                    if isNaN v || isInfinite v then
                        ( s, n )

                    else
                        let
                            h =
                                LocalTime.hourOf zone ts
                        in
                        ( Array.set h (at s h + max 0 v) s, Array.set h (at n h + 1) n )
                )
                ( Array.repeat 24 0, Array.repeat 24 0 )
                samples

        total =
            Array.foldl (+) 0 sums

        count =
            Array.foldl (+) 0 counts

        mean =
            if count > 0 then
                total / count

            else
                0
    in
    List.range 0 23
        |> List.map
            (\h ->
                if at counts h > 0 then
                    at sums h / at counts h

                else
                    mean
            )


type alias Solar =
    { fn : Int -> Float, forecastUntil : Maybe Int }


{-| Solar W at time t: forecast where available (hourly keys
"YYYY-MM-DD HH:mm:ss"), else the typical-day profile.
-}
solarFromForecast : Time.Zone -> List ( String, Float ) -> List Float -> Solar
solarFromForecast zone watts typical =
    let
        pts =
            watts
                |> List.filterMap (\( k, w ) -> LocalTime.parseLocalDateTime zone k |> Maybe.map (\t -> ( t, w )))
                |> List.sortBy Tuple.first

        typicalA =
            Array.fromList typical

        lastT =
            List.reverse pts |> List.head |> Maybe.map Tuple.first

        firstT =
            List.head pts |> Maybe.map Tuple.first

        fn t =
            case ( firstT, lastT ) of
                ( Just first, Just last ) ->
                    if t < first || t > LocalTime.endOfDay zone last then
                        at typicalA (LocalTime.hourOf zone t)

                    else
                        interpolate t pts

                _ ->
                    at typicalA (LocalTime.hourOf zone t)
    in
    { fn = fn, forecastUntil = lastT |> Maybe.map (LocalTime.endOfDay zone) }


interpolate : Int -> List ( Int, Float ) -> Float
interpolate t pts =
    case pts of
        ( at0, w0 ) :: rest ->
            if at0 > t then
                -- t is before the first point
                0

            else
                case rest of
                    ( bt, bw ) :: _ ->
                        if bt > t then
                            if bt - at0 > 3 * hourMs then
                                0

                            else
                                w0 + ((bw - w0) * toFloat (t - at0)) / toFloat (bt - at0)

                        else
                            interpolate t rest

                    [] ->
                        0

        [] ->
            0
