module Pages.Dashboard.Energy exposing
    ( ChartHistory
    , DailyEnergy
    , PeakPv
    , SocMark
    , SocMarkKind(..)
    , TimelinePoint
    , TodayEnergy
    , chartHistoryDecoder
    , compactNumber
    , computeDailyEnergy
    , computeDailyKwhFromReadings
    , dateKey
    , detectSocMarks
    , emptyToday
    , findPeakPv
    , formatPower
    , interpolateSoc
    , pointsDecoder
    , selfConsumptionPct
    , timelineField
    , toFixed
    , todayEnergy
    )

{-| Energy arithmetic of the dashboard (the original's utils/energy-calc,
soc-marks, battery-soc interpolation and number formatting). Pure.
-}

import Dict
import Json.Decode as D
import Time
import TimeFmt


type alias TimelinePoint =
    { timestamp : Int
    , pvElectricity : Float
    , feedOutput : Float
    , gridInput : Float
    , batteryCharging : Float
    , batteryDischarge : Float
    , backupLoad : Float
    , meterPower : Float
    , genTotalPower : Float
    }


timelineField : String -> TimelinePoint -> Float
timelineField f p =
    case f of
        "pvElectricity" ->
            p.pvElectricity

        "feedOutput" ->
            p.feedOutput

        "gridInput" ->
            p.gridInput

        "batteryCharging" ->
            p.batteryCharging

        "batteryDischarge" ->
            p.batteryDischarge

        "backupLoad" ->
            p.backupLoad

        "meterPower" ->
            p.meterPower

        "genTotalPower" ->
            p.genTotalPower

        _ ->
            0


type alias DailyEnergy =
    { date : String
    , pvKwh : Float
    , selfConsumedKwh : Float
    , gridInputKwh : Float
    , feedOutputKwh : Float
    , consumptionKwh : Float
    }


type alias PeakPv =
    { watts : Float, timestamp : Int }


type alias ChartHistory =
    { days : List ( String, Float )
    , timeline : List TimelinePoint
    }


numField : String -> D.Decoder Float
numField name =
    D.oneOf [ D.field name (D.oneOf [ D.float, D.null 0 ]), D.succeed 0 ]


pointDecoder : D.Decoder TimelinePoint
pointDecoder =
    D.map8 (\ts pv feed grid ch dis backup meter -> TimelinePoint ts pv feed grid ch dis backup meter 0)
        (D.field "timestamp" D.int)
        (D.field "pvElectricity" D.float)
        (numField "feedOutput")
        (numField "gridInput")
        (numField "batteryCharging")
        (numField "batteryDischarge")
        (numField "backupLoad")
        (numField "meterPower")
        |> D.andThen (\p -> numField "genTotalPower" |> D.map (\g -> { p | genTotalPower = g }))


{-| Points missing a timestamp or PV value are dropped.
-}
chartHistoryDecoder : D.Decoder ChartHistory
chartHistoryDecoder =
    D.map2 ChartHistory
        (D.oneOf
            [ D.field "days" (D.list (D.map2 Tuple.pair (D.field "date" D.string) (numField "pvOutputKwh")))
            , D.succeed []
            ]
        )
        (D.oneOf
            [ D.field "timeline" (D.list (D.maybe pointDecoder) |> D.map (List.filterMap identity))
            , D.succeed []
            ]
        )


{-| `/api/devices/:id/readings` rows: `{timestamp, value}`.
-}
pointsDecoder : D.Decoder (List ( Int, Float ))
pointsDecoder =
    D.list (D.maybe (D.map2 Tuple.pair (D.field "timestamp" D.int) (D.field "value" D.float)))
        |> D.map (List.filterMap identity)


dateKey : Time.Zone -> Int -> String
dateKey zone ts =
    let
        p =
            TimeFmt.parts zone ts
    in
    p.year ++ "-" ++ p.month ++ "-" ++ p.day


{-| Daily kWh totals; each point is a 5-minute interval in W.
-}
computeDailyEnergy : Time.Zone -> List TimelinePoint -> List DailyEnergy
computeDailyEnergy zone timeline =
    let
        factor =
            5 / 60 / 1000

        add pt =
            Dict.update (dateKey zone pt.timestamp)
                (\old ->
                    let
                        b =
                            Maybe.withDefault { pv = 0, feed = 0, gridIn = 0, home = 0 } old
                    in
                    Just
                        { pv = b.pv + pt.pvElectricity * factor
                        , feed = b.feed + pt.feedOutput * factor
                        , gridIn = b.gridIn + pt.gridInput * factor
                        , home = b.home + pt.backupLoad * factor
                        }
                )
    in
    List.foldl add Dict.empty timeline
        |> Dict.toList
        |> List.map
            (\( date, b ) ->
                { date = date
                , pvKwh = b.pv
                , selfConsumedKwh = max 0 (b.pv - b.feed)
                , gridInputKwh = b.gridIn
                , feedOutputKwh = b.feed
                , consumptionKwh = max 0 b.home
                }
            )


findPeakPv : List TimelinePoint -> PeakPv
findPeakPv timeline =
    List.foldl
        (\pt peak ->
            if pt.pvElectricity > peak.watts then
                { watts = pt.pvElectricity, timestamp = pt.timestamp }

            else
                peak
        )
        { watts = 0, timestamp = 0 }
        timeline


selfConsumptionPct : Float -> Float -> Int
selfConsumptionPct pvKwh feedOutputKwh =
    if pvKwh <= 0 then
        0

    else
        round ((pvKwh - feedOutputKwh) / pvKwh * 100)


{-| Left-Riemann integration of PV samples into per-day kWh; gaps longer than
10 minutes count as offline.
-}
computeDailyKwhFromReadings : Time.Zone -> List ( Int, Float ) -> List DailyEnergy
computeDailyKwhFromReadings zone readings =
    let
        maxGap =
            10 * 60000

        sorted =
            List.sortBy Tuple.first readings

        pairs =
            List.map2 Tuple.pair sorted (List.drop 1 sorted)

        step ( ( t1, w ), ( t2, _ ) ) acc =
            let
                dt =
                    t2 - t1
            in
            if dt <= 0 || dt > maxGap then
                acc

            else
                let
                    day =
                        dateKey zone t1

                    kwh =
                        w * toFloat dt / 3600000 / 1000
                in
                Dict.update day (\old -> Just (Maybe.withDefault 0 old + kwh)) acc
    in
    List.foldl step Dict.empty pairs
        |> Dict.toList
        |> List.map (\( date, pv ) -> { date = date, pvKwh = pv, selfConsumedKwh = 0, gridInputKwh = 0, feedOutputKwh = 0, consumptionKwh = 0 })


type SocMarkKind
    = Full
    | Empty


type alias SocMark =
    { timestamp : Int, kind : SocMarkKind }


isFinite : Float -> Bool
isFinite x =
    not (isNaN x) && not (isInfinite x)


{-| One mark per transition into full (≥100) or empty (≤0); input in any order.
-}
detectSocMarks : List ( Int, Float ) -> List SocMark
detectSocMarks points =
    let
        sorted =
            points |> List.filter (\( _, x ) -> isFinite x) |> List.sortBy Tuple.first
    in
    List.map2
        (\( _, prev ) ( ts, cur ) ->
            if prev < 100 && cur >= 100 then
                Just { timestamp = ts, kind = Full }

            else if prev > 0 && cur <= 0 then
                Just { timestamp = ts, kind = Empty }

            else
                Nothing
        )
        sorted
        (List.drop 1 sorted)
        |> List.filterMap identity


{-| Linear interpolation through a voltage→SOC table, clamped at both ends.
-}
interpolateSoc : Float -> List ( Float, Float ) -> Float
interpolateSoc voltage table =
    let
        sorted =
            List.sortBy Tuple.first table

        go list =
            case list of
                ( v1, s1 ) :: (( v2, s2 ) as hi) :: rest ->
                    if voltage >= v1 && voltage <= v2 then
                        if v2 == v1 then
                            s1

                        else
                            s1 + (voltage - v1) / (v2 - v1) * (s2 - s1)

                    else
                        go (hi :: rest)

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



-- TODAY


type alias TodayEnergy =
    { pvKwh : Float
    , consumptionKwh : Float
    , gridImportKwh : Float
    , feedOutputKwh : Float
    , selfConsumptionPct : Int
    , peakPv : PeakPv
    , co2SavedKg : Float
    }


emptyToday : TodayEnergy
emptyToday =
    { pvKwh = 0, consumptionKwh = 0, gridImportKwh = 0, feedOutputKwh = 0, selfConsumptionPct = 0, peakPv = { watts = 0, timestamp = 0 }, co2SavedKg = 0 }


{-| Today's summary from a one-day chart-history timeline (last day of it).
-}
todayEnergy : Time.Zone -> Float -> List TimelinePoint -> Maybe TodayEnergy
todayEnergy zone co2Factor timeline =
    case List.reverse (computeDailyEnergy zone timeline) of
        today :: _ ->
            Just
                { pvKwh = today.pvKwh
                , consumptionKwh = max 0 (today.pvKwh - today.feedOutputKwh + today.gridInputKwh)
                , gridImportKwh = today.gridInputKwh
                , feedOutputKwh = today.feedOutputKwh
                , selfConsumptionPct = selfConsumptionPct today.pvKwh today.feedOutputKwh
                , peakPv = findPeakPv timeline
                , co2SavedKg = today.pvKwh * co2Factor
                }

        [] ->
            Nothing



-- FORMATTING


{-| JavaScript's `Number.prototype.toFixed`: rounds the exact binary value
(0.15 → "0.1", since 0.15 is stored as 0.1499…), half away from zero.
-}
toFixed : Int -> Float -> String
toFixed digits x =
    let
        factor =
            toFloat (10 ^ digits)

        ax =
            abs x

        -- exact ax * factor = p + err (Dekker's two-product)
        p =
            ax * factor

        split a =
            let
                c =
                    134217729 * a

                hi =
                    c - (c - a)
            in
            ( hi, a - hi )

        ( ah, al ) =
            split ax

        ( bh, bl ) =
            split factor

        err =
            ((ah * bh - p) + ah * bl + al * bh) + al * bl

        lo =
            toFloat (floor p)

        scaled =
            if p - lo > 0.5 then
                round lo + 1

            else if p - lo < 0.5 then
                round lo

            else if err < 0 then
                round lo

            else
                round lo + 1

        sign =
            if x < 0 && scaled /= 0 then
                "-"

            else
                ""

        whole =
            scaled // (10 ^ digits)

        frac =
            scaled - whole * (10 ^ digits)
    in
    if isNaN x then
        "NaN"

    else if digits == 0 then
        sign ++ String.fromInt whole

    else
        sign ++ String.fromInt whole ++ "." ++ String.padLeft digits '0' (String.fromInt frac)


{-| Energy-flow power: "0 W", "850 W", "1.5 kW" (absolute value).
-}
formatPower : Float -> String
formatPower watts =
    if watts == 0 then
        "0 W"

    else if abs watts >= 1000 then
        toFixed 1 (abs watts / 1000) ++ " kW"

    else
        String.fromInt (round (abs watts)) ++ " W"


{-| 1500 → "1.5k", 2000 → "2k"; small numbers unchanged (2 decimals at most).
-}
compactNumber : Float -> String
compactNumber x =
    if not (isFinite x) then
        ""

    else if abs x >= 1000 then
        let
            k =
                x / 1000
        in
        if k == toFloat (round k) then
            String.fromInt (round k) ++ "k"

        else
            toFixed 1 k ++ "k"

    else
        String.fromFloat (toFloat (round (x * 100)) / 100)
