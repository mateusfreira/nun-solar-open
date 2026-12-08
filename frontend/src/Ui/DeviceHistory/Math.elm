module Ui.DeviceHistory.Math exposing
    ( Point
    , Range(..)
    , Totals
    , energyTotals
    , gapMs
    , isSigned
    , pickDefaultMetric
    , rangeKey
    , ranges
    , rangeWindow
    )

{-| Pure helpers for the per-device History chart (same rules as the closed
build's history-math.ts): time windows, the default metric, and energy in/out
from the stored readings.
-}

import Pages.EnergyFlow.LocalTime as LocalTime
import Time


type Range
    = Today
    | Day
    | ThreeDays
    | Week


ranges : List Range
ranges =
    [ Today, Day, ThreeDays, Week ]


rangeKey : Range -> String
rangeKey r =
    case r of
        Today ->
            "today"

        Day ->
            "24h"

        ThreeDays ->
            "3d"

        Week ->
            "7d"


type alias Point =
    { timestamp : Int, value : Float }


{-| Readings further apart than this are a gap: no energy is counted across it.
-}
gapMs : Int
gapMs =
    10 * 60000


dayMs : Int
dayMs =
    86400000


{-| Short ranges: every stored reading (limit); long ones: evenly spaced samples (points).
-}
rangeWindow : Time.Zone -> Range -> Int -> { from : Int, to : Int, limit : Maybe Int, points : Maybe Int }
rangeWindow zone r now =
    case r of
        Today ->
            let
                ( y, m, d ) =
                    LocalTime.ymd zone now
            in
            { from = LocalTime.localToMillis zone y m d 0 0 0, to = now, limit = Just 2000, points = Nothing }

        Day ->
            { from = now - dayMs, to = now, limit = Just 2000, points = Nothing }

        ThreeDays ->
            { from = now - 3 * dayMs, to = now, limit = Nothing, points = Just 720 }

        Week ->
            { from = now - 7 * dayMs, to = now, limit = Nothing, points = Just 720 }


preferred : List String
preferred =
    [ "battery_power", "power_consumption", "pv_power", "ac_output_power", "load_power", "battery_current", "battery_charge_power", "battery_soc" ]


pickDefaultMetric : List String -> Maybe String
pickDefaultMetric keys =
    case List.filter (\k -> List.member k keys) preferred of
        k :: _ ->
            Just k

        [] ->
            List.head keys


isSigned : List Point -> Bool
isSigned =
    List.any (\p -> p.value < 0)


type alias Totals =
    { inside : Float, out : Float, unit : String }


{-| Energy charged (+) and discharged (−), oldest first: trapezoids, split at
zero, never across a gap. W → kWh, A → Ah; other units: Nothing.
-}
energyTotals : List Point -> Maybe String -> Maybe Totals
energyTotals pts unit =
    let
        perMs u =
            if u == "kWh" then
                3600000000

            else
                3600000

        target =
            case unit of
                Just "W" ->
                    Just "kWh"

                Just "A" ->
                    Just "Ah"

                _ ->
                    Nothing

        add area ( pos, neg ) =
            if area >= 0 then
                ( pos + area, neg )

            else
                ( pos, neg - area )

        step ( a, b ) acc =
            let
                dt =
                    toFloat (b.timestamp - a.timestamp)
            in
            if dt <= 0 || dt > toFloat gapMs then
                acc

            else if (a.value >= 0 && b.value >= 0) || (a.value <= 0 && b.value <= 0) then
                add (((a.value + b.value) / 2) * dt) acc

            else
                let
                    f =
                        a.value / (a.value - b.value)
                in
                acc |> add ((a.value / 2) * f * dt) |> add ((b.value / 2) * (1 - f) * dt)
    in
    target
        |> Maybe.map
            (\u ->
                let
                    ( pos, neg ) =
                        List.foldl step ( 0, 0 ) (List.map2 Tuple.pair pts (List.drop 1 pts))
                in
                { inside = pos / perMs u, out = neg / perMs u, unit = u }
            )
