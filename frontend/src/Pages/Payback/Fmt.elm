module Pages.Payback.Fmt exposing
    ( RangeKey(..)
    , Window
    , daysBefore
    , fmtDate
    , kwhText
    , localDate
    , money
    , query
    , rangeId
    , rangeKeys
    , rangeWindow
    )

{-| Texts and dates of the Payback page (React PaybackPage + utils/format-money).
Pure, so it is unit tested.
-}

import I18n exposing (Locale(..))
import Pages.Dashboard.Dates as Dates
import Time


{-| "14000" → "14.000" (Brazilian thousands, as `Intl.NumberFormat('pt-BR')`).
-}
grouped : Int -> String
grouped n =
    let
        go s =
            if String.length s <= 3 then
                s

            else
                go (String.dropRight 3 s) ++ "." ++ String.right 3 s
    in
    go (String.fromInt n)


{-| "R$ 2.500,00": the currency symbol of the settings, always two decimals.
-}
money : String -> Float -> String
money currency v =
    let
        cents =
            round (abs v * 100)

        sign =
            if v < 0 && cents > 0 then
                "-"

            else
                ""
    in
    currency ++ " " ++ sign ++ grouped (cents // 100) ++ "," ++ String.padLeft 2 '0' (String.fromInt (modBy 100 cents))


{-| Whole kWh from 100 on ("11.176 kWh"), one decimal below ("20.0 kWh").
-}
kwhText : Float -> String
kwhText v =
    if v >= 100 then
        grouped (round v) ++ " kWh"

    else
        let
            tenths =
                round (abs v * 10)

            sign =
                if v < 0 && tenths > 0 then
                    "-"

                else
                    ""
        in
        sign ++ String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths) ++ " kWh"


{-| "2026-03-14" → 14/03/2026 (pt) or 3/14/2026 (en), without timezone shifts.
-}
fmtDate : Locale -> Maybe String -> String
fmtDate locale date =
    case date of
        Nothing ->
            "—"

        Just s ->
            case ( String.toInt (String.left 4 s), String.toInt (String.slice 5 7 s), String.toInt (String.slice 8 10 s) ) of
                ( Just y, Just m, Just d ) ->
                    if not (Dates.isIsoDate s) then
                        s

                    else
                        case locale of
                            PtBR ->
                                pad d ++ "/" ++ pad m ++ "/" ++ String.fromInt y

                            En ->
                                String.fromInt m ++ "/" ++ String.fromInt d ++ "/" ++ String.fromInt y

                _ ->
                    s


pad : Int -> String
pad n =
    String.padLeft 2 '0' (String.fromInt n)


{-| The calendar date of an instant where the browser is (YYYY-MM-DD).
-}
localDate : Time.Zone -> Time.Posix -> String
localDate zone now =
    let
        month =
            case Time.toMonth zone now of
                Time.Jan ->
                    1

                Time.Feb ->
                    2

                Time.Mar ->
                    3

                Time.Apr ->
                    4

                Time.May ->
                    5

                Time.Jun ->
                    6

                Time.Jul ->
                    7

                Time.Aug ->
                    8

                Time.Sep ->
                    9

                Time.Oct ->
                    10

                Time.Nov ->
                    11

                Time.Dec ->
                    12
    in
    String.fromInt (Time.toYear zone now) ++ "-" ++ pad month ++ "-" ++ pad (Time.toDay zone now)


{-| The date `n` days before a date (unchanged when it is not a date).
-}
daysBefore : Int -> String -> String
daysBefore n date =
    case Dates.dateToUtcMs date of
        Just ms ->
            Dates.utcDate (ms - n * 86400000)

        Nothing ->
            date


type RangeKey
    = D7
    | D30
    | D90
    | M12
    | All
    | Custom


rangeKeys : List RangeKey
rangeKeys =
    [ D7, D30, D90, M12, All, Custom ]


{-| The key in test ids and translations ("payback.range.7d").
-}
rangeId : RangeKey -> String
rangeId r =
    case r of
        D7 ->
            "7d"

        D30 ->
            "30d"

        D90 ->
            "90d"

        M12 ->
            "12m"

        All ->
            "all"

        Custom ->
            "custom"


type alias Window =
    { from : Maybe String, to : Maybe String }


{-| What the server is asked for: the fixed ranges end today (no `to`), "all"
starts in 2000, the custom one sends both dates.
-}
rangeWindow : RangeKey -> String -> ( String, String ) -> Window
rangeWindow range today ( customFrom, customTo ) =
    case range of
        D7 ->
            { from = Just (daysBefore 6 today), to = Nothing }

        D30 ->
            { from = Just (daysBefore 29 today), to = Nothing }

        D90 ->
            { from = Just (daysBefore 89 today), to = Nothing }

        M12 ->
            { from = Just (daysBefore 364 today), to = Nothing }

        All ->
            { from = Just "2000-01-01", to = Nothing }

        Custom ->
            { from = nonEmpty customFrom, to = nonEmpty customTo }


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s


query : Window -> String
query w =
    let
        params =
            List.filterMap identity
                [ Maybe.map (\v -> "from=" ++ v) w.from
                , Maybe.map (\v -> "to=" ++ v) w.to
                ]
    in
    if List.isEmpty params then
        "/api/payback"

    else
        "/api/payback?" ++ String.join "&" params
