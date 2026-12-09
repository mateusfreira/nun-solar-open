module Pages.Payback.Fmt exposing
    ( Bar
    , Day
    , Group(..)
    , RangeKey(..)
    , Unit(..)
    , Window
    , barLabel
    , barShort
    , bars
    , daysBefore
    , fmtDate
    , groupId
    , kwhText
    , labelsFit
    , localDate
    , money
    , moneyShort
    , pct
    , query
    , rangeId
    , rangeKeys
    , rangeWindow
    , unitId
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


{-| "R$ 480": whole money, for the small labels above the chart's bars.
-}
moneyShort : String -> Float -> String
moneyShort currency v =
    let
        whole =
            round (abs v)

        sign =
            if v < 0 && whole > 0 then
                "-"

            else
                ""
    in
    currency ++ " " ++ sign ++ grouped whole


{-| "1,41%": the decimal comma of the money. Small rates keep more decimals
("0,047%" a day), big ones fewer ("17,1%" a year).
-}
pct : Float -> String
pct v =
    let
        decimals =
            if abs v >= 10 then
                1

            else if abs v >= 1 then
                2

            else
                3

        scale =
            10 ^ decimals

        scaled =
            round (abs v * toFloat scale)

        sign =
            if v < 0 then
                "-"

            else
                ""
    in
    if scaled == 0 then
        "0%"

    else
        sign ++ grouped (scaled // scale) ++ "," ++ String.padLeft decimals '0' (String.fromInt (modBy scale scaled)) ++ "%"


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



-- THE CHART'S BARS


{-| One day of the period: the house consumption, the money it saved, and that
saving as a % of what was invested by then.
-}
type alias Day =
    { date : String, kwh : Float, value : Float, pct : Float }


{-| A bar of the chart: one day ("2026-03-14") or one month ("2026-03") of days added up.
-}
type alias Bar =
    { key : String, days : Int, kwh : Float, value : Float, pct : Float }


type Group
    = ByDay
    | ByMonth


groupId : Group -> String
groupId g =
    case g of
        ByDay ->
            "day"

        ByMonth ->
            "month"


{-| What the bars measure: the money saved or the yield (% of the investment).
-}
type Unit
    = Money
    | Percent


unitId : Unit -> String
unitId u =
    case u of
        Money ->
            "money"

        Percent ->
            "pct"


{-| The days as bars, in the same order. A month adds up its days: the yields too,
since each day's % is already over what was invested that day.
-}
bars : Group -> List Day -> List Bar
bars group days =
    let
        one d =
            { key = d.date, days = 1, kwh = d.kwh, value = d.value, pct = d.pct }

        join d acc =
            case acc of
                next :: rest ->
                    if next.key == String.left 7 d.date then
                        { next | days = next.days + 1, kwh = next.kwh + d.kwh, value = next.value + d.value, pct = next.pct + d.pct } :: rest

                    else
                        month d :: acc

                [] ->
                    [ month d ]

        month d =
            let
                bar =
                    one d
            in
            { bar | key = String.left 7 d.date }
    in
    case group of
        ByDay ->
            List.map one days

        ByMonth ->
            List.foldr join [] days


{-| Whether each bar can carry its value above it: a few bars, each wide enough
for a text like "0,394%". The chart's width is told from the window's (the page
is at most 1100 px wide, beside a 220 px sidebar that is a narrow rail on phones).
-}
labelsFit : Int -> Int -> Bool
labelsFit windowWidth n =
    let
        chartWidth =
            if windowWidth <= 768 then
                windowWidth - 92

            else
                min 1070 (windowWidth - 298)
    in
    n > 0 && n <= 13 && chartWidth // n >= 38


{-| A bar's name: its day, or its month as 3/2026 (en) and 03/2026 (pt).
-}
barLabel : Locale -> String -> String
barLabel locale key =
    if String.length key /= 7 then
        fmtDate locale (Just key)

    else
        case ( String.toInt (String.left 4 key), String.toInt (String.slice 5 7 key) ) of
            ( Just y, Just m ) ->
                case locale of
                    PtBR ->
                        pad m ++ "/" ++ String.fromInt y

                    En ->
                        String.fromInt m ++ "/" ++ String.fromInt y

            _ ->
                key


{-| A bar's name under it, short: the day without its year (3/14, 14/03) or the
month with a two-digit year (3/26, 03/26).
-}
barShort : Locale -> String -> String
barShort locale key =
    let
        part from to =
            String.toInt (String.slice from to key)
    in
    case ( String.length key, part 5 7, part 8 10 ) of
        ( 10, Just m, Just d ) ->
            case locale of
                PtBR ->
                    pad d ++ "/" ++ pad m

                En ->
                    String.fromInt m ++ "/" ++ String.fromInt d

        ( 7, Just m, _ ) ->
            case locale of
                PtBR ->
                    pad m ++ "/" ++ String.slice 2 4 key

                En ->
                    String.fromInt m ++ "/" ++ String.slice 2 4 key

        _ ->
            key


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
