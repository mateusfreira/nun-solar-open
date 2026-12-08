module Pages.EnergyFlow.LocalTime exposing
    ( clockStr
    , dateStr
    , endOfDay
    , hourOf
    , localToMillis
    , nextMidnight
    , parseAt
    , parseLocalDateTime
    , sameDay
    , shortDate
    , timeStr
    , weekdayLong
    , weekdayShort
    , ymd
    )

{-| Browser-local calendar maths for the Energy Flow page (the original uses
`Date` in the browser's timezone): hours of the day, midnights, weekday names,
and parsing `?at=` / forecast keys.
-}

import Time exposing (Month(..), Weekday(..))


monthNum : Month -> Int
monthNum m =
    case m of
        Jan ->
            1

        Feb ->
            2

        Mar ->
            3

        Apr ->
            4

        May ->
            5

        Jun ->
            6

        Jul ->
            7

        Aug ->
            8

        Sep ->
            9

        Oct ->
            10

        Nov ->
            11

        Dec ->
            12


{-| Days since 1970-01-01 of a civil date (proleptic Gregorian).
-}
daysFromCivil : Int -> Int -> Int -> Int
daysFromCivil y0 m d =
    let
        y =
            if m <= 2 then
                y0 - 1

            else
                y0

        era =
            (if y >= 0 then
                y

             else
                y - 399
            )
                // 400

        yoe =
            y - era * 400

        mp =
            modBy 12 (m + 9)

        doy =
            (153 * mp + 2) // 5 + d - 1

        doe =
            yoe * 365 + yoe // 4 - yoe // 100 + doy
    in
    era * 146097 + doe - 719468


naiveMillis : Int -> Int -> Int -> Int -> Int -> Int -> Int
naiveMillis y m d h mi s =
    daysFromCivil y m d * 86400000 + h * 3600000 + mi * 60000 + s * 1000


{-| The zone's offset (ms) at an instant.
-}
offsetAt : Time.Zone -> Int -> Int
offsetAt zone t =
    let
        p =
            Time.millisToPosix t

        local =
            naiveMillis (Time.toYear zone p) (monthNum (Time.toMonth zone p)) (Time.toDay zone p) (Time.toHour zone p) (Time.toMinute zone p) (Time.toSecond zone p)
                + Time.toMillis zone p
    in
    local - t


{-| A wall-clock time in the zone → epoch ms.
-}
localToMillis : Time.Zone -> Int -> Int -> Int -> Int -> Int -> Int -> Int
localToMillis zone y m d h mi s =
    let
        naive =
            naiveMillis y m d h mi s

        guess1 =
            naive - offsetAt zone naive
    in
    naive - offsetAt zone guess1


hourOf : Time.Zone -> Int -> Int
hourOf zone t =
    Time.toHour zone (Time.millisToPosix t)


ymd : Time.Zone -> Int -> ( Int, Int, Int )
ymd zone t =
    let
        p =
            Time.millisToPosix t
    in
    ( Time.toYear zone p, monthNum (Time.toMonth zone p), Time.toDay zone p )


sameDay : Time.Zone -> Int -> Int -> Bool
sameDay zone a b =
    ymd zone a == ymd zone b


{-| 23:59:59.999 of that day.
-}
endOfDay : Time.Zone -> Int -> Int
endOfDay zone t =
    let
        ( y, m, d ) =
            ymd zone t
    in
    localToMillis zone y m d 23 59 59 + 999


{-| The first local midnight after `t` (`setHours(24, 0, 0, 0)`).
-}
nextMidnight : Time.Zone -> Int -> Int
nextMidnight zone t =
    let
        ( y, m, d ) =
            ymd zone t
    in
    -- day + 1 may overflow the month: go through the day count
    let
        days =
            daysFromCivil y m d + 1

        naive =
            days * 86400000
    in
    naive - offsetAt zone (naive - offsetAt zone naive)


pad2 : Int -> String
pad2 n =
    String.padLeft 2 '0' (String.fromInt n)


{-| YYYY-MM-DD
-}
dateStr : Time.Zone -> Int -> String
dateStr zone t =
    let
        ( y, m, d ) =
            ymd zone t
    in
    String.fromInt y ++ "-" ++ pad2 m ++ "-" ++ pad2 d


{-| HH:MM (24 h)
-}
clockStr : Time.Zone -> Int -> String
clockStr zone t =
    let
        p =
            Time.millisToPosix t
    in
    pad2 (Time.toHour zone p) ++ ":" ++ pad2 (Time.toMinute zone p)


isPt : String -> Bool
isPt locale =
    String.startsWith "pt" locale


{-| `toLocaleTimeString(locale, { hour: '2-digit', minute: '2-digit' })`
-}
timeStr : String -> Time.Zone -> Int -> String
timeStr locale zone t =
    if isPt locale then
        clockStr zone t

    else
        let
            p =
                Time.millisToPosix t

            h =
                Time.toHour zone p

            h12 =
                if modBy 12 h == 0 then
                    12

                else
                    modBy 12 h
        in
        pad2 h12
            ++ ":"
            ++ pad2 (Time.toMinute zone p)
            ++ (if h < 12 then
                    " AM"

                else
                    " PM"
               )


weekdayIndex : Weekday -> Int
weekdayIndex w =
    case w of
        Mon ->
            0

        Tue ->
            1

        Wed ->
            2

        Thu ->
            3

        Fri ->
            4

        Sat ->
            5

        Sun ->
            6


pick : Int -> List String -> String
pick i xs =
    List.drop i xs |> List.head |> Maybe.withDefault ""


weekdayLong : String -> Time.Zone -> Int -> String
weekdayLong locale zone t =
    let
        i =
            weekdayIndex (Time.toWeekday zone (Time.millisToPosix t))
    in
    if isPt locale then
        pick i [ "segunda-feira", "terça-feira", "quarta-feira", "quinta-feira", "sexta-feira", "sábado", "domingo" ]

    else
        pick i [ "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday" ]


weekdayShort : String -> Time.Zone -> Int -> String
weekdayShort locale zone t =
    let
        i =
            weekdayIndex (Time.toWeekday zone (Time.millisToPosix t))
    in
    if isPt locale then
        pick i [ "seg.", "ter.", "qua.", "qui.", "sex.", "sáb.", "dom." ]

    else
        pick i [ "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun" ]


{-| `toLocaleDateString(locale, { day: 'numeric', month: 'short' })`
-}
shortDate : String -> Time.Zone -> Int -> String
shortDate locale zone t =
    let
        ( _, m, d ) =
            ymd zone t
    in
    if isPt locale then
        String.fromInt d ++ " de " ++ pick (m - 1) [ "jan.", "fev.", "mar.", "abr.", "mai.", "jun.", "jul.", "ago.", "set.", "out.", "nov.", "dez." ]

    else
        pick (m - 1) [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ] ++ " " ++ String.fromInt d



-- Parsing


digits : String -> Maybe Int
digits s =
    if s /= "" && String.all Char.isDigit s then
        String.toInt s

    else
        Nothing


{-| "YYYY-MM-DD HH:mm:ss" / "YYYY-MM-DDTHH:mm[:ss]" read as local time.
-}
parseLocalDateTime : Time.Zone -> String -> Maybe Int
parseLocalDateTime zone s =
    parseParts (String.replace " " "T" s)
        |> Maybe.map
            (\p ->
                case p.offsetMin of
                    Just off ->
                        naiveMillis p.y p.m p.d p.h p.mi p.s - off * 60000 + p.ms

                    Nothing ->
                        localToMillis zone p.y p.m p.d p.h p.mi p.s + p.ms
            )


type alias DT =
    { y : Int, m : Int, d : Int, h : Int, mi : Int, s : Int, ms : Int, offsetMin : Maybe Int }


parseParts : String -> Maybe DT
parseParts str =
    case String.split "T" str of
        [ date ] ->
            parseDate date |> Maybe.map (\( y, m, d ) -> { y = y, m = m, d = d, h = 0, mi = 0, s = 0, ms = 0, offsetMin = Just 0 })

        [ date, time ] ->
            Maybe.map2
                (\( y, m, d ) ( ( h, mi, s ), ms, off ) -> { y = y, m = m, d = d, h = h, mi = mi, s = s, ms = ms, offsetMin = off })
                (parseDate date)
                (parseTime time)

        _ ->
            Nothing


parseDate : String -> Maybe ( Int, Int, Int )
parseDate s =
    case String.split "-" s of
        [ y, m, d ] ->
            Maybe.map3 (\a b c -> ( a, b, c )) (digits y) (digits m) (digits d)

        _ ->
            Nothing


parseTime : String -> Maybe ( ( Int, Int, Int ), Int, Maybe Int )
parseTime raw =
    let
        ( clock, offset ) =
            if String.endsWith "Z" raw then
                ( String.dropRight 1 raw, Just (Just 0) )

            else
                case ( String.indexes "+" raw, String.indexes "-" raw ) of
                    ( [ i ], _ ) ->
                        ( String.left i raw, parseOffset 1 (String.dropLeft (i + 1) raw) |> Maybe.map Just )

                    ( _, [ i ] ) ->
                        ( String.left i raw, parseOffset -1 (String.dropLeft (i + 1) raw) |> Maybe.map Just )

                    _ ->
                        ( raw, Just Nothing )

        ( main, ms ) =
            case String.split "." clock of
                [ a, b ] ->
                    ( a, digits (String.left 3 (String.padRight 3 '0' b)) )

                _ ->
                    ( clock, Just 0 )

        hms =
            case String.split ":" main of
                [ h, m ] ->
                    Maybe.map2 (\a b -> ( a, b, 0 )) (digits h) (digits m)

                [ h, m, s ] ->
                    Maybe.map3 (\a b c -> ( a, b, c )) (digits h) (digits m) (digits s)

                _ ->
                    Nothing
    in
    Maybe.map3 (\a b c -> ( a, b, c )) hms ms offset


parseOffset : Int -> String -> Maybe Int
parseOffset sign s =
    case String.split ":" s of
        [ h, m ] ->
            Maybe.map2 (\a b -> sign * (a * 60 + b)) (digits h) (digits m)

        [ hm ] ->
            if String.length hm == 4 then
                Maybe.map2 (\a b -> sign * (a * 60 + b)) (digits (String.left 2 hm)) (digits (String.right 2 hm))

            else
                digits hm |> Maybe.map (\a -> sign * a * 60)

        _ ->
            Nothing


{-| `?at=` value: epoch ms digits or an ISO date-time (no offset = local).
-}
parseAt : Time.Zone -> String -> Maybe Int
parseAt zone q =
    if q /= "" && String.all Char.isDigit q then
        String.toInt q

    else
        parseLocalDateTime zone q
