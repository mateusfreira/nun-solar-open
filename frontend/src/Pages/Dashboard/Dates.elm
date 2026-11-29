module Pages.Dashboard.Dates exposing
    ( civilToPosix
    , dateToUtcMs
    , daysFromCivil
    , isIsoDate
    , monthShort
    , parseDateTime
    , timeTicks
    , utcDate
    , weekday
    )

{-| Calendar arithmetic without a date library: civil dates ↔ epoch ms,
"YYYY-MM-DD[ T]HH:MM[:SS][Z]" parsing and nicely aligned time-axis ticks.
-}

import Time


{-| Days since 1970-01-01 of a proleptic Gregorian date (Howard Hinnant's algorithm).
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
            if m > 2 then
                m - 3

            else
                m + 9

        doy =
            (153 * mp + 2) // 5 + d - 1

        doe =
            yoe * 365 + yoe // 4 - yoe // 100 + doy
    in
    era * 146097 + doe - 719468


isIsoDate : String -> Bool
isIsoDate s =
    String.length s
        == 10
        && String.slice 4 5 s
        == "-"
        && String.slice 7 8 s
        == "-"
        && String.all Char.isDigit (String.left 4 s ++ String.slice 5 7 s ++ String.slice 8 10 s)


ymd : String -> Maybe ( Int, Int, Int )
ymd s =
    if isIsoDate (String.left 10 s) then
        Maybe.map3 (\y m d -> ( y, m, d ))
            (String.toInt (String.left 4 s))
            (String.toInt (String.slice 5 7 s))
            (String.toInt (String.slice 8 10 s))

    else
        Nothing


{-| `new Date("YYYY-MM-DD").getTime()` (UTC midnight).
-}
dateToUtcMs : String -> Maybe Int
dateToUtcMs s =
    ymd s |> Maybe.map (\( y, m, d ) -> daysFromCivil y m d * 86400000)


{-| UTC calendar date of an instant (`toISOString().slice(0, 10)`).
-}
utcDate : Int -> String
utcDate ms =
    let
        p =
            Time.millisToPosix ms

        pad n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    String.fromInt (Time.toYear Time.utc p) ++ "-" ++ pad (monthNum (Time.toMonth Time.utc p)) ++ "-" ++ pad (Time.toDay Time.utc p)


monthNum : Time.Month -> Int
monthNum m =
    case m of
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


{-| 0 = Sunday … 6 = Saturday, for a "YYYY-MM-DD" date.
-}
weekday : String -> Int
weekday s =
    case ymd s of
        Just ( y, m, d ) ->
            modBy 7 (daysFromCivil y m d + 4)

        Nothing ->
            0


monthShort : String -> String
monthShort s =
    case ymd s of
        Just ( _, m, _ ) ->
            List.drop (m - 1) [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ] |> List.head |> Maybe.withDefault ""

        Nothing ->
            ""


{-| Wall-clock time in a zone → epoch ms.
-}
civilToPosix : Time.Zone -> Int -> Int -> Int -> Int -> Int -> Int -> Int
civilToPosix zone y m d h mi sec =
    let
        asUtc =
            daysFromCivil y m d * 86400000 + ((h * 60 + mi) * 60 + sec) * 1000

        offsetAt t =
            let
                p =
                    Time.millisToPosix t

                local =
                    daysFromCivil (Time.toYear zone p) (monthNum (Time.toMonth zone p)) (Time.toDay zone p) * 86400000 + ((Time.toHour zone p * 60 + Time.toMinute zone p) * 60 + Time.toSecond zone p) * 1000 + Time.toMillis zone p
            in
            local - t

        guess =
            asUtc - offsetAt asUtc
    in
    asUtc - offsetAt guess


{-| "2026-04-06 06:00:00", "2026-04-06T06:00" (local, in `zone`) or an ISO
instant with "Z" / "±HH:MM".
-}
parseDateTime : Time.Zone -> String -> Maybe Int
parseDateTime zone s =
    case ymd s of
        Nothing ->
            Nothing

        Just ( y, m, d ) ->
            let
                rest =
                    String.dropLeft 11 s

                num a b =
                    String.slice a b rest |> String.toInt

                h =
                    num 0 2 |> Maybe.withDefault 0

                mi =
                    num 3 5 |> Maybe.withDefault 0

                sec =
                    if String.slice 5 6 rest == ":" then
                        num 6 8 |> Maybe.withDefault 0

                    else
                        0

                ms =
                    if String.slice 8 9 rest == "." then
                        String.dropLeft 9 rest |> String.filter Char.isDigit |> String.left 3 |> String.padRight 3 '0' |> String.toInt |> Maybe.withDefault 0

                    else
                        0

                tail =
                    String.right 6 rest

                utcMs =
                    daysFromCivil y m d * 86400000 + ((h * 60 + mi) * 60 + sec) * 1000 + ms
            in
            if String.length s <= 10 then
                Just (civilToPosix zone y m d 0 0 0)

            else if String.endsWith "Z" rest then
                Just utcMs

            else if (String.startsWith "+" tail || String.startsWith "-" tail) && String.slice 3 4 tail == ":" then
                let
                    sign =
                        if String.startsWith "-" tail then
                            -1

                        else
                            1

                    oh =
                        String.slice 1 3 tail |> String.toInt |> Maybe.withDefault 0

                    om =
                        String.slice 4 6 tail |> String.toInt |> Maybe.withDefault 0
                in
                Just (utcMs - sign * (oh * 60 + om) * 60000)

            else
                Just (civilToPosix zone y m d h mi sec + ms)


{-| Round local times between two instants (about `maxCount` of them).
-}
timeTicks : Time.Zone -> Int -> Float -> Float -> List Float
timeTicks zone maxCount lo hi =
    let
        span =
            hi - lo

        steps =
            [ 5, 15, 30, 60, 180, 360, 720, 1440, 2880, 10080, 20160 ]

        stepMin =
            steps |> List.filter (\s -> span / (toFloat s * 60000) <= toFloat maxCount) |> List.head |> Maybe.withDefault 43200

        stepMs =
            toFloat stepMin * 60000

        p =
            Time.millisToPosix (round lo)

        localMin =
            Time.toHour zone p * 60 + Time.toMinute zone p

        intoStep =
            if stepMin >= 1440 then
                localMin

            else
                modBy stepMin localMin

        first =
            lo - toFloat (intoStep * 60000 + Time.toSecond zone p * 1000 + Time.toMillis zone p)

        start =
            if first < lo then
                first + stepMs

            else
                first

        go t acc =
            if t > hi || List.length acc > 200 then
                List.reverse acc

            else
                go (t + stepMs) (t :: acc)
    in
    if span <= 0 then
        [ lo ]

    else
        go start []
