module Pages.Tv.Clock exposing
    ( dateLong
    , dayKey
    , dayMonthShort
    , hm24
    , hour
    , localMillis
    , parseLocal
    , sameDay
    , timeShort
    , weekdayLong
    , weekdayShort
    )

{-| Dates and times in the house's timezone, worded like the browser's
`toLocale*String` does for `en` and `pt-BR` (the TV page's two languages).
-}

import Time exposing (Month(..), Weekday(..), Zone)


hour : Zone -> Int -> Int
hour zone ms =
    Time.toHour zone (Time.millisToPosix ms)


pad : Int -> String
pad n =
    String.padLeft 2 '0' (String.fromInt n)


{-| "10:30" (24 h, what the TV clock shows).
-}
hm24 : Zone -> Int -> String
hm24 zone ms =
    let
        p =
            Time.millisToPosix ms
    in
    pad (Time.toHour zone p) ++ ":" ++ pad (Time.toMinute zone p)


{-| `toLocaleTimeString(locale, {hour: '2-digit', minute: '2-digit'})`: "02:12 PM" in English, "14:12" in Portuguese.
-}
timeShort : Bool -> Zone -> Int -> String
timeShort pt zone ms =
    if pt then
        hm24 zone ms

    else
        let
            p =
                Time.millisToPosix ms

            h =
                Time.toHour zone p

            h12 =
                if modBy 12 h == 0 then
                    12

                else
                    modBy 12 h
        in
        pad h12
            ++ ":"
            ++ pad (Time.toMinute zone p)
            ++ (if h < 12 then
                    " AM"

                else
                    " PM"
               )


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


monthName : Bool -> Month -> String
monthName pt m =
    let
        i =
            monthNum m - 1

        names =
            if pt then
                [ "janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho", "agosto", "setembro", "outubro", "novembro", "dezembro" ]

            else
                [ "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December" ]
    in
    names |> List.drop i |> List.head |> Maybe.withDefault ""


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


weekdayLong : Bool -> Zone -> Int -> String
weekdayLong pt zone ms =
    let
        names =
            if pt then
                [ "segunda-feira", "terça-feira", "quarta-feira", "quinta-feira", "sexta-feira", "sábado", "domingo" ]

            else
                [ "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday" ]
    in
    names |> List.drop (weekdayIndex (Time.toWeekday zone (Time.millisToPosix ms))) |> List.head |> Maybe.withDefault ""


weekdayShort : Bool -> Zone -> Int -> String
weekdayShort pt zone ms =
    let
        names =
            if pt then
                [ "seg.", "ter.", "qua.", "qui.", "sex.", "sáb.", "dom." ]

            else
                [ "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun" ]
    in
    names |> List.drop (weekdayIndex (Time.toWeekday zone (Time.millisToPosix ms))) |> List.head |> Maybe.withDefault ""


{-| `{weekday: 'long', day: 'numeric', month: 'long'}`: "Tuesday, November 24" / "terça-feira, 24 de novembro".
-}
dateLong : Bool -> Zone -> Int -> String
dateLong pt zone ms =
    let
        p =
            Time.millisToPosix ms

        day =
            String.fromInt (Time.toDay zone p)

        month =
            monthName pt (Time.toMonth zone p)
    in
    if pt then
        weekdayLong pt zone ms ++ ", " ++ day ++ " de " ++ month

    else
        weekdayLong pt zone ms ++ ", " ++ month ++ " " ++ day


{-| `{day: 'numeric', month: 'short'}`: "Nov 24" / "24 de nov.".
-}
dayMonthShort : Bool -> Zone -> Int -> String
dayMonthShort pt zone ms =
    let
        p =
            Time.millisToPosix ms

        day =
            String.fromInt (Time.toDay zone p)

        month =
            monthName pt (Time.toMonth zone p)
    in
    if pt then
        day ++ " de " ++ String.left 3 month ++ "."

    else
        String.left 3 month ++ " " ++ day


{-| "2026-11-24": the local calendar day.
-}
dayKey : Zone -> Int -> String
dayKey zone ms =
    let
        p =
            Time.millisToPosix ms
    in
    String.fromInt (Time.toYear zone p) ++ "-" ++ pad (monthNum (Time.toMonth zone p)) ++ "-" ++ pad (Time.toDay zone p)


sameDay : Zone -> Int -> Int -> Bool
sameDay zone a b =
    dayKey zone a == dayKey zone b


type alias Parts =
    { year : Int, month : Int, day : Int, hour : Int, minute : Int, second : Int }


{-| Days since 1970-01-01 of a calendar date (proleptic Gregorian).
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


partsAsUtc : Parts -> Int
partsAsUtc p =
    ((daysFromCivil p.year p.month p.day * 24 + p.hour) * 60 + p.minute) * 60000 + p.second * 1000


partsOf : Zone -> Int -> Parts
partsOf zone ms =
    let
        p =
            Time.millisToPosix ms
    in
    { year = Time.toYear zone p
    , month = monthNum (Time.toMonth zone p)
    , day = Time.toDay zone p
    , hour = Time.toHour zone p
    , minute = Time.toMinute zone p
    , second = Time.toSecond zone p
    }


{-| A wall-clock time in `zone` as epoch milliseconds (like `new Date("2026-11-24T05:06")` in that zone).
-}
localMillis : Zone -> Parts -> Int
localMillis zone p =
    let
        target =
            partsAsUtc p

        step guess =
            guess + (target - partsAsUtc (partsOf zone guess))

        first =
            step target
    in
    step first


{-| "2026-11-24T05:06", "2026-11-24 05:06:00" or "2026-11-24" (local time) → epoch ms.
-}
parseLocal : Zone -> String -> Maybe Int
parseLocal zone raw =
    let
        s =
            String.replace " " "T" (String.trim raw)

        ( datePart, timePart ) =
            case String.split "T" s of
                [ d ] ->
                    ( d, "00:00" )

                d :: t :: _ ->
                    ( d, t )

                [] ->
                    ( "", "" )

        nums str sep =
            String.split sep str |> List.map (String.left 2 >> String.toInt)

        dateNums =
            String.split "-" datePart |> List.map String.toInt

        timeNums =
            nums (String.left 8 timePart) ":"
    in
    case ( dateNums, timeNums ) of
        ( [ Just y, Just mo, Just d ], (Just h) :: (Just mi) :: rest ) ->
            Just
                (localMillis zone
                    { year = y
                    , month = mo
                    , day = d
                    , hour = h
                    , minute = mi
                    , second =
                        case rest of
                            (Just sec) :: _ ->
                                sec

                            _ ->
                                0
                    }
                )

        _ ->
            Nothing
