module TimeFmt exposing (Parts, dateTime, hhmm, hhmmss, parts, timeAgo, zoneFor)

{-| 24-hour time formatting in the server's timezone (IANA name), like the
original dashboard. Without a timezone the browser's own zone is used.
-}

import Dict
import Time exposing (Month(..))
import TimeZone


zoneFor : Maybe String -> Time.Zone -> Time.Zone
zoneFor name local =
    case name |> Maybe.andThen (\n -> Dict.get n TimeZone.zones) of
        Just z ->
            z ()

        Nothing ->
            local


type alias Parts =
    { year : String, month : String, day : String, hour : String, minute : String, second : String }


pad : Int -> String
pad n =
    String.padLeft 2 '0' (String.fromInt n)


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


parts : Time.Zone -> Int -> Parts
parts zone ms =
    let
        p =
            Time.millisToPosix ms
    in
    { year = String.fromInt (Time.toYear zone p)
    , month = pad (monthNum (Time.toMonth zone p))
    , day = pad (Time.toDay zone p)
    , hour = pad (Time.toHour zone p)
    , minute = pad (Time.toMinute zone p)
    , second = pad (Time.toSecond zone p)
    }


hhmm : Time.Zone -> Int -> String
hhmm zone ms =
    let
        p =
            parts zone ms
    in
    p.hour ++ ":" ++ p.minute


hhmmss : Time.Zone -> Int -> String
hhmmss zone ms =
    let
        p =
            parts zone ms
    in
    p.hour ++ ":" ++ p.minute ++ ":" ++ p.second


dateTime : Time.Zone -> Int -> String
dateTime zone ms =
    let
        p =
            parts zone ms
    in
    p.year ++ "-" ++ p.month ++ "-" ++ p.day ++ " " ++ p.hour ++ ":" ++ p.minute


timeAgo : Time.Zone -> Int -> Maybe Int -> String
timeAgo zone now ts =
    case ts of
        Nothing ->
            "Never"

        Just t ->
            let
                diff =
                    now - t
            in
            if diff < 60000 then
                "Just now"

            else if diff < 3600000 then
                String.fromInt (diff // 60000) ++ "m ago"

            else if diff < 86400000 then
                String.fromInt (diff // 3600000) ++ "h ago"

            else
                dateTime zone t
