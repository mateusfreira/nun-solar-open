module Pages.Tv.Icons exposing (icon, weatherIcon, weatherKind)

{-| Line icons drawn as inline SVG: a TV stick's fonts cannot be trusted to have emoji or symbol glyphs.
-}

import Html exposing (Html)
import Html.Attributes exposing (attribute)
import Svg
import Svg.Attributes as SA


path : String -> String
path name =
    case name of
        "sun" ->
            "M12 7.5a4.5 4.5 0 1 0 0 9a4.5 4.5 0 0 0 0-9z M12 2v2.5 M12 19.5V22 M2 12h2.5 M19.5 12H22 M4.9 4.9l1.8 1.8 M17.3 17.3l1.8 1.8 M19.1 4.9l-1.8 1.8 M6.7 17.3l-1.8 1.8"

        "house" ->
            "M3 11.5L12 4l9 7.5 M5.5 10v10h13V10 M10 20v-6h4v6"

        "battery" ->
            "M3 8h15a1 1 0 0 1 1 1v6a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1V9a1 1 0 0 1 1-1z M22 10.5v3 M6 11v2 M9.5 11v2 M13 11v2"

        "network" ->
            "M12 19.5h.01 M8.5 16a5 5 0 0 1 7 0 M5.2 12.6a9.6 9.6 0 0 1 13.6 0 M2 9.2a14.2 14.2 0 0 1 20 0"

        "bolt" ->
            "M13 2L4.5 13.5H11L10 22l8.5-11.5H12L13 2z"

        "plug" ->
            "M9 2.5v5 M15 2.5v5 M6.5 7.5h11v3.5a5.5 5.5 0 0 1-11 0V7.5z M12 16.5V22"

        "alert" ->
            "M12 3.5L2 20.5h20L12 3.5z M12 10v5 M12 17.6v.2"

        "check" ->
            "M4.5 12.5l5 5L19.5 7"

        _ ->
            ""


icon : String -> String -> Html msg
icon name cls =
    Svg.svg
        [ SA.class ("tv-icon " ++ cls)
        , SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "2"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "aria-hidden" "true"
        ]
        [ Svg.path [ SA.d (path name) ] [] ]


{-| WMO weather code (Open-Meteo) → the picture to show.
-}
weatherKind : Maybe Float -> Bool -> String
weatherKind code night =
    case code |> Maybe.map round of
        Nothing ->
            if night then
                "night"

            else
                "clear"

        Just c ->
            if c >= 95 then
                "storm"

            else if (c >= 71 && c <= 77) || c == 85 || c == 86 then
                "snow"

            else if (c >= 51 && c <= 67) || (c >= 80 && c <= 82) then
                "rain"

            else if c == 45 || c == 48 then
                "fog"

            else if c == 3 then
                "cloudy"

            else if c == 1 || c == 2 then
                if night then
                    "cloudy"

                else
                    "partly"

            else if night then
                "night"

            else
                "clear"


{-| A cloud whose flat bottom starts at (x, y).
-}
cloud : String -> String -> String
cloud x y =
    "M" ++ x ++ " " ++ y ++ "h10.5a4 4 0 0 0 .6-7.96a6 6 0 0 0-11.8 1.06a3.5 3.5 0 0 0 .7 6.9z"


weatherPath : String -> String
weatherPath kind =
    case kind of
        "night" ->
            "M20 14.5A8 8 0 0 1 9.5 4a8 8 0 1 0 10.5 10.5z"

        "partly" ->
            "M8 2.5V4 M2.5 8H4 M4.1 4.1l1.1 1.1 M11.9 4.1l-1.1 1.1 M5.4 9.6a3.2 3.2 0 0 1 5.4-3 " ++ cloud "7.5" "19.5"

        "cloudy" ->
            cloud "7" "18.5"

        "fog" ->
            "M5 9h14 M3 13h18 M6 17h12"

        "rain" ->
            cloud "7" "15.5" ++ " M8.5 18.5l-1 3 M12.5 18.5l-1 3 M16.5 18.5l-1 3"

        "snow" ->
            cloud "7" "15.5" ++ " M8 19v.2 M12 19v.2 M16 19v.2 M10 21.8v.2 M14 21.8v.2"

        "storm" ->
            cloud "7" "15.5" ++ " M12.5 15.5l-2.5 3.5h3.5L11 22.5"

        _ ->
            path "sun"


weatherIcon : String -> String -> Html msg
weatherIcon kind cls =
    Svg.svg
        [ SA.class ("tv-icon " ++ cls)
        , SA.viewBox "0 0 24 24"
        , SA.fill "none"
        , SA.stroke "currentColor"
        , SA.strokeWidth "1.8"
        , SA.strokeLinecap "round"
        , SA.strokeLinejoin "round"
        , attribute "data-kind" kind
        , attribute "aria-hidden" "true"
        ]
        [ Svg.path [ SA.d (weatherPath kind) ] [] ]
