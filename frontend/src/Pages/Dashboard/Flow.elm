module Pages.Dashboard.Flow exposing (Inputs, consumerPositions, consumersOf, flowPath, sceneConsumers, view)

{-| The "Energy Flow" card of the dashboard: the house scene with animated
wires, the Live/Today summary bar (the original's EnergyFlowHome).
-}

import Api exposing (Device, Readings)
import Dict
import Html exposing (Html, button, div, span, text)
import Html.Attributes as HA exposing (class, style)
import Html.Events exposing (onClick)
import Pages.Dashboard.Devices as Dev
import Pages.Dashboard.Energy exposing (TodayEnergy, formatPower, toFixed)
import Pages.Dashboard.Types exposing (Msg(..), SummaryMode(..), ThemeMode(..))
import Shared exposing (testid)
import Svg exposing (Svg)
import Svg.Attributes as SA
import TimeFmt
import Time


type alias Inputs =
    { devices : List Device
    , readings : Readings
    , batterySoc : Maybe Float
    , now : Int
    , zone : Time.Zone
    , isNight : Bool
    , themeMode : ThemeMode
    , summaryMode : SummaryMode
    , today : TodayEnergy
    }


c =
    { solar = "#f59e0b", battery = "#22c55e", grid = "#3b82f6", hub = "#06b6d4", load = "#ef4444", idle = "#475569" }


type alias Point =
    { x : Float, y : Float }


f : Float -> String
f x =
    String.fromFloat (toFloat (round (x * 1000)) / 1000)


consumerPositions : Int -> List Point
consumerPositions count =
    let
        maxPerRow =
            7
    in
    List.range 0 (count - 1)
        |> List.map
            (\i ->
                let
                    row =
                        i // maxPerRow

                    colCount =
                        min (count - row * maxPerRow) maxPerRow

                    col =
                        modBy maxPerRow i

                    spacing =
                        (800 - 200) / toFloat (colCount + 1)
                in
                { x = 200 + spacing * toFloat (col + 1), y = 450 + toFloat row * 70 }
            )


flowPath : Point -> Point -> String
flowPath from to =
    let
        mx =
            (from.x + to.x) / 2

        my =
            (from.y + to.y) / 2

        dx =
            to.x - from.x

        dy =
            to.y - from.y

        len =
            sqrt (dx * dx + dy * dy)
    in
    if len < 1 then
        "M " ++ f from.x ++ "," ++ f from.y ++ " L " ++ f to.x ++ "," ++ f to.y

    else
        "M " ++ f from.x ++ "," ++ f from.y ++ " Q " ++ f (mx + (-dy / len) * 30) ++ "," ++ f (my + (dx / len) * 30) ++ " " ++ f to.x ++ "," ++ f to.y


pos =
    { solar = Point 500 55, hub = Point 500 310, grid = Point 70 310, battery = Point 930 310 }


val : String -> Maybe Device -> Readings -> Maybe Float
val m hub readings =
    let
        fromHub =
            hub |> Maybe.andThen (\h -> Api.metric h.id m readings) |> Maybe.map .value

        fromAll =
            -- like Object.assign over every device: the last device that has it wins
            Dict.values readings |> List.filterMap (Dict.get m) |> List.reverse |> List.head |> Maybe.map .value
    in
    case fromHub of
        Just x ->
            Just x

        Nothing ->
            fromAll


{-| Consumers: everything but the hub, batteries and solar panels.
-}
consumersOf : Maybe Device -> List Device -> List Device
consumersOf hub devices =
    devices
        |> List.filter
            (\d ->
                let
                    n =
                        String.toLower d.name
                in
                Just d.id
                    /= Maybe.map .id hub
                    && not (Dev.isBatteryDevice d)
                    && d.kind
                    /= "solar_panel"
                    && not (String.contains "solar" n)
                    && not (String.contains "pv" n)
            )


consumerPower : Readings -> Device -> Float
consumerPower readings d =
    let
        dr =
            Dict.get d.id readings |> Maybe.withDefault Dict.empty
    in
    [ "power_consumption", "ac_output_power", "output_power", "current_power" ]
        |> List.filterMap (\m -> Dict.get m dr |> Maybe.map .value)
        |> List.head
        |> Maybe.withDefault 0


{-| Devices using power right now, biggest first (all of them; the scene draws 7).
-}
sceneConsumers : Int -> Readings -> List Device -> List Device
sceneConsumers now readings consumers =
    consumers
        |> List.map
            (\d ->
                let
                    dr =
                        Dict.get d.id readings |> Maybe.withDefault Dict.empty

                    last =
                        Dev.lastReport dr
                in
                ( d
                , if last /= 0 && now - last <= Dev.staleMs then
                    Dev.devicePower dr

                  else
                    0
                )
            )
        |> List.filter (\( _, p ) -> p >= Dev.activeW)
        |> List.sortBy (\( _, p ) -> -p)
        |> List.map Tuple.first



-- SVG PIECES


wire : String -> Float -> String -> String -> Svg msg
wire pathD power color id =
    let
        active =
            power > 0

        wireColor =
            if active then
                color

            else
                c.idle

        wireOpacity =
            if active then
                min (0.3 + (power / 800) * 0.5) 0.8

            else
                0.12

        glowOpacity =
            if active then
                min (0.15 + (power / 500) * 0.35) 0.5

            else
                0

        duration =
            if active then
                max 0.8 (4 / max (power / 100) 0.3)

            else
                0
    in
    Svg.g []
        ((if active then
            [ Svg.path [ SA.d pathD, SA.fill "none", SA.stroke wireColor, SA.strokeWidth "8", SA.strokeOpacity (f glowOpacity), SA.strokeLinecap "round", style "filter" "blur(4px)" ] [] ]

          else
            []
         )
            ++ [ Svg.path
                    [ SA.d pathD
                    , SA.fill "none"
                    , SA.stroke wireColor
                    , SA.strokeWidth "2"
                    , SA.strokeOpacity (f wireOpacity)
                    , SA.strokeLinecap "round"
                    , SA.strokeDasharray
                        (if active then
                            "none"

                         else
                            "4 4"
                        )
                    ]
                    []
               ]
            ++ (if active then
                    Svg.path [ SA.id id, SA.d pathD, SA.fill "none", SA.stroke "none" ] []
                        :: List.map
                            (\i ->
                                Svg.circle [ SA.r "3", SA.fill wireColor, SA.opacity "0.9" ]
                                    [ Svg.animateMotion [ SA.dur (f duration ++ "s"), SA.repeatCount "indefinite", SA.begin (f (-(duration / 3) * toFloat i) ++ "s") ]
                                        [ Svg.mpath [ HA.attribute "href" ("#" ++ id) ] [] ]
                                    ]
                            )
                            [ 0, 1, 2 ]

                else
                    []
               )
        )


node : { cx : Float, cy : Float, icon : String, label : String, value : String, color : String, radius : Float, filterId : String, onClick : Maybe Msg } -> Svg Msg
node o =
    let
        noEvents =
            style "pointer-events" "none"
    in
    Svg.g
        ([ style "cursor"
            (if o.onClick /= Nothing then
                "pointer"

             else
                "default"
            )
         ]
            ++ (case o.onClick of
                    Just m ->
                        [ Html.Events.onClick m ]

                    Nothing ->
                        []
               )
        )
        ([ Svg.circle [ SA.cx (f o.cx), SA.cy (f o.cy), SA.r (f (o.radius + 10)), SA.fill o.color, SA.opacity "0.08" ] []
         , Svg.circle [ SA.cx (f o.cx), SA.cy (f o.cy), SA.r (f o.radius), SA.fill "#1e293b", SA.stroke o.color, SA.strokeWidth "2", SA.filter ("url(#" ++ o.filterId ++ ")") ] []
         ]
            ++ (if o.onClick /= Nothing then
                    [ Svg.circle [ SA.cx (f o.cx), SA.cy (f o.cy), SA.r (f (o.radius + 14)), SA.fill "transparent" ] [] ]

                else
                    []
               )
            ++ [ Svg.text_
                    [ SA.x (f o.cx)
                    , SA.y (f (o.cy + 1))
                    , SA.textAnchor "middle"
                    , SA.dominantBaseline "central"
                    , SA.fontSize
                        (if o.radius > 20 then
                            "18"

                         else
                            "14"
                        )
                    , noEvents
                    ]
                    [ Svg.text o.icon ]
               , Svg.text_ [ SA.x (f o.cx), SA.y (f (o.cy + o.radius + 14)), SA.textAnchor "middle", SA.fill "#94a3b8", SA.fontSize "11", noEvents ] [ Svg.text o.label ]
               , Svg.text_ [ SA.x (f o.cx), SA.y (f (o.cy + o.radius + 28)), SA.textAnchor "middle", SA.fill o.color, SA.fontSize "13", SA.fontWeight "bold", noEvents ] [ Svg.text o.value ]
               ]
        )


rect : List ( String, String ) -> Svg msg
rect attrs =
    Svg.rect (List.map (\( k, v ) -> HA.attribute k v) attrs) []


el : String -> List ( String, String ) -> Svg msg
el tag attrs =
    Svg.node tag (List.map (\( k, v ) -> HA.attribute k v) attrs) []


grp : String -> List (Svg msg) -> Svg msg
grp opacity children =
    Svg.g [ SA.opacity opacity ] children


house : Bool -> Float -> List (Svg msg)
house isNight pvPower =
    let
        night a b =
            if isNight then
                a

            else
                b

        roomLabel x y t =
            Svg.text_ [ SA.x x, SA.y y, SA.fill (night "rgba(148, 163, 184, 0.18)" "rgba(71, 85, 105, 0.35)"), SA.fontSize "9", SA.fontWeight "600", SA.textAnchor "middle", HA.attribute "letter-spacing" "1" ] [ Svg.text t ]

        stars =
            [ ( 45, 22, 1.2 ), ( 120, 45, 0.8 ), ( 200, 15, 1 ), ( 310, 38, 0.7 ), ( 420, 18, 1.1 ), ( 580, 30, 0.9 ), ( 670, 12, 1.3 ), ( 750, 42, 0.7 ), ( 830, 20, 1 ), ( 920, 35, 0.8 ), ( 960, 55, 0.6 ), ( 70, 70, 0.5 ), ( 180, 58, 0.9 ), ( 640, 52, 0.6 ), ( 890, 65, 0.7 ), ( 30, 110, 0.5 ), ( 950, 95, 0.6 ), ( 985, 140, 0.4 ) ]

        line x1 y1 x2 y2 stroke w =
            el "line" [ ( "x1", x1 ), ( "y1", y1 ), ( "x2", x2 ), ( "y2", y2 ), ( "stroke", stroke ), ( "stroke-width", w ) ]

        wallStroke =
            "rgba(148, 163, 184, 0.08)"

        panels =
            [ ( 340, 118 ), ( 390, 118 ), ( 440, 118 ), ( 490, 118 ), ( 540, 118 ), ( 590, 118 ), ( 365, 148 ), ( 415, 148 ), ( 465, 148 ), ( 515, 148 ), ( 565, 148 ), ( 615, 148 ) ]

        windows =
            [ ( 200, 240 ), ( 660, 240 ), ( 200, 400 ), ( 770, 440 ) ]
    in
    [ rect [ ( "width", "1000" ), ( "height", "600" ), ( "fill", "url(#sky-grad)" ) ] ]
        ++ (if isNight then
                List.indexedMap
                    (\i ( x, y, r ) ->
                        let
                            lo =
                                0.3 + toFloat (modBy 3 i) * 0.15
                        in
                        Svg.circle [ SA.cx (f x), SA.cy (f y), SA.r (f r), SA.fill "#e2e8f0", SA.opacity (f (0.4 + toFloat (modBy 3 i) * 0.15)) ]
                            [ Svg.animate [ SA.attributeName "opacity", SA.values (f lo ++ ";" ++ f (0.6 + toFloat (modBy 2 i) * 0.2) ++ ";" ++ f lo), SA.dur (String.fromInt (3 + modBy 4 i) ++ "s"), SA.repeatCount "indefinite" ] [] ]
                    )
                    stars

            else
                [ grp "0.6"
                    [ el "ellipse" [ ( "cx", "150" ), ( "cy", "60" ), ( "rx", "50" ), ( "ry", "18" ), ( "fill", "white" ), ( "opacity", "0.5" ) ]
                    , el "ellipse" [ ( "cx", "130" ), ( "cy", "55" ), ( "rx", "30" ), ( "ry", "14" ), ( "fill", "white" ), ( "opacity", "0.4" ) ]
                    , el "ellipse" [ ( "cx", "170" ), ( "cy", "52" ), ( "rx", "35" ), ( "ry", "12" ), ( "fill", "white" ), ( "opacity", "0.45" ) ]
                    , el "ellipse" [ ( "cx", "700" ), ( "cy", "40" ), ( "rx", "60" ), ( "ry", "20" ), ( "fill", "white" ), ( "opacity", "0.45" ) ]
                    , el "ellipse" [ ( "cx", "680" ), ( "cy", "35" ), ( "rx", "35" ), ( "ry", "14" ), ( "fill", "white" ), ( "opacity", "0.35" ) ]
                    , el "ellipse" [ ( "cx", "730" ), ( "cy", "33" ), ( "rx", "40" ), ( "ry", "13" ), ( "fill", "white" ), ( "opacity", "0.4" ) ]
                    , el "ellipse" [ ( "cx", "400" ), ( "cy", "80" ), ( "rx", "40" ), ( "ry", "14" ), ( "fill", "white" ), ( "opacity", "0.3" ) ]
                    , el "ellipse" [ ( "cx", "385" ), ( "cy", "76" ), ( "rx", "25" ), ( "ry", "10" ), ( "fill", "white" ), ( "opacity", "0.25" ) ]
                    ]
                ]
           )
        ++ (if isNight then
                [ Svg.g []
                    [ el "circle" [ ( "cx", "900" ), ( "cy", "50" ), ( "r", "40" ), ( "fill", "url(#moon-glow)" ) ]
                    , el "circle" [ ( "cx", "900" ), ( "cy", "50" ), ( "r", "18" ), ( "fill", "#d1d5db" ), ( "opacity", "0.85" ) ]
                    , el "circle" [ ( "cx", "907" ), ( "cy", "45" ), ( "r", "14" ), ( "fill", "#0c1929" ), ( "opacity", "0.7" ) ]
                    ]
                ]

            else
                [ Svg.g []
                    ([ el "circle" [ ( "cx", "900" ), ( "cy", "55" ), ( "r", "55" ), ( "fill", "rgba(250, 204, 21, 0.12)" ) ]
                     , el "circle" [ ( "cx", "900" ), ( "cy", "55" ), ( "r", "35" ), ( "fill", "rgba(250, 204, 21, 0.2)" ) ]
                     , el "circle" [ ( "cx", "900" ), ( "cy", "55" ), ( "r", "20" ), ( "fill", "#facc15" ) ]
                     ]
                        ++ List.map
                            (\angle ->
                                let
                                    rad =
                                        toFloat angle * pi / 180
                                in
                                el "line"
                                    [ ( "x1", f (900 + cos rad * 24) ), ( "y1", f (55 + sin rad * 24) ), ( "x2", f (900 + cos rad * 32) ), ( "y2", f (55 + sin rad * 32) ), ( "stroke", "#facc15" ), ( "stroke-width", "2" ), ( "stroke-linecap", "round" ), ( "opacity", "0.6" ) ]
                            )
                            [ 0, 45, 90, 135, 180, 225, 270, 315 ]
                    )
                ]
           )
        ++ [ rect [ ( "x", "0" ), ( "y", "530" ), ( "width", "1000" ), ( "height", "70" ), ( "fill", night "#0a1220" "#166534" ) ]
           , line "0" "530" "1000" "530" (night "rgba(148, 163, 184, 0.12)" "rgba(34, 197, 94, 0.3)") "1"
           ]
        ++ List.map
            (\gx ->
                grp (night "0.15" "0.4")
                    [ el "line" [ ( "x1", f gx ), ( "y1", "530" ), ( "x2", f (gx - 3) ), ( "y2", "522" ), ( "stroke", "#22c55e" ), ( "stroke-width", "1" ), ( "stroke-linecap", "round" ) ]
                    , el "line" [ ( "x1", f (gx + 3) ), ( "y1", "530" ), ( "x2", f (gx + 5) ), ( "y2", "521" ), ( "stroke", "#22c55e" ), ( "stroke-width", "1" ), ( "stroke-linecap", "round" ) ]
                    , el "line" [ ( "x1", f (gx + 6) ), ( "y1", "530" ), ( "x2", f (gx + 4) ), ( "y2", "524" ), ( "stroke", "#22c55e" ), ( "stroke-width", "1" ), ( "stroke-linecap", "round" ) ]
                    ]
            )
            [ 30, 55, 95, 110, 900, 925, 950, 970 ]
        ++ [ grp (night "0.2" "0.5")
                [ rect [ ( "x", "23" ), ( "y", "460" ), ( "width", "6" ), ( "height", "70" ), ( "rx", "2" ), ( "fill", "#4a3728" ) ]
                , el "ellipse" [ ( "cx", "26" ), ( "cy", "440" ), ( "rx", "28" ), ( "ry", "35" ), ( "fill", "#166534" ) ]
                , el "ellipse" [ ( "cx", "18" ), ( "cy", "455" ), ( "rx", "18" ), ( "ry", "22" ), ( "fill", "#15803d" ) ]
                , el "ellipse" [ ( "cx", "36" ), ( "cy", "450" ), ( "rx", "20" ), ( "ry", "25" ), ( "fill", "#14532d" ) ]
                ]
           , grp (night "0.2" "0.5")
                [ rect [ ( "x", "967" ), ( "y", "465" ), ( "width", "5" ), ( "height", "65" ), ( "rx", "2" ), ( "fill", "#4a3728" ) ]
                , el "ellipse" [ ( "cx", "970" ), ( "cy", "448" ), ( "rx", "24" ), ( "ry", "30" ), ( "fill", "#166534" ) ]
                , el "ellipse" [ ( "cx", "962" ), ( "cy", "458" ), ( "rx", "16" ), ( "ry", "20" ), ( "fill", "#15803d" ) ]
                , el "ellipse" [ ( "cx", "978" ), ( "cy", "455" ), ( "rx", "18" ), ( "ry", "22" ), ( "fill", "#14532d" ) ]
                ]
           , el "polygon" [ ( "points", "500,60 140,190 140,530 860,530 860,190" ), ( "fill", night "rgba(30, 41, 59, 0.4)" "rgba(241, 245, 249, 0.55)" ), ( "stroke", night "rgba(148, 163, 184, 0.15)" "rgba(100, 116, 139, 0.3)" ), ( "stroke-width", "1.5" ) ]
           , el "polygon" [ ( "points", "500,60 120,195 880,195" ), ( "fill", night "rgba(20, 30, 48, 0.5)" "rgba(148, 163, 184, 0.4)" ), ( "stroke", night "rgba(148, 163, 184, 0.15)" "rgba(100, 116, 139, 0.3)" ), ( "stroke-width", "1.5" ) ]
           , line "500" "60" "500" "195" "rgba(148, 163, 184, 0.06)" "0.5"
           , rect [ ( "x", "680" ), ( "y", "95" ), ( "width", "30" ), ( "height", "60" ), ( "fill", "rgba(30, 41, 59, 0.6)" ), ( "stroke", "rgba(148, 163, 184, 0.12)" ), ( "stroke-width", "1" ) ]
           , rect [ ( "x", "676" ), ( "y", "90" ), ( "width", "38" ), ( "height", "8" ), ( "rx", "2" ), ( "fill", "rgba(40, 50, 70, 0.6)" ), ( "stroke", "rgba(148, 163, 184, 0.1)" ), ( "stroke-width", "0.5" ) ]
           ]
        ++ List.map
            (\( px, py ) ->
                Svg.g []
                    ([ rect [ ( "x", f (px - 20) ), ( "y", f (py - 12) ), ( "width", "40" ), ( "height", "24" ), ( "rx", "2" ), ( "fill", night "rgba(30, 58, 100, 0.5)" "rgba(30, 64, 120, 0.7)" ), ( "stroke", ifThen (pvPower > 0) "rgba(245, 158, 11, 0.3)" "rgba(148, 163, 184, 0.12)" ), ( "stroke-width", "0.8" ) ]
                     , line (f px) (f (py - 12)) (f px) (f (py + 12)) "rgba(148, 163, 184, 0.08)" "0.5"
                     , line (f (px - 20)) (f py) (f (px + 20)) (f py) "rgba(148, 163, 184, 0.08)" "0.5"
                     ]
                        ++ (if pvPower > 0 then
                                [ rect [ ( "x", f (px - 20) ), ( "y", f (py - 12) ), ( "width", "40" ), ( "height", "24" ), ( "rx", "2" ), ( "fill", "rgba(245, 158, 11, 0.06)" ) ] ]

                            else
                                []
                           )
                    )
            )
            panels
        ++ [ line "140" "365" "860" "365" wallStroke "1"
           , line "380" "195" "380" "365" wallStroke "1"
           , line "620" "195" "620" "365" wallStroke "1"
           , line "500" "365" "500" "530" wallStroke "1"
           , roomLabel "260" "210" "BEDROOM"
           , roomLabel "500" "210" "HALLWAY"
           , roomLabel "740" "210" "BATHROOM"
           , roomLabel "320" "380" "LIVING ROOM"
           , roomLabel "680" "380" "KITCHEN"
           , grp "0.12"
                [ rect [ ( "x", "170" ), ( "y", "280" ), ( "width", "90" ), ( "height", "60" ), ( "rx", "4" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , rect [ ( "x", "170" ), ( "y", "275" ), ( "width", "90" ), ( "height", "12" ), ( "rx", "3" ), ( "fill", "#64748b" ) ]
                , rect [ ( "x", "175" ), ( "y", "278" ), ( "width", "25" ), ( "height", "8" ), ( "rx", "2" ), ( "fill", "#94a3b8" ) ]
                , rect [ ( "x", "210" ), ( "y", "278" ), ( "width", "25" ), ( "height", "8" ), ( "rx", "2" ), ( "fill", "#94a3b8" ) ]
                , rect [ ( "x", "173" ), ( "y", "296" ), ( "width", "84" ), ( "height", "40" ), ( "rx", "2" ), ( "fill", "#334155" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "270" ), ( "y", "300" ), ( "width", "24" ), ( "height", "30" ), ( "rx", "2" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , el "circle" [ ( "cx", "282" ), ( "cy", "296" ), ( "r", "5" ), ( "fill", "#fbbf24" ), ( "opacity", "0.3" ) ]
                , rect [ ( "x", "278" ), ( "y", "290" ), ( "width", "8" ), ( "height", "12" ), ( "rx", "1" ), ( "fill", "#64748b" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "330" ), ( "y", "230" ), ( "width", "35" ), ( "height", "80" ), ( "rx", "2" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , line "347" "230" "347" "310" "#64748b" "0.5"
                ]
           , grp "0.12"
                [ rect [ ( "x", "650" ), ( "y", "245" ), ( "width", "80" ), ( "height", "40" ), ( "rx", "10" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "1.2" ) ]
                , el "circle" [ ( "cx", "710" ), ( "cy", "265" ), ( "r", "5" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , rect [ ( "x", "654" ), ( "y", "249" ), ( "width", "72" ), ( "height", "32" ), ( "rx", "8" ), ( "fill", "rgba(59, 130, 246, 0.04)" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "770" ), ( "y", "250" ), ( "width", "24" ), ( "height", "18" ), ( "rx", "3" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "ellipse" [ ( "cx", "782" ), ( "cy", "278" ), ( "rx", "14" ), ( "ry", "12" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "825" ), ( "y", "260" ), ( "width", "20" ), ( "height", "16" ), ( "rx", "4" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , line "835" "252" "835" "260" "#64748b" "0.8"
                ]
           , grp "0.08" [ rect [ ( "x", "820" ), ( "y", "230" ), ( "width", "30" ), ( "height", "22" ), ( "rx", "2" ), ( "fill", "rgba(148, 163, 184, 0.15)" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ] ]
           , grp "0.08" (List.map (\s -> rect [ ( "x", f (395 + toFloat s * 18) ), ( "y", f (340 - toFloat s * 6) ), ( "width", "16" ), ( "height", "3" ), ( "rx", "1" ), ( "fill", "#64748b" ) ]) (List.range 0 5))
           , line "393" "345" "505" "305" "rgba(148, 163, 184, 0.06)" "1"
           , grp "0.12"
                [ rect [ ( "x", "170" ), ( "y", "470" ), ( "width", "120" ), ( "height", "40" ), ( "rx", "6" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , rect [ ( "x", "170" ), ( "y", "465" ), ( "width", "120" ), ( "height", "10" ), ( "rx", "4" ), ( "fill", "#64748b" ) ]
                , rect [ ( "x", "165" ), ( "y", "470" ), ( "width", "10" ), ( "height", "35" ), ( "rx", "4" ), ( "fill", "#64748b" ) ]
                , rect [ ( "x", "285" ), ( "y", "470" ), ( "width", "10" ), ( "height", "35" ), ( "rx", "4" ), ( "fill", "#64748b" ) ]
                , line "210" "478" "210" "505" "rgba(148, 163, 184, 0.08)" "0.5"
                , line "250" "478" "250" "505" "rgba(148, 163, 184, 0.08)" "0.5"
                ]
           , grp "0.1" [ rect [ ( "x", "200" ), ( "y", "440" ), ( "width", "60" ), ( "height", "24" ), ( "rx", "3" ), ( "fill", "#334155" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ] ]
           , grp "0.12"
                [ rect [ ( "x", "310" ), ( "y", "390" ), ( "width", "80" ), ( "height", "5" ), ( "rx", "1" ), ( "fill", "#475569" ) ]
                , rect [ ( "x", "300" ), ( "y", "395" ), ( "width", "100" ), ( "height", "55" ), ( "rx", "3" ), ( "fill", "#1e293b" ), ( "stroke", "#64748b" ), ( "stroke-width", "1" ) ]
                , rect [ ( "x", "304" ), ( "y", "399" ), ( "width", "92" ), ( "height", "47" ), ( "rx", "1" ), ( "fill", "rgba(59, 130, 246, 0.03)" ) ]
                , rect [ ( "x", "340" ), ( "y", "450" ), ( "width", "20" ), ( "height", "4" ), ( "rx", "1" ), ( "fill", "#64748b" ) ]
                ]
           , grp "0.1"
                [ line "440" "395" "440" "500" "#64748b" "1.5"
                , el "path" [ ( "d", "M 430,395 Q 440,385 450,395" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "1" ) ]
                , el "circle" [ ( "cx", "440" ), ( "cy", "390" ), ( "r", "8" ), ( "fill", "rgba(251, 191, 36, 0.06)" ) ]
                ]
           , grp "0.05" [ el "ellipse" [ ( "cx", "280" ), ( "cy", "490" ), ( "rx", "70" ), ( "ry", "25" ), ( "fill", "#94a3b8" ) ] ]
           , grp "0.12"
                [ rect [ ( "x", "560" ), ( "y", "440" ), ( "width", "120" ), ( "height", "30" ), ( "rx", "3" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "circle" [ ( "cx", "580" ), ( "cy", "480" ), ( "r", "8" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "circle" [ ( "cx", "620" ), ( "cy", "480" ), ( "r", "8" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "circle" [ ( "cx", "660" ), ( "cy", "480" ), ( "r", "8" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                ]
           , grp "0.12"
                [ rect [ ( "x", "720" ), ( "y", "385" ), ( "width", "40" ), ( "height", "70" ), ( "rx", "3" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "1" ) ]
                , line "720" "420" "760" "420" "#64748b" "0.5"
                , rect [ ( "x", "752" ), ( "y", "400" ), ( "width", "4" ), ( "height", "12" ), ( "rx", "1" ), ( "fill", "#64748b" ) ]
                , rect [ ( "x", "752" ), ( "y", "428" ), ( "width", "4" ), ( "height", "12" ), ( "rx", "1" ), ( "fill", "#64748b" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "775" ), ( "y", "395" ), ( "width", "50" ), ( "height", "35" ), ( "rx", "2" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "circle" [ ( "cx", "790" ), ( "cy", "405" ), ( "r", "5" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , el "circle" [ ( "cx", "810" ), ( "cy", "405" ), ( "r", "5" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , el "circle" [ ( "cx", "790" ), ( "cy", "420" ), ( "r", "5" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , el "circle" [ ( "cx", "810" ), ( "cy", "420" ), ( "r", "5" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                ]
           , grp "0.1"
                [ rect [ ( "x", "540" ), ( "y", "395" ), ( "width", "45" ), ( "height", "28" ), ( "rx", "6" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "1" ) ]
                , line "562" "387" "562" "395" "#64748b" "1.2"
                , el "path" [ ( "d", "M 558,387 Q 562,382 566,387" ), ( "fill", "none" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                ]
           , grp "0.08"
                [ rect [ ( "x", "590" ), ( "y", "500" ), ( "width", "60" ), ( "height", "20" ), ( "rx", "2" ), ( "fill", "#475569" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.5" ) ]
                , rect [ ( "x", "585" ), ( "y", "502" ), ( "width", "8" ), ( "height", "16" ), ( "rx", "2" ), ( "fill", "#475569" ) ]
                , rect [ ( "x", "647" ), ( "y", "502" ), ( "width", "8" ), ( "height", "16" ), ( "rx", "2" ), ( "fill", "#475569" ) ]
                ]
           , grp "0.15"
                [ rect [ ( "x", "482" ), ( "y", "490" ), ( "width", "36" ), ( "height", "40" ), ( "rx", "2" ), ( "fill", "#334155" ), ( "stroke", "#94a3b8" ), ( "stroke-width", "1" ) ]
                , el "circle" [ ( "cx", "510" ), ( "cy", "512" ), ( "r", "2.5" ), ( "fill", "#fbbf24" ) ]
                , rect [ ( "x", "488" ), ( "y", "495" ), ( "width", "24" ), ( "height", "14" ), ( "rx", "1" ), ( "fill", "none" ), ( "stroke", "rgba(148, 163, 184, 0.15)" ), ( "stroke-width", "0.5" ) ]
                , rect [ ( "x", "488" ), ( "y", "514" ), ( "width", "24" ), ( "height", "12" ), ( "rx", "1" ), ( "fill", "none" ), ( "stroke", "rgba(148, 163, 184, 0.15)" ), ( "stroke-width", "0.5" ) ]
                ]
           , rect [ ( "x", "475" ), ( "y", "530" ), ( "width", "50" ), ( "height", "4" ), ( "rx", "1" ), ( "fill", "rgba(148, 163, 184, 0.06)" ) ]
           ]
        ++ List.map
            (\( wx, wy ) ->
                let
                    ( ww, wh ) =
                        ( 70, 50 )
                in
                Svg.g []
                    [ rect [ ( "x", f (wx - 3) ), ( "y", f (wy - 3) ), ( "width", f (ww + 6) ), ( "height", f (wh + 6) ), ( "rx", "5" ), ( "fill", night "rgba(251, 191, 36, 0.04)" "rgba(135, 206, 250, 0.06)" ), ( "filter", "url(#glow-window)" ) ]
                    , rect [ ( "x", f wx ), ( "y", f wy ), ( "width", f ww ), ( "height", f wh ), ( "rx", "3" ), ( "fill", night "rgba(251, 191, 36, 0.07)" "rgba(135, 206, 250, 0.2)" ), ( "stroke", night "rgba(251, 191, 36, 0.15)" "rgba(135, 206, 250, 0.35)" ), ( "stroke-width", "0.8" ) ]
                    , line (f (wx + ww / 2)) (f wy) (f (wx + ww / 2)) (f (wy + wh)) "rgba(148, 163, 184, 0.1)" "0.5"
                    , line (f wx) (f (wy + wh / 2)) (f (wx + ww)) (f (wy + wh / 2)) "rgba(148, 163, 184, 0.1)" "0.5"
                    , line (f (wx + 4)) (f (wy + 2)) (f (wx + 4)) (f (wy + wh - 2)) "rgba(148, 163, 184, 0.05)" "2"
                    , line (f (wx + ww - 4)) (f (wy + 2)) (f (wx + ww - 4)) (f (wy + wh - 2)) "rgba(148, 163, 184, 0.05)" "2"
                    ]
            )
            windows
        ++ [ grp "0.15"
                [ rect [ ( "x", "130" ), ( "y", "380" ), ( "width", "18" ), ( "height", "24" ), ( "rx", "2" ), ( "fill", "#334155" ), ( "stroke", "#64748b" ), ( "stroke-width", "0.8" ) ]
                , el "circle" [ ( "cx", "139" ), ( "cy", "390" ), ( "r", "3" ), ( "fill", "none" ), ( "stroke", "#3b82f6" ), ( "stroke-width", "0.5" ) ]
                , line "136" "398" "142" "398" "#64748b" "0.5"
                ]
           , el "circle" [ ( "cx", "500" ), ( "cy", "310" ), ( "r", "200" ), ( "fill", "url(#hub-ambient)" ) ]
           ]


ifThen : Bool -> a -> a -> a
ifThen cond a b =
    if cond then
        a

    else
        b


defs : Bool -> Svg msg
defs isNight =
    let
        glow id dev color op =
            Svg.filter [ SA.id id ] [ el "feDropShadow" [ ( "dx", "0" ), ( "dy", "0" ), ( "stdDeviation", dev ), ( "flood-color", color ), ( "flood-opacity", op ) ] ]
    in
    Svg.defs []
        [ glow "glow-solar" "6" "#f59e0b" "0.6"
        , glow "glow-battery" "6" "#22c55e" "0.6"
        , glow "glow-grid" "6" "#3b82f6" "0.6"
        , glow "glow-hub" "8" "#06b6d4" "0.7"
        , glow "glow-load" "4" "#ef4444" "0.5"
        , Svg.filter [ SA.id "glow-window" ] [ el "feGaussianBlur" [ ( "in", "SourceGraphic" ), ( "stdDeviation", "3" ) ] ]
        , Svg.radialGradient [ SA.id "hub-ambient", SA.cx "500", SA.cy "310", SA.r "200", SA.gradientUnits "userSpaceOnUse" ]
            [ el "stop" [ ( "offset", "0%" ), ( "stop-color", "#06b6d4" ), ( "stop-opacity", "0.06" ) ]
            , el "stop" [ ( "offset", "100%" ), ( "stop-color", "#06b6d4" ), ( "stop-opacity", "0" ) ]
            ]
        , Svg.radialGradient [ SA.id "moon-glow", SA.cx "50%", SA.cy "50%", SA.r "50%" ]
            [ el "stop" [ ( "offset", "0%" ), ( "stop-color", "#e2e8f0" ), ( "stop-opacity", "0.3" ) ]
            , el "stop" [ ( "offset", "100%" ), ( "stop-color", "#e2e8f0" ), ( "stop-opacity", "0" ) ]
            ]
        , Svg.linearGradient [ SA.id "sky-grad", SA.x1 "0", SA.y1 "0", SA.x2 "0", SA.y2 "1" ]
            [ el "stop" [ ( "offset", "0%" ), ( "stop-color", ifThen isNight "#0c1929" "#2563eb" ) ]
            , el "stop" [ ( "offset", "100%" ), ( "stop-color", ifThen isNight "#080e1a" "#7dd3fc" ) ]
            ]
        ]



-- VIEW


truncateName : String -> String
truncateName n =
    if String.length n > 14 then
        String.left 13 n ++ "…"

    else
        n


view : Inputs -> { scene : List (Html Msg), summary : Html Msg }
view i =
    let
        felicity =
            List.filter (\d -> d.kind == "felicity_inverter") i.devices

        ecoflows =
            List.filter (\d -> d.kind == "ecoflow_delta") i.devices

        hub =
            List.head felicity

        get m =
            val m hub i.readings |> Maybe.withDefault 0

        pvPower =
            get "pv_power"

        acOutputPower =
            get "ac_output_power"

        gridInput =
            get "grid_input_power"

        gridPower =
            if gridInput /= 0 then
                gridInput

            else
                get "grid_meter_power"

        chargeP =
            get "battery_charge_power"

        dischargeP =
            get "battery_discharge_power"

        batterySoc =
            case i.batterySoc of
                Just s ->
                    s

                Nothing ->
                    get "battery_soc"

        consumers =
            consumersOf hub i.devices

        active =
            sceneConsumers i.now i.readings consumers

        scene =
            List.take 7 active

        hiddenActive =
            List.length active - List.length scene

        positions =
            consumerPositions (List.length scene)

        ecoPositions =
            List.indexedMap (\k _ -> Point 930 (420 + toFloat k * 80)) ecoflows

        totalConsumption =
            if acOutputPower /= 0 then
                acOutputPower

            else
                1

        selfSufficiency =
            if gridPower > 0 then
                max 0 (round ((1 - gridPower / totalConsumption) * 100))

            else
                100

        batteryState =
            if chargeP > 10 then
                "Charging"

            else if dischargeP > 10 then
                "Discharging"

            else
                "Idle"

        batteryPowerVal =
            if chargeP > 10 then
                chargeP

            else if dischargeP > 10 then
                dischargeP

            else
                0

        ecoReading d m =
            Api.metric d.id m i.readings |> Maybe.map .value

        wires =
            List.concat
                [ if pvPower > 0 then
                    [ ( "M 500,80 L 500,280", pvPower, c.solar ) ]

                  else
                    []
                , if gridPower > 10 then
                    [ ( flowPath pos.grid pos.hub, gridPower, c.grid ) ]

                  else
                    []
                , if chargeP > 10 then
                    [ ( flowPath pos.hub pos.battery, chargeP, c.battery ) ]

                  else
                    []
                , if dischargeP > 10 then
                    [ ( flowPath pos.battery pos.hub, dischargeP, c.battery ) ]

                  else
                    []
                , List.map2
                    (\eco p ->
                        let
                            inP =
                                ecoReading eco "input_power" |> Maybe.withDefault 0

                            outP =
                                ecoReading eco "output_power" |> Maybe.withDefault 0
                        in
                        if inP > 10 then
                            [ ( flowPath pos.hub p, inP, c.hub ) ]

                        else if outP > 10 then
                            [ ( flowPath p pos.hub, outP, c.hub ) ]

                        else
                            []
                    )
                    ecoflows
                    ecoPositions
                    |> List.concat
                , List.map2
                    (\d p ->
                        let
                            power =
                                consumerPower i.readings d
                        in
                        ( flowPath pos.hub p
                        , power
                        , if power > 0 then
                            c.load

                          else
                            c.idle
                        )
                    )
                    scene
                    positions
                ]
                |> List.indexedMap (\k ( d, p, col ) -> wire d p col ("efh-w" ++ String.fromInt k))

        nodes =
            [ node { cx = pos.solar.x, cy = pos.solar.y, icon = "☀️", label = "Solar Panels", value = formatPower pvPower, color = c.solar, radius = 26, filterId = "glow-solar", onClick = Nothing }
            , node { cx = pos.hub.x, cy = pos.hub.y, icon = "⚡", label = hub |> Maybe.map .name |> Maybe.withDefault "Inverter", value = formatPower acOutputPower, color = c.hub, radius = 32, filterId = "glow-hub", onClick = hub |> Maybe.map (\h -> OpenPopup h.id) }
            , node { cx = pos.grid.x, cy = pos.grid.y, icon = "🏭", label = "Grid", value = formatPower gridPower, color = c.grid, radius = 22, filterId = "glow-grid", onClick = Nothing }
            , node
                { cx = pos.battery.x
                , cy = pos.battery.y
                , icon = "🔋"
                , label = "Battery " ++ String.fromInt (round batterySoc) ++ "%"
                , value = ifThen (batteryPowerVal > 0) (formatPower batteryPowerVal) batteryState
                , color = c.battery
                , radius = 22
                , filterId = "glow-battery"
                , onClick = Nothing
                }
            ]
                ++ List.map2
                    (\eco p ->
                        let
                            soc =
                                case ecoReading eco "soc" of
                                    Just s ->
                                        s

                                    Nothing ->
                                        ecoReading eco "battery_soc" |> Maybe.withDefault 0

                            inP =
                                ecoReading eco "input_power" |> Maybe.withDefault 0

                            power =
                                if inP /= 0 then
                                    inP

                                else
                                    ecoReading eco "output_power" |> Maybe.withDefault 0
                        in
                        node { cx = p.x, cy = p.y, icon = "🔋", label = eco.name ++ " " ++ String.fromInt (round soc) ++ "%", value = formatPower power, color = c.hub, radius = 20, filterId = "glow-hub", onClick = Just (OpenPopup eco.id) }
                    )
                    ecoflows
                    ecoPositions
                ++ (if List.isEmpty scene then
                        [ Svg.text_ [ SA.x "500", SA.y "470", SA.textAnchor "middle", SA.fill "#94a3b8", SA.fontSize "13", testid "efh-no-active" ] [ Svg.text "No device drawing power right now" ] ]

                    else
                        []
                   )
                ++ (if hiddenActive > 0 then
                        [ Svg.text_ [ SA.x "500", SA.y "515", SA.textAnchor "middle", SA.fill "#94a3b8", SA.class "efh-more", testid "efh-more-active" ] [ Svg.text ("+" ++ String.fromInt hiddenActive ++ " more using power — see Devices below") ] ]

                    else
                        []
                   )
                ++ List.map2
                    (\d p ->
                        let
                            power =
                                consumerPower i.readings d
                        in
                        node
                            { cx = p.x
                            , cy = p.y
                            , icon = Dev.deviceIcon d.name d.kind
                            , label = truncateName d.name
                            , value = formatPower power
                            , color = ifThen (power > 0) c.load c.idle
                            , radius = 16
                            , filterId = "glow-load"
                            , onClick = Just (OpenPopup d.id)
                            }
                    )
                    scene
                    positions

        themeBtn m label =
            button
                [ class
                    ("efh-theme-btn"
                        ++ ifThen (i.themeMode == m) " efh-theme-btn-active" ""
                    )
                , onClick (SetThemeMode m)
                ]
                [ text label ]

        modeBtn m id label =
            button
                [ testid id
                , onClick (SetSummaryMode m)
                , style "padding" "5px 12px"
                , style "font-size" "11px"
                , style "font-weight" "600"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                , style "background" (ifThen (i.summaryMode == m) "var(--accent-grid)" "transparent")
                , style "color" (ifThen (i.summaryMode == m) "white" "var(--text-secondary)")
                ]
                [ text label ]

        stat key label value color extra =
            div [ class "efh-stat", testid "efh-stat", HA.attribute "data-stat" key ]
                ([ span [ class "efh-stat-label" ] [ text label ]
                 , span [ class "efh-stat-value", style "color" color ] [ text value ]
                 ]
                    ++ (case extra of
                            Just e ->
                                [ span [ style "font-size" "11px", style "color" "#94a3b8" ] [ text e ] ]

                            Nothing ->
                                []
                       )
                )

        t =
            i.today

        stats =
            case i.summaryMode of
                Live ->
                    [ stat "live-solar" "Solar" (formatPower pvPower) c.solar Nothing
                    , stat "live-consumption" "Consumption" (formatPower acOutputPower) c.load Nothing
                    , stat "live-battery" "Battery" (String.fromInt (round batterySoc) ++ "%") c.battery (Just (batteryState ++ ifThen (batteryPowerVal > 0) (" " ++ formatPower batteryPowerVal) ""))
                    , stat "live-grid" "Grid" (formatPower gridPower) c.grid Nothing
                    , stat "live-self-sufficiency" "Self-Sufficiency" (String.fromInt selfSufficiency ++ "%") c.hub Nothing
                    ]

                Today ->
                    [ stat "today-solar" "Solar" (toFixed 1 t.pvKwh ++ " kWh") c.solar Nothing
                    , stat "today-usage" "Usage" (toFixed 1 t.consumptionKwh ++ " kWh") c.load Nothing
                    , stat "today-grid-import" "Grid Import" (toFixed 1 t.gridImportKwh ++ " kWh") c.grid Nothing
                    , stat "today-self-consumption" "Self-Consumption" (String.fromInt t.selfConsumptionPct ++ "%") c.battery Nothing
                    , stat "today-peak-solar"
                        "Peak Solar"
                        (formatPower t.peakPv.watts)
                        c.solar
                        (if t.peakPv.timestamp > 0 then
                            Just ("@ " ++ TimeFmt.hhmm i.zone t.peakPv.timestamp)

                         else
                            Nothing
                        )
                    , stat "today-co2-saved" "CO2 Saved" (toFixed 1 t.co2SavedKg ++ " kg") c.battery Nothing
                    ]
    in
    { scene =
        [ div [ class "efh-header" ]
            [ div [ class "efh-title" ] [ text "Energy Flow" ]
            , div [ class "efh-theme-toggle" ] [ themeBtn Auto "Auto", themeBtn Day "Day", themeBtn Night "Night" ]
            ]
        , div [ class "efh-svg-wrap", style "background" (ifThen i.isNight "#080e1a" "#7dd3fc") ]
            [ Svg.svg [ SA.class "efh-svg", SA.viewBox "0 0 1000 600" ]
                (defs i.isNight :: house i.isNight pvPower ++ wires ++ nodes)
            ]
        ]
    , summary =
        div [ class "efh-summary", testid "efh-summary", HA.attribute "data-mode" (ifThen (i.summaryMode == Live) "live" "today") ]
            (div [ style "display" "flex", style "align-items" "center", style "padding" "8px 4px" ]
                [ div [ style "display" "flex", style "gap" "2px", style "background" "var(--bg-primary)", style "border-radius" "6px", style "padding" "2px", style "border" "1px solid var(--border)" ]
                    [ modeBtn Live "efh-summary-mode-live" "Live", modeBtn Today "efh-summary-mode-today" "Today" ]
                ]
                :: stats
            )
    }
