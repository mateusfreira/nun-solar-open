module Pages.Central.WaterChart exposing (Metric, metrics, view)

{-| Interactive water-quality chart (essentials of InteractiveWaterChart.tsx in
Elm SVG): metric toggle chips, one auto-scaled line per selected metric, time
ticks. Only metrics with history are offered.
-}

import Dict exposing (Dict)
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (attribute, class, style, type_)
import Html.Events exposing (onClick)
import Shared exposing (testid)
import Svg exposing (g, line, polyline, svg)
import Svg.Attributes as SA
import Time
import Ui.CentralFmt exposing (jsNum, pad2, toFixed)


type alias Metric =
    { key : String, metric : String, label : String, unit : String, color : String, decimals : Int }


metrics : List Metric
metrics =
    [ Metric "ph" "water_ph" "pH" "pH" "#a78bfa" 2
    , Metric "temp" "water_temperature" "Temp" "°C" "#f59e0b" 1
    , Metric "tds" "water_tds" "TDS" "ppm" "#38bdf8" 0
    , Metric "salinity" "water_salinity" "Salinity" "ppm" "#34d399" 0
    , Metric "ec" "water_ec" "EC" "µS/cm" "#60a5fa" 0
    , Metric "orp" "water_orp" "ORP" "mV" "#fb923c" 0
    , Metric "do" "water_dissolved_oxygen" "O₂" "mg/L" "#22d3ee" 1
    ]


chartW : Float
chartW =
    1000


chartH : Float
chartH =
    100


view :
    { moduleId : String
    , history : Dict String (List ( Int, Float ))
    , selected : List String
    , onToggle : String -> msg
    , zone : Time.Zone
    , emptyText : String
    }
    -> Html msg
view cfg =
    let
        series k =
            Dict.get k cfg.history |> Maybe.withDefault []

        available =
            List.filter (\m -> not (List.isEmpty (series m.key))) metrics

        allTs =
            available |> List.concatMap (\m -> List.map Tuple.first (series m.key))
    in
    if List.isEmpty available || List.isEmpty allTs then
        div [ class "sis-dash-water-chart-empty", testid ("sis-dash-water-chart-empty-" ++ cfg.moduleId) ] [ text cfg.emptyText ]

    else
        let
            visible =
                List.filter (\m -> List.member m.key cfg.selected) available

            t0 =
                List.minimum allTs |> Maybe.withDefault 0

            t1 =
                List.maximum allTs |> Maybe.withDefault 1

            padL =
                0

            padR =
                0

            padT =
                4

            padB =
                4

            plotW =
                chartW - padL - padR

            plotH =
                chartH - padT - padB

            xOf t =
                padL + (if t1 == t0 then 0.5 else toFloat (t - t0) / toFloat (t1 - t0)) * plotW

            lineFor m =
                let
                    pts =
                        series m.key

                    vals =
                        List.map Tuple.second pts

                    lo =
                        List.minimum vals |> Maybe.withDefault 0

                    hi =
                        List.maximum vals |> Maybe.withDefault 1

                    ( a, b ) =
                        if hi == lo then
                            ( lo - 1, hi + 1 )

                        else
                            ( lo - (hi - lo) * 0.05, hi + (hi - lo) * 0.05 )

                    yOf v =
                        padT + (1 - (v - a) / (b - a)) * plotH
                in
                polyline
                    [ SA.points (pts |> List.map (\( t, v ) -> toFixed 1 (xOf t) ++ "," ++ toFixed 1 (yOf v)) |> String.join " ")
                    , SA.fill "none"
                    , SA.stroke m.color
                    , SA.strokeWidth "2.25"
                    , attribute "vector-effect" "non-scaling-stroke"
                    , attribute "data-metric" m.key
                    ]
                    []

            ticks =
                List.range 0 4
                    |> List.map
                        (\i ->
                            let
                                t =
                                    t0 + round (toFloat (t1 - t0) * toFloat i / 4)

                                p =
                                    Time.millisToPosix t
                            in
                            div [ style "position" "absolute", style "left" (jsNum (xOf t / chartW * 100) ++ "%"), style "top" "4px", style "transform" ("translateX(-" ++ String.fromInt (i * 25) ++ "%)"), style "white-space" "nowrap" ]
                                [ text (monthNum (Time.toMonth cfg.zone p) ++ "/" ++ pad2 (Time.toDay cfg.zone p)) ]
                        )

            grid =
                List.range 0 4
                    |> List.map
                        (\i ->
                            let
                                y =
                                    padT + plotH * toFloat i / 4
                            in
                            line [ SA.x1 (jsNum padL), SA.x2 (jsNum (chartW - padR)), SA.y1 (jsNum y), SA.y2 (jsNum y), SA.stroke "rgba(148,163,184,0.15)", attribute "vector-effect" "non-scaling-stroke" ] []
                        )
        in
        div [ class "wq-chart", testid ("sis-dash-water-chart-" ++ cfg.moduleId), attribute "data-selected" (visible |> List.map .key |> String.join ",") ]
            [ div [ class "wq-chips", testid ("wq-chips-" ++ cfg.moduleId) ]
                (available
                    |> List.map
                        (\m ->
                            let
                                on =
                                    List.member m.key cfg.selected
                            in
                            button
                                ([ type_ "button"
                                 , class
                                    ("wq-chip "
                                        ++ (if on then
                                                "active"

                                            else
                                                ""
                                           )
                                    )
                                 , testid ("wq-chip-" ++ m.key ++ "-" ++ cfg.moduleId)
                                 , attribute "data-active"
                                    (if on then
                                        "true"

                                     else
                                        "false"
                                    )
                                 , onClick (cfg.onToggle m.key)
                                 ]
                                    ++ (if on then
                                            [ style "border-color" m.color, style "color" m.color ]

                                        else
                                            []
                                       )
                                )
                                [ span [ class "wq-chip-dot", style "background" m.color ] [], text m.label ]
                        )
                )
            , svg [ SA.viewBox ("0 0 " ++ jsNum chartW ++ " " ++ jsNum chartH), SA.width "100%", SA.height "232", SA.preserveAspectRatio "none", SA.class "wq-svg" ]
                [ g [] grid
                , g [] (List.map lineFor visible)
                ]
            , div [ style "position" "relative", style "height" "22px", style "font-size" "10px", style "color" "#64748b" ] ticks
            ]


monthNum : Time.Month -> String
monthNum m =
    pad2
        (case m of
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
        )

