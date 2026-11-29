module Pages.Planner.Chart exposing (Series, lineSeries, view)

{-| A small composed line/area chart in SVG for the Solar Planner (the React
page uses Recharts; the markup keeps Recharts' class names: `recharts-surface`,
`recharts-legend-item`). Series are indexed by position (5-min steps).
-}

import Html exposing (Html, div, li, span, text, ul)
import Html.Attributes exposing (class, style)
import Svg exposing (g, line, path, svg)
import Svg.Attributes as SA
import Ui.CentralFmt exposing (jsNum, toFixed)


type alias Series =
    { name : String
    , color : String
    , dash : String
    , width : Float
    , opacity : Float
    , area : Bool
    , right : Bool
    , values : List (Maybe Float)
    }


lineSeries : String -> String -> List (Maybe Float) -> Series
lineSeries name color values =
    { name = name, color = color, dash = "", width = 1.5, opacity = 1, area = False, right = False, values = values }


plotVW : Float
plotVW =
    1000


niceStep : Float -> Float
niceStep raw =
    let
        mag =
            10 ^ toFloat (floor (logBase 10 (max raw 1.0e-9)))

        r =
            raw / mag
    in
    mag
        * (if r <= 1 then
            1

           else if r <= 2 then
            2

           else if r <= 2.5 then
            2.5

           else if r <= 5 then
            5

           else
            10
          )


niceDomain : List Float -> ( Float, Float, Float )
niceDomain vals =
    let
        lo =
            min 0 (List.minimum vals |> Maybe.withDefault 0)

        hi =
            max 1 (List.maximum vals |> Maybe.withDefault 1)

        stepV =
            niceStep ((hi - lo) / 4)
    in
    ( toFloat (floor (lo / stepV)) * stepV, toFloat (ceiling (hi / stepV)) * stepV, stepV )


range : Float -> Float -> Float -> List Float
range a b s =
    if s <= 0 || a > b + s / 1000 then
        []

    else
        a :: range (a + s) b s


view :
    { height : Float
    , count : Int
    , tickEvery : Int
    , xLabel : Int -> String
    , series : List Series
    , refLines : List Int
    , rightDomain : Maybe ( Float, Float )
    , narrow : Bool
    }
    -> Html msg
view cfg =
    let
        hasRight =
            List.any .right cfg.series

        padL =
            if cfg.narrow then
                34

            else
                56

        padR =
            if hasRight then
                padL

            else
                8

        axisH =
            22

        legendH =
            if cfg.narrow then
                40

            else
                28

        plotH =
            Basics.max 80 (cfg.height - axisH - legendH)

        leftVals =
            cfg.series |> List.filter (not << .right) |> List.concatMap (.values >> List.filterMap identity)

        ( lLo, lHi, lStep ) =
            niceDomain leftVals

        ( rLo, rHi ) =
            Maybe.withDefault ( 0, 100 ) cfg.rightDomain

        -- plot coordinates: x 0..1000, y 0..100 (stretched; strokes do not scale)
        xOf i =
            (if cfg.count <= 1 then
                0.5

             else
                toFloat i / toFloat (cfg.count - 1)
            )
                * plotVW

        yFrac right v =
            if right then
                1 - (v - rLo) / (rHi - rLo)

            else
                1 - (v - lLo) / (lHi - lLo)

        yOf right v =
            yFrac right v * 100

        fmt v =
            if cfg.narrow && abs v >= 1000 then
                jsNum (v / 1000) ++ "k"

            else
                jsNum v

        segments s =
            s.values
                |> List.indexedMap Tuple.pair
                |> List.foldr
                    (\( i, mv ) acc ->
                        case ( mv, acc ) of
                            ( Just v, cur :: rest ) ->
                                (( i, v ) :: cur) :: rest

                            ( Nothing, [] :: _ ) ->
                                acc

                            ( Nothing, _ ) ->
                                [] :: acc

                            ( Just v, [] ) ->
                                [ [ ( i, v ) ] ]
                    )
                    [ [] ]
                |> List.filter (not << List.isEmpty)

        ns =
            Html.Attributes.attribute "vector-effect" "non-scaling-stroke"

        pathFor s seg =
            let
                d =
                    "M" ++ String.join "L" (List.map (\( i, v ) -> toFixed 2 (xOf i) ++ "," ++ toFixed 3 (yOf s.right v)) seg)
            in
            if s.area then
                let
                    base =
                        yOf s.right
                            (if s.right then
                                rLo

                             else
                                Basics.max lLo (Basics.min lHi 0)
                            )

                    first =
                        List.head seg |> Maybe.map Tuple.first |> Maybe.withDefault 0

                    lastI =
                        List.reverse seg |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault 0
                in
                g []
                    [ path [ SA.d (d ++ "L" ++ toFixed 2 (xOf lastI) ++ "," ++ toFixed 3 base ++ "L" ++ toFixed 2 (xOf first) ++ "," ++ toFixed 3 base ++ "Z"), SA.fill s.color, SA.fillOpacity "0.12", SA.stroke "none" ] []
                    , path [ SA.d d, SA.fill "none", SA.stroke s.color, SA.strokeWidth (jsNum s.width), ns ] []
                    ]

            else
                path ([ SA.d d, SA.fill "none", SA.stroke s.color, SA.strokeWidth (jsNum s.width), SA.opacity (jsNum s.opacity), ns ] ++ (if s.dash == "" then [] else [ SA.strokeDasharray s.dash ])) []

        leftTicks =
            range lLo lHi lStep

        rightTicks =
            range rLo rHi ((rHi - rLo) / 4)

        xTicks =
            List.range 0 (cfg.count - 1) |> List.filter (\i -> modBy (Basics.max 1 (cfg.tickEvery + 1)) i == 0)

        fontSize =
            if cfg.narrow then
                "10px"

            else
                "11px"

        yLabel right v =
            div
                [ style "position" "absolute"
                , style "top" (jsNum (yFrac right v * 100) ++ "%")
                , style "transform" "translateY(-50%)"
                , style (if right then "left" else "right") "6px"
                , style "white-space" "nowrap"
                ]
                [ text (fmt v) ]

        vline x stroke dash =
            line [ SA.x1 (jsNum x), SA.x2 (jsNum x), SA.y1 "0", SA.y2 "100", SA.stroke stroke, SA.strokeDasharray dash, ns ] []
    in
    div [ class "recharts-wrapper", style "position" "relative", style "width" "100%", style "font-size" fontSize, style "color" "#94a3b8" ]
        [ div [ style "display" "flex", style "height" (jsNum plotH ++ "px") ]
            [ div [ class "recharts-yAxis", style "position" "relative", style "width" (jsNum padL ++ "px"), style "flex" "none" ] (List.map (yLabel False) leftTicks)
            , svg [ SA.class "recharts-surface", SA.viewBox ("0 0 " ++ jsNum plotVW ++ " 100"), SA.preserveAspectRatio "none", style "flex" "1", style "min-width" "0", style "height" "100%", style "overflow" "visible" ]
                ([ g [ SA.class "recharts-cartesian-grid" ]
                    (List.map (\v -> line [ SA.x1 "0", SA.x2 (jsNum plotVW), SA.y1 (jsNum (yOf False v)), SA.y2 (jsNum (yOf False v)), SA.stroke "#334155", SA.strokeDasharray "3 3", ns ] []) leftTicks
                        ++ List.map (\i -> vline (xOf i) "#334155" "3 3") xTicks
                    )
                 , g [] (List.map (\i -> vline (xOf i) "#475569" "4 4") cfg.refLines)
                 ]
                    ++ List.map (\s -> g [ SA.class "recharts-line" ] (List.map (pathFor s) (segments s))) cfg.series
                )
            , div [ class "recharts-yAxis", style "position" "relative", style "width" (jsNum padR ++ "px"), style "flex" "none" ]
                (if hasRight then
                    List.map (yLabel True) rightTicks

                 else
                    []
                )
            ]
        , div [ class "recharts-xAxis", style "position" "relative", style "height" (jsNum axisH ++ "px"), style "margin" ("0 " ++ jsNum padR ++ "px 0 " ++ jsNum padL ++ "px") ]
            (let
                labelled =
                    List.filterMap (\i -> case cfg.xLabel i of
                                            "" -> Nothing
                                            l -> Just ( i, l )) xTicks

                n =
                    List.length labelled

                keepEvery =
                    if cfg.narrow then
                        Basics.max 1 (ceiling (toFloat n / 4))

                    else
                        1
             in
             labelled
                |> List.indexedMap Tuple.pair
                |> List.filterMap
                    (\( k, ( i, l ) ) ->
                        if modBy keepEvery k /= 0 then
                            Nothing

                        else
                            Just (div [ style "position" "absolute", style "left" (jsNum (xOf i / plotVW * 100) ++ "%"), style "top" "4px", style "transform" "translateX(-50%)", style "white-space" "nowrap" ] [ text l ])
                    )
            )
        , div [ class "recharts-legend-wrapper", style "text-align" "center" ]
            [ ul [ class "recharts-default-legend", style "padding" "0", style "margin" "0", style "text-align" "center" ]
                (List.map
                    (\s ->
                        li [ class "recharts-legend-item", style "display" "inline-block", style "margin-right" "10px" ]
                            [ span [ style "display" "inline-block", style "width" (if cfg.narrow then "8px" else "14px"), style "height" "2px", style "background" s.color, style "vertical-align" "middle", style "margin-right" "4px" ] []
                            , span [ class "recharts-legend-item-text", style "color" s.color ] [ text s.name ]
                            ]
                    )
                    cfg.series
                )
            ]
        ]
