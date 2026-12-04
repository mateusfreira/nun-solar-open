module Pages.OffGrid.Bars exposing (Series, niceMax, view)

{-| Grouped bar chart (one group per month), drawn in SVG.
-}

import Html exposing (Html, div, span, text)
import Html.Attributes as HA
import Svg exposing (g, line, rect, svg, text_, title)
import Svg.Attributes as A


type alias Series =
    { name : String, color : String, values : List Float }


{-| A round axis top above the largest value: 1, 2, 2.5, 5 × 10ⁿ.
-}
niceMax : Float -> Float
niceMax v =
    if v <= 0 then
        1

    else
        let
            p =
                10 ^ toFloat (floor (logBase 10 v))

            steps =
                [ 1, 2, 2.5, 5, 10 ]
        in
        steps |> List.map ((*) p) |> List.filter (\s -> s >= v) |> List.head |> Maybe.withDefault (10 * p)


f : Float -> String
f =
    String.fromFloat


view : { testid : String, labels : List String, series : List Series, format : Float -> String, height : Float } -> Html msg
view cfg =
    let
        w =
            640

        h =
            cfg.height

        left =
            56

        bottom =
            26

        plotW =
            w - left - 8

        plotH =
            h - bottom - 10

        n =
            max 1 (List.length cfg.labels)

        top =
            cfg.series |> List.concatMap .values |> List.maximum |> Maybe.withDefault 0 |> niceMax

        groupW =
            plotW / toFloat n

        k =
            max 1 (List.length cfg.series)

        barW =
            min 28 ((groupW * 0.78) / toFloat k)

        y v =
            10 + plotH * (1 - v / top)

        ticks =
            List.range 0 4 |> List.map (\t -> top * toFloat t / 4)

        bar gi si s =
            case List.drop gi s.values |> List.head of
                Just v ->
                    let
                        x =
                            left + groupW * toFloat gi + (groupW - barW * toFloat k) / 2 + barW * toFloat si
                    in
                    [ rect
                        [ A.x (f x)
                        , A.y (f (y v))
                        , A.width (f (max 1 (barW - 2)))
                        , A.height (f (max 0 (10 + plotH - y v)))
                        , A.rx "3"
                        , A.fill s.color
                        , A.class "og-bar"
                        ]
                        [ title [] [ text (s.name ++ ": " ++ cfg.format v) ] ]
                    ]

                Nothing ->
                    []

        everyLabel =
            if n > 12 then
                2

            else
                1
    in
    div [ HA.class "og-bars", HA.attribute "data-testid" cfg.testid ]
        [ svg [ A.viewBox ("0 0 " ++ f w ++ " " ++ f h), A.class "og-bars-svg", HA.attribute "role" "img" ]
            (List.map
                (\t ->
                    g []
                        [ line [ A.x1 (f left), A.x2 (f (w - 8)), A.y1 (f (y t)), A.y2 (f (y t)), A.class "og-grid-line" ] []
                        , text_ [ A.x (f (left - 6)), A.y (f (y t + 4)), A.textAnchor "end", A.class "og-axis" ] [ text (cfg.format t) ]
                        ]
                )
                ticks
                ++ List.concat
                    (List.indexedMap (\gi _ -> List.concat (List.indexedMap (bar gi) cfg.series)) cfg.labels)
                ++ List.indexedMap
                    (\gi l ->
                        if modBy everyLabel gi == 0 then
                            text_ [ A.x (f (left + groupW * (toFloat gi + 0.5))), A.y (f (h - 8)), A.textAnchor "middle", A.class "og-axis" ] [ text l ]

                        else
                            g [] []
                    )
                    cfg.labels
            )
        , if List.length cfg.series > 1 then
            div [ HA.class "og-legend" ]
                (List.map (\s -> span [ HA.class "og-legend-item" ] [ span [ HA.class "og-legend-dot", HA.style "background" s.color ] [], text s.name ]) cfg.series)

          else
            text ""
        ]
