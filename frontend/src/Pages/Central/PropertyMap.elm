module Pages.Central.PropertyMap exposing (view)

{-| Map-first hero: a stylised isometric property scene at a fixed 1000×560
coord space with clickable live pins (port of PropertyMap.tsx). The stage is
scaled to its box by the central island (ResizeObserver).
-}

import Html exposing (Html, button, div, text)
import Html.Attributes exposing (attribute, class, style)
import Html.Events exposing (onClick)
import Pages.Central.Derive exposing (Snapshot)
import Shared exposing (testid)
import Svg exposing (Svg, circle, defs, ellipse, g, linearGradient, path, polygon, polyline, radialGradient, rect, stop, svg)
import Svg.Attributes as SA
import Ui.CentralFmt exposing (jsNum, rnd, toFixed)


type alias P =
    ( Float, Float )


lerp : P -> P -> Float -> P
lerp ( ax, ay ) ( bx, by ) t =
    ( ax + (bx - ax) * t, ay + (by - ay) * t )


bilerp : P -> P -> P -> P -> Float -> Float -> P
bilerp p00 p10 p01 p11 u v =
    lerp (lerp p00 p10 u) (lerp p01 p11 u) v


poly : List P -> String
poly pts =
    pts |> List.map (\( x, y ) -> toFixed 1 x ++ "," ++ toFixed 1 y) |> String.join " "


pA : P
pA =
    ( 746, 452 )


pB : P
pB =
    ( 566, 396 )


pD : P
pD =
    ( 930, 384 )


up : Float
up =
    -152


lift : P -> P
lift ( x, y ) =
    ( x, y + up )


pA2 : P
pA2 =
    lift pA


pB2 : P
pB2 =
    lift pB


pD2 : P
pD2 =
    lift pD


pK2 : P
pK2 =
    ( Tuple.first pB2 + (Tuple.first pD2 - Tuple.first pA2), Tuple.second pB2 + (Tuple.second pD2 - Tuple.second pA2) )


roof : Float
roof =
    -74


mid : P -> P -> P
mid ( ax, ay ) ( bx, by ) =
    ( (ax + bx) / 2, (ay + by) / 2 + roof )


pR1 : P
pR1 =
    mid pA2 pD2


pR2 : P
pR2 =
    mid pB2 pK2


panelCells : List (List P)
panelCells =
    let
        cols =
            4

        rows =
            3

        inset =
            0.06
    in
    List.range 0 (cols - 1)
        |> List.concatMap
            (\i ->
                List.range 0 (rows - 1)
                    |> List.map
                        (\j ->
                            let
                                u0 =
                                    (toFloat i + inset) / cols

                                u1 =
                                    (toFloat i + 1 - inset) / cols

                                v0 =
                                    (toFloat j + inset) / rows

                                v1 =
                                    (toFloat j + 1 - inset) / rows

                                at =
                                    bilerp pA2 pB2 pR1 pR2
                            in
                            [ at u0 v0, at u1 v0, at u1 v1, at u0 v1 ]
                        )
            )


windowQuad : P -> P -> Float -> Float -> Float -> Float -> List P
windowQuad ( ox, oy ) ( hx, hy ) wu wv su sv =
    let
        at du dv =
            ( ox + hx * du, oy + hy * du + up * dv )
    in
    [ at wu wv, at (wu + su) wv, at (wu + su) (wv + sv), at wu (wv + sv) ]


fmtW : Maybe Float -> String
fmtW w =
    w |> Maybe.map (\x -> rnd x ++ " W") |> Maybe.withDefault "—"


fmtKw : Maybe Float -> String
fmtKw w =
    case w of
        Just x ->
            if x >= 1000 then
                toFixed 2 (x / 1000) ++ " kW"

            else
                rnd x ++ " W"

        Nothing ->
            "—"


type alias Pin =
    { key : String, x : Float, y : Float, emoji : String, cap : String, val : String, color : String }


buildPins : Snapshot -> List Pin
buildPins s =
    let
        base =
            [ Pin "solar" 858 58 "🔆" "Solar array" (fmtKw s.solarW) "#f5a623"
            , Pin "grid" 112 212 "🔌" "Grid" (fmtW s.gridW) "#60a5fa"
            , Pin "quality" 342 202 "🧪" "Quality probe" (s.ph |> Maybe.map (\p -> "pH " ++ toFixed 1 p) |> Maybe.withDefault "—") "#a78bfa"
            , Pin "lake" 296 322 "🐟" "Tilápia lake" (s.tankDepth |> Maybe.map (\d -> rnd d ++ " cm") |> Maybe.withDefault "live") "#22d3ee"
            , Pin "cistern" 506 300 "🛢️" "Cistern" (s.tankPct |> Maybe.map (\p -> rnd p ++ "%") |> Maybe.withDefault "—") "#38bdf8"
            , Pin "inverter" 452 402 "⚡" "Inverter" (fmtW s.consumptionW) "#ef6a5f"
            , Pin "battery" 792 458 "🔋" "Battery" (s.batterySoc |> Maybe.map (\p -> rnd p ++ "%") |> Maybe.withDefault "—") "#34d399"
            ]
    in
    case s.carId of
        Just _ ->
            let
                lock =
                    case s.carLocked of
                        Just True ->
                            " 🔒"

                        Just False ->
                            " 🔓"

                        Nothing ->
                            ""
            in
            base ++ [ Pin "car" 905 500 "🚗" (Maybe.withDefault "Car" s.carName) ((s.carSoc |> Maybe.map (\c -> jsNum c ++ "%") |> Maybe.withDefault "—") ++ lock) "#9b8cff" ]

        Nothing ->
            base


grad : String -> String -> List ( String, String ) -> Svg msg
grad id vec stops =
    let
        part i =
            String.words vec |> List.drop i |> List.head |> Maybe.withDefault "0"
    in
    linearGradient [ SA.id id, SA.x1 (part 0), SA.y1 (part 1), SA.x2 (part 2), SA.y2 (part 3) ] (List.map (\( o, c ) -> stop [ SA.offset o, SA.stopColor c ] []) stops)


rgrad : String -> ( String, String, String ) -> List ( String, String ) -> Svg msg
rgrad id ( cx, cy, r ) stops =
    radialGradient [ SA.id id, SA.cx cx, SA.cy cy, SA.r r ] (List.map (\( o, c ) -> stop [ SA.offset o, SA.stopColor c ] []) stops)


pct : Float -> Float -> String
pct v total =
    jsNum (v / total * 100) ++ "%"


view : Snapshot -> (String -> msg) -> Html msg
view snapshot onSelect =
    let
        flowActive =
            Maybe.withDefault 0 snapshot.solarW > 5

        hL =
            ( Tuple.first pB - Tuple.first pA, Tuple.second pB - Tuple.second pA )

        hR =
            ( Tuple.first pD - Tuple.first pA, Tuple.second pD - Tuple.second pA )

        ( r1x, r1y ) =
            pR1

        dash attrs =
            path ([ SA.fill "none", SA.strokeDasharray "5 9" ] ++ attrs) []
    in
    div [ class "map-scene", testid "central-map-scene" ]
        [ div [ class "map-stage" ]
            (svg [ SA.width "1000", SA.height "560", SA.viewBox "0 0 1000 560", attribute "aria-hidden" "true", SA.shapeRendering "geometricPrecision" ]
                [ defs []
                    [ grad "cm-sky" "0 0 0 1" [ ( "0", "#0a1122" ), ( "1", "#0d1a30" ) ]
                    , rgrad "cm-grass" ( "0.5", "0.35", "0.85" ) [ ( "0", "#294f38" ), ( "0.6", "#1c3d29" ), ( "1", "#122a1c" ) ]
                    , rgrad "cm-lake" ( "0.42", "0.36", "0.75" ) [ ( "0", "#2f83bd" ), ( "1", "#12405f" ) ]
                    , grad "cm-wall-lit" "0 0 1 0.4" [ ( "0", "#eef1f5" ), ( "1", "#cdd6e2" ) ]
                    , grad "cm-wall-shade" "0 0 1 0.3" [ ( "0", "#aab6c6" ), ( "1", "#8695a8" ) ]
                    , grad "cm-roof-back" "0 0 0 1" [ ( "0", "#59667d" ), ( "1", "#3f4a5e" ) ]
                    , grad "cm-gable" "0 0 0 1" [ ( "0", "#c3ccd9" ), ( "1", "#9aa7ba" ) ]
                    , grad "cm-panel" "0 0 1 1" [ ( "0", "#1a2c4a" ), ( "1", "#0e1b30" ) ]
                    , grad "cm-window" "0 0 0 1" [ ( "0", "#ffe0a3" ), ( "1", "#f3a52a" ) ]
                    , grad "cm-window-cold" "0 0 0 1" [ ( "0", "#33455f" ), ( "1", "#1d2c42" ) ]
                    , grad "cm-door" "0 0 0 1" [ ( "0", "#8a5a34" ), ( "1", "#623d20" ) ]
                    , grad "cm-car" "0 0 0 1" [ ( "0", "#f4f7fb" ), ( "1", "#c8d2df" ) ]
                    ]

                -- sky + grass
                , rect [ SA.x "0", SA.y "0", SA.width "1000", SA.height "560", SA.fill "url(#cm-sky)" ] []
                , path [ SA.d "M0 188 Q500 168 1000 188 L1000 560 L0 560 Z", SA.fill "url(#cm-grass)" ] []
                , path [ SA.d "M300 330 Q460 360 560 388", SA.stroke "#3a5a41", SA.strokeWidth "14", SA.fill "none", SA.opacity "0.5", SA.strokeLinecap "round" ] []
                , path [ SA.d "M560 388 Q740 430 900 456", SA.stroke "#3a5a41", SA.strokeWidth "14", SA.fill "none", SA.opacity "0.5", SA.strokeLinecap "round" ] []
                , ellipse [ SA.cx "748", SA.cy "452", SA.rx "235", SA.ry "52", SA.fill "#0a1a10", SA.opacity "0.55" ] []

                -- flow lines
                , dash
                    ([ SA.d ("M" ++ jsNum r1x ++ " " ++ jsNum r1y ++ " Q640 340 466 402")
                     , SA.stroke "#f5a623"
                     , SA.strokeWidth "3.2"
                     , SA.opacity
                        (if flowActive then
                            "0.95"

                         else
                            "0.28"
                        )
                     ]
                        ++ (if flowActive then
                                [ style "animation" "central-dashflow 1s linear infinite" ]

                            else
                                []
                           )
                    )
                , dash [ SA.d "M140 230 Q300 340 438 400", SA.stroke "#60a5fa", SA.strokeWidth "3", SA.opacity "0.5" ]
                , dash [ SA.d "M466 408 Q640 470 776 458", SA.stroke "#34d399", SA.strokeWidth "3.2", SA.opacity "0.8", style "animation" "central-dashflow 1.4s linear infinite" ]
                , dash [ SA.d "M460 392 Q486 348 506 316", SA.stroke "#38bdf8", SA.strokeWidth "2.6", SA.opacity "0.55" ]
                , path [ SA.d "M312 336 Q330 288 342 228", SA.stroke "#a78bfa", SA.strokeWidth "2.4", SA.fill "none", SA.strokeDasharray "4 8", SA.opacity "0.5" ] []

                -- tree
                , g []
                    [ ellipse [ SA.cx "92", SA.cy "452", SA.rx "52", SA.ry "16", SA.fill "#0a1a10", SA.opacity "0.5" ] []
                    , rect [ SA.x "86", SA.y "404", SA.width "12", SA.height "48", SA.rx "4", SA.fill "#5a4028" ] []
                    , circle [ SA.cx "92", SA.cy "392", SA.r "42", SA.fill "#245538" ] []
                    , circle [ SA.cx "70", SA.cy "404", SA.r "30", SA.fill "#2c6644" ] []
                    , circle [ SA.cx "112", SA.cy "400", SA.r "28", SA.fill "#1f4a31" ] []
                    ]

                -- lake
                , ellipse [ SA.cx "300", SA.cy "330", SA.rx "132", SA.ry "60", SA.fill "url(#cm-lake)", SA.stroke "#1c4c6b", SA.strokeWidth "2" ] []
                , ellipse [ SA.cx "296", SA.cy "322", SA.rx "104", SA.ry "44", SA.fill "none", SA.stroke "#5cc4f0", SA.strokeWidth "1.4", SA.opacity "0.35" ] []

                -- cistern
                , g []
                    [ ellipse [ SA.cx "506", SA.cy "352", SA.rx "30", SA.ry "9", SA.fill "#0a2233", SA.opacity "0.6" ] []
                    , path [ SA.d "M478 300 L534 300 L534 346 Q506 358 478 346 Z", SA.fill "#123b52", SA.stroke "#38bdf8", SA.strokeWidth "1.6" ] []
                    , path [ SA.d "M478 330 L534 330 L534 346 Q506 358 478 346 Z", SA.fill "#1f6f9e", SA.opacity "0.9" ] []
                    , ellipse [ SA.cx "506", SA.cy "300", SA.rx "28", SA.ry "8", SA.fill "#0d3a52", SA.stroke "#38bdf8", SA.strokeWidth "1.6" ] []
                    ]

                -- house
                , g []
                    ([ polygon [ SA.points (poly [ pA, pD, pD2, pA2 ]), SA.fill "url(#cm-wall-shade)" ] []
                     , polygon [ SA.points (poly [ pA, pB, pB2, pA2 ]), SA.fill "url(#cm-wall-lit)" ] []
                     , polygon [ SA.points (poly (windowQuad pA hR 0.34 0.34 0.2 0.34)), SA.fill "url(#cm-window-cold)", SA.stroke "#243347", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hR 0.64 0.34 0.2 0.34)), SA.fill "url(#cm-window-cold)", SA.stroke "#243347", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hL 0.18 0.46 0.16 0.32)), SA.fill "url(#cm-window)", SA.stroke "#7a5320", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hL 0.42 0.46 0.16 0.32)), SA.fill "url(#cm-window)", SA.stroke "#7a5320", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hL 0.66 0.46 0.16 0.32)), SA.fill "url(#cm-window)", SA.stroke "#7a5320", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hL 0.72 0.02 0.17 0.4)), SA.fill "url(#cm-door)", SA.stroke "#4a2c14", SA.strokeWidth "1.4" ] []
                     , polygon [ SA.points (poly (windowQuad pA hL 0.9 0.16 0.03 0.06)), SA.fill "#34d399" ] []
                     , polygon [ SA.points (poly [ pD2, pK2, pR2, pR1 ]), SA.fill "url(#cm-roof-back)" ] []
                     , polygon [ SA.points (poly [ pA2, pD2, pR1 ]), SA.fill "url(#cm-gable)" ] []
                     , polygon [ SA.points (poly [ pA2, pB2, pR2, pR1 ]), SA.fill "#0e1b30" ] []
                     ]
                        ++ List.map (\c -> polygon [ SA.points (poly c), SA.fill "url(#cm-panel)", SA.stroke "#4b7bb5", SA.strokeWidth "1" ] []) panelCells
                        ++ [ polyline [ SA.points (poly [ pR1, pR2 ]), SA.fill "none", SA.stroke "#6f7c92", SA.strokeWidth "2" ] []
                           , polyline [ SA.points (poly [ pA2, pB2 ]), SA.fill "none", SA.stroke "#e6ebf2", SA.strokeWidth "1.4", SA.opacity "0.7" ] []
                           ]
                    )

                -- EV car
                , g [ SA.transform "translate(905 476)" ]
                    [ ellipse [ SA.cx "0", SA.cy "34", SA.rx "86", SA.ry "15", SA.fill "#0a1a10", SA.opacity "0.5" ] []
                    , path [ SA.d "M-84 14 Q-84 -2 -66 -6 L-52 -8 Q-38 -30 -8 -32 L26 -32 Q54 -30 70 -8 L82 -4 Q92 0 92 14 L92 22 Q92 30 82 30 L-74 30 Q-84 30 -84 20 Z", SA.fill "url(#cm-car)", SA.stroke "#aab6c6", SA.strokeWidth "1.5" ] []
                    , path [ SA.d "M-44 -8 Q-32 -26 -8 -27 L24 -27 Q46 -26 60 -10 Z", SA.fill "#20344c", SA.opacity "0.9" ] []
                    , path [ SA.d "M-6 -27 L-6 -9 M22 -27 L22 -9", SA.stroke "#3a5170", SA.strokeWidth "1.4" ] []
                    , circle [ SA.cx "-50", SA.cy "30", SA.r "16", SA.fill "#161c26" ] []
                    , circle [ SA.cx "-50", SA.cy "30", SA.r "7", SA.fill "#454f5e" ] []
                    , circle [ SA.cx "56", SA.cy "30", SA.r "16", SA.fill "#161c26" ] []
                    , circle [ SA.cx "56", SA.cy "30", SA.r "7", SA.fill "#454f5e" ] []
                    , circle [ SA.cx "86", SA.cy "8", SA.r "3.4", SA.fill "#eaf3ff" ] []
                    , circle [ SA.cx "-78", SA.cy "6", SA.r "3", SA.fill "#34d399" ] []
                    ]
                ]
                :: List.map (viewPin onSelect) (buildPins snapshot)
            )
        ]


viewPin : (String -> msg) -> Pin -> Html msg
viewPin onSelect p =
    button
        [ class "map-pin"
        , testid ("map-pin-" ++ p.key)
        , onClick (onSelect p.key)
        , style "left" (pct p.x 1000)
        , style "top" (pct p.y 560)
        , style "border" "none"
        , style "background" "none"
        , attribute "aria-label" (p.cap ++ ": " ++ p.val)
        ]
        [ div
            [ class "map-node"
            , style "width" "42px"
            , style "height" "42px"
            , style "border" ("2px solid " ++ p.color)
            , style "box-shadow" ("0 0 14px " ++ p.color ++ "55")
            , style "font-size" "18px"
            ]
            [ text p.emoji ]
        , div [ class "val mono", style "color" p.color ] [ text p.val ]
        , div [ class "cap" ] [ text p.cap ]
        ]
