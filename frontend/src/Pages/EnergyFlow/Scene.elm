module Pages.EnergyFlow.Scene exposing
    ( Kind(..)
    , LabelAlert
    , bank24
    , cable
    , defs
    , ecoflowDelta2
    , ecoflowExtraBattery
    , felicityInverter
    , house
    , label
    , mainPackCount
    , mainRack
    , network
    , panelArray
    , smartPlug
    , srneController
    , sun
    )

{-| Illustrated building blocks of the Energy Flow scene (SVG, viewBox 1600×1080).
-}

import Html.Attributes exposing (attribute)
import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.FlowModel as FM exposing (BatteryState(..))
import Svg exposing (Svg, circle, ellipse, g, line, linearGradient, path, radialGradient, rect, stop, text, text_)
import Svg.Attributes as A


testid : String -> Svg.Attribute msg
testid =
    attribute "data-testid"


f : Float -> String
f =
    String.fromFloat


i : Int -> String
i =
    String.fromInt


translate : Float -> Float -> Svg.Attribute msg
translate x y =
    A.transform ("translate(" ++ f x ++ " " ++ f y ++ ")")



-- cables


type Kind
    = Solar
    | Ac
    | Dc
    | Battery
    | Network


kindName : Kind -> String
kindName k =
    case k of
        Solar ->
            "solar"

        Ac ->
            "ac"

        Dc ->
            "dc"

        Battery ->
            "battery"

        Network ->
            "network"


cable : { id : String, d : String, watts : Float, kind : Kind, reverse : Bool, label : Maybe ( Float, Float ) } -> Svg msg
cable c =
    let
        on =
            c.watts > FM.idleWatts

        width =
            if on then
                5 + min 7 (logBase 10 (c.watts + 1) * 2.2)

            else
                5

        period =
            if on then
                max 0.5 (4.2 - logBase 10 c.watts * 1.1)

            else
                0
    in
    g
        [ A.class
            ("ef-cable ef-"
                ++ kindName c.kind
                ++ (if on then
                        " is-on"

                    else
                        " is-off"
                   )
            )
        , testid ("flow-" ++ c.id)
        , attribute "data-active"
            (if on then
                "true"

             else
                "false"
            )
        , attribute "data-watts" (i (round c.watts))
        , attribute "data-direction"
            (if c.reverse then
                "reverse"

             else
                "forward"
            )
        ]
        ([ path [ A.d c.d, A.class "ef-sheath", A.strokeWidth (f (width + 7)) ] []
         , path [ A.d c.d, A.class "ef-core", A.strokeWidth (f width) ] []
         ]
            ++ (if on then
                    [ path [ A.d c.d, A.class "ef-glow", A.strokeWidth (f (width + 6)) ] []
                    , path
                        [ A.d c.d
                        , A.class "ef-pulse"
                        , A.strokeWidth (f width)
                        , A.style
                            ("animation-duration: "
                                ++ f period
                                ++ "s; animation-direction: "
                                ++ (if c.reverse then
                                        "reverse"

                                    else
                                        "normal"
                                   )
                            )
                        ]
                        []
                    ]
                        ++ (case c.label of
                                Just ( x, y ) ->
                                    [ wattTag x y (Fmt.watts c.watts) c.kind ]

                                Nothing ->
                                    []
                           )

                else
                    []
               )
        )


wattTag : Float -> Float -> String -> Kind -> Svg msg
wattTag x y txt kind =
    let
        w =
            14 + toFloat (String.length txt) * 8.4
    in
    g [ A.class ("ef-tag ef-" ++ kindName kind), translate (x - w / 2) (y - 13) ]
        [ rect [ A.width (f w), A.height "26", A.rx "13" ] []
        , text_ [ A.x (f (w / 2)), A.y "17.5", A.textAnchor "middle" ] [ text txt ]
        ]



-- labels


type alias LabelAlert =
    { text : String, detail : Maybe String, level : String }


label :
    { x : Float
    , y : Float
    , w : Float
    , title : String
    , value : String
    , sub : Maybe String
    , extra : Maybe String
    , tone : Maybe String
    , testid : String
    , stale : Maybe String
    , alert : Maybe LabelAlert
    }
    -> Svg msg
label l =
    let
        hasExtra =
            l.extra /= Nothing && l.extra /= Just ""

        hasStale =
            l.stale /= Nothing

        extraY =
            95

        staleY =
            if hasExtra then
                113

            else
                95

        alertY =
            95
                + (if hasExtra then
                    18

                   else
                    0
                  )
                + (if hasStale then
                    18

                   else
                    0
                  )

        h =
            86
                + (if hasExtra then
                    18

                   else
                    0
                  )
                + (if hasStale then
                    18

                   else
                    0
                  )
                + (case l.alert of
                    Just a ->
                        if a.detail /= Nothing then
                            36

                        else
                            18

                    Nothing ->
                        0
                  )

        cls =
            "ef-label "
                ++ (if hasStale then
                        "is-stale"

                    else
                        ""
                   )
                ++ " "
                ++ (case l.alert of
                        Just a ->
                            "is-alert is-alert-" ++ a.level

                        Nothing ->
                            ""
                   )
    in
    g [ A.class cls, translate l.x l.y, testid l.testid ]
        (List.filterMap identity
            [ Just (rect [ A.width (f l.w), A.height (i h), A.rx "16", A.filter "url(#ef-shadow)" ] [])
            , Just (text_ [ A.x "18", A.y "26", A.class "ef-label-title" ] [ text l.title ])
            , Just (text_ [ A.x "18", A.y "58", A.class "ef-label-value" ] [ text l.value ])
            , l.sub
                |> Maybe.andThen
                    (\s ->
                        if s == "" then
                            Nothing

                        else
                            Just (text_ [ A.x "18", A.y "77", A.class ("ef-label-sub " ++ Maybe.withDefault "" l.tone) ] [ text s ])
                    )
            , if hasExtra then
                Just (text_ [ A.x "18", A.y (i extraY), A.class "ef-label-sub" ] [ text (Maybe.withDefault "" l.extra) ])

              else
                Nothing
            , l.stale |> Maybe.map (\s -> text_ [ A.x "18", A.y (i staleY), A.class "ef-label-stale" ] [ text s ])
            , l.alert |> Maybe.map (\a -> text_ [ A.x "18", A.y (i alertY), A.class "ef-label-alert", testid (l.testid ++ "-alert") ] [ text a.text ])
            , l.alert
                |> Maybe.andThen .detail
                |> Maybe.map (\d -> text_ [ A.x "18", A.y (i (alertY + 18)), A.class "ef-label-alert-detail", testid (l.testid ++ "-alert-detail") ] [ text d ])
            ]
        )



-- illustrations


sun : Float -> Float -> Float -> Svg msg
sun x y intensity =
    if intensity <= 0.007 then
        g [ translate x y, A.class "ef-moon", testid "ef-moon" ]
            [ circle [ A.r "34", A.fill "#e9edf5" ] []
            , circle [ A.r "34", A.cx "14", A.cy "-8", A.fill "url(#ef-sky)" ] []
            ]

    else
        g [ translate x y, testid "ef-sun" ]
            [ circle [ A.r (f (70 + 40 * intensity)), A.fill "url(#ef-sun-halo)", A.opacity (f (0.4 + 0.6 * intensity)) ] []
            , g [ A.class "ef-rays", A.opacity (f (0.35 + 0.65 * intensity)) ]
                (List.range 0 11
                    |> List.map (\k -> rect [ A.x "-3", A.y "-74", A.width "6", A.height "18", A.rx "3", A.fill "#f7c544", A.transform ("rotate(" ++ i (k * 30) ++ ")") ] [])
                )
            , circle [ A.r "44", A.fill "url(#ef-sun-core)" ] []
            ]


panelArray : Float -> Float -> Int -> Int -> Float -> Svg msg
panelArray x y cols rows glint =
    let
        pw =
            74

        ph =
            50

        gap =
            6

        w =
            toFloat cols * (pw + gap)

        h =
            toFloat rows * (ph + gap)
    in
    g [ translate x y ]
        [ rect [ A.x "14", A.y (f (h * 0.62 + 6)), A.width "6", A.height "42", A.fill "#9aa3ad" ] []
        , rect [ A.x (f (w - 40)), A.y (f (h * 0.62 + 6)), A.width "6", A.height "42", A.fill "#9aa3ad" ] []
        , rect [ A.x "0", A.y (f (h * 0.62 + 44)), A.width (f (w - 10)), A.height "6", A.rx "3", A.fill "#b9c0c8" ] []
        , g [ A.transform "skewX(-22) scale(1 0.62)" ]
            (List.concatMap
                (\r ->
                    List.map
                        (\c ->
                            g [ translate (toFloat c * (pw + gap) + 30) (toFloat r * (ph + gap)) ]
                                ([ rect [ A.width (f pw), A.height (f ph), A.rx "2", A.fill "url(#ef-panel)", A.stroke "#c9d1da", A.strokeWidth "2.5" ] [] ]
                                    ++ List.map (\k -> line [ A.x1 (f (pw / 4 * k)), A.x2 (f (pw / 4 * k)), A.y1 "0", A.y2 (f ph), A.stroke "#9fc0e6", A.strokeOpacity "0.28" ] []) [ 1, 2, 3 ]
                                    ++ List.map (\k -> line [ A.x1 "0", A.x2 (f pw), A.y1 (f (ph / 3 * k)), A.y2 (f (ph / 3 * k)), A.stroke "#9fc0e6", A.strokeOpacity "0.28" ] []) [ 1, 2 ]
                                    ++ [ rect [ A.width (f pw), A.height (f ph), A.fill "url(#ef-glint)", A.opacity (f (0.15 + 0.6 * glint)) ] [] ]
                                )
                        )
                        (List.range 0 (cols - 1))
                )
                (List.range 0 (rows - 1))
            )
        ]


felicityInverter : Float -> Float -> Float -> Maybe Float -> Svg msg
felicityInverter x y pv soc =
    g [ translate x y, testid "ef-felicity" ]
        ([ rect [ A.x "6", A.y "10", A.width "180", A.height "250", A.rx "18", A.fill "#000", A.opacity "0.08" ] []
         , rect [ A.width "180", A.height "250", A.rx "18", A.fill "url(#ef-white)", A.stroke "#ded8cd" ] []
         , rect [ A.y "0", A.width "180", A.height "10", A.rx "5", A.fill "#ee7203" ] []
         , Svg.image [ attribute "href" "/assets/brands/felicity.png", A.x "22", A.y "26", A.width "136", A.height "37", A.preserveAspectRatio "xMidYMid meet" ] []
         , rect [ A.x "30", A.y "80", A.width "120", A.height "70", A.rx "8", A.fill "#0f2730" ] []
         , text_ [ A.x "42", A.y "104", A.class "ef-lcd" ] [ text ("PV  " ++ Fmt.watts pv) ]
         , text_ [ A.x "42", A.y "126", A.class "ef-lcd" ]
            [ text
                ("BAT "
                    ++ (case soc of
                            Just s ->
                                i (round s) ++ "%"

                            Nothing ->
                                "—"
                       )
                )
            ]
         , circle
            [ A.cx "140"
            , A.cy "98"
            , A.r "4"
            , A.fill
                (if pv > FM.idleWatts then
                    "#5ee08a"

                 else
                    "#3f5560"
                )
            ]
            []
         ]
            ++ List.map (\k -> circle [ A.cx (i (57 + k * 22)), A.cy "172", A.r "6", A.fill "#ece7de", A.stroke "#d3ccbf" ] []) [ 0, 1, 2, 3 ]
            ++ List.map (\k -> rect [ A.x "40", A.y (i (196 + k * 9)), A.width "100", A.height "3", A.rx "1.5", A.fill "#e6e0d6" ] []) [ 0, 1, 2, 3, 4 ]
            ++ List.map (\k -> circle [ A.cx (i (42 + k * 32)), A.cy "258", A.r "7", A.fill "#3b3f45" ] []) [ 0, 1, 2, 3 ]
        )


socGauge : Float -> Float -> Float -> Float -> Maybe Float -> BatteryState -> Svg msg
socGauge x y w h soc state =
    let
        s =
            Maybe.withDefault 0 soc

        fill =
            max 0 (min 100 s) / 100

        color =
            if s < 25 then
                "#e5673a"

            else if s < 50 then
                "#f0b429"

            else
                "#45c47a"
    in
    g []
        [ rect [ A.x (f x), A.y (f y), A.width (f w), A.height (f h), A.rx "5", A.fill "#1d2025" ] []
        , rect
            [ A.x (f (x + 2))
            , A.y (f (y + 2 + (h - 4) * (1 - fill)))
            , A.width (f (w - 4))
            , A.height (f ((h - 4) * fill))
            , A.rx "4"
            , A.fill color
            , A.class
                (if state == Charging then
                    "ef-charging"

                 else
                    ""
                )
            ]
            []
        ]


house : Float -> Float -> Float -> Svg msg
house x y w =
    let
        lit =
            min 1 (w / 600)
    in
    g [ translate x y, testid "ef-house" ]
        ([ ellipse [ A.cx "140", A.cy "214", A.rx "150", A.ry "10", A.fill "#000", A.opacity "0.07" ] []
         , path [ A.d "M10 92 L140 0 L270 92 Z", A.fill "url(#ef-roof)" ] []
         , rect [ A.x "34", A.y "86", A.width "212", A.height "124", A.fill "url(#ef-wall)" ] []
         , rect [ A.x "196", A.y "20", A.width "22", A.height "44", A.fill "#b55d3d" ] []
         ]
            ++ List.map
                (\( wx, wy ) ->
                    g []
                        [ rect [ A.x (i wx), A.y (i wy), A.width "46", A.height "40", A.rx "4", A.fill "#3a4250" ] []
                        , rect [ A.x (i wx), A.y (i wy), A.width "46", A.height "40", A.rx "4", A.fill "#ffd27a", A.opacity (f (0.15 + 0.85 * lit)), A.class "ef-window" ] []
                        , line [ A.x1 (i (wx + 23)), A.x2 (i (wx + 23)), A.y1 (i wy), A.y2 (i (wy + 40)), A.stroke "#f6efe4", A.strokeWidth "3" ] []
                        , line [ A.x1 (i wx), A.x2 (i (wx + 46)), A.y1 (i (wy + 20)), A.y2 (i (wy + 20)), A.stroke "#f6efe4", A.strokeWidth "3" ] []
                        ]
                )
                [ ( 60, 112 ), ( 178, 112 ) ]
            ++ [ rect [ A.x "122", A.y "140", A.width "36", A.height "70", A.rx "4", A.fill "#7b4f36" ] []
               , circle [ A.cx "150", A.cy "178", A.r "2.5", A.fill "#e6c27a" ] []
               ]
        )


ecoflowLogo : String -> List (Svg.Attribute msg) -> Svg msg
ecoflowLogo color attrs =
    Svg.svg (attrs ++ [ A.viewBox "0 0 117 13", A.color color ])
        (List.map (\d -> path [ A.d d, A.fill "currentColor" ] []) ecoflowPaths)


ecoflowDelta2 : Float -> Float -> Maybe Float -> BatteryState -> Svg msg
ecoflowDelta2 x y soc state =
    let
        r =
            30

        c =
            2 * pi * r

        fill =
            max 0 (min 100 (Maybe.withDefault 0 soc)) / 100
    in
    g [ translate x y, testid "ef-ecoflow" ]
        ([ rect [ A.x "8", A.y "12", A.width "250", A.height "170", A.rx "18", A.fill "#000", A.opacity "0.12" ] []
         , rect [ A.width "250", A.height "170", A.rx "18", A.fill "url(#ef-eco-body)" ] []
         , rect [ A.x "18", A.y "-10", A.width "70", A.height "18", A.rx "8", A.fill "#2b2e33" ] []
         , rect [ A.x "162", A.y "-10", A.width "70", A.height "18", A.rx "8", A.fill "#2b2e33" ] []
         , rect [ A.x "14", A.y "14", A.width "222", A.height "142", A.rx "12", A.fill "#45494f" ] []
         , rect [ A.x "28", A.y "28", A.width "112", A.height "88", A.rx "10", A.fill "#111417" ] []
         , circle [ A.cx "84", A.cy "72", A.r (f r), A.fill "none", A.stroke "#2a3138", A.strokeWidth "7" ] []
         , circle
            [ A.cx "84"
            , A.cy "72"
            , A.r (f r)
            , A.fill "none"
            , A.stroke
                (if state == Discharging then
                    "#f0b429"

                 else
                    "#4fd1c5"
                )
            , A.strokeWidth "7"
            , A.strokeDasharray (f (c * fill) ++ " " ++ f c)
            , A.transform "rotate(-90 84 72)"
            , A.strokeLinecap "round"
            , A.class
                (if state == Charging then
                    "ef-charging"

                 else
                    ""
                )
            ]
            []
         , text_ [ A.x "84", A.y "78", A.textAnchor "middle", A.class "ef-eco-soc" ]
            [ text
                (case soc of
                    Just s ->
                        i (round s) ++ "%"

                    Nothing ->
                        "—"
                )
            ]
         ]
            ++ List.map (\k -> rect [ A.x (i (160 + k * 34)), A.y "36", A.width "24", A.height "30", A.rx "6", A.fill "#2d3136", A.stroke "#5b6168" ] []) [ 0, 1 ]
            ++ List.map (\k -> rect [ A.x (i (158 + k * 24)), A.y "82", A.width "16", A.height "8", A.rx "2", A.fill "#2d3136", A.stroke "#5b6168" ] []) [ 0, 1, 2 ]
            ++ [ ecoflowLogo "#f4f6f8" [ A.x "28", A.y "128", A.width "120", A.height "14" ]
               , text_ [ A.x "222", A.y "142", A.textAnchor "end", A.class "ef-eco-model" ] [ text "DELTA 2" ]
               ]
        )


srneController : Float -> Float -> Float -> Maybe String -> Svg msg
srneController x y pv alert =
    g
        ([ translate x y, testid "ef-srne" ]
            ++ (case alert of
                    Just _ ->
                        [ A.class "is-fault" ]

                    Nothing ->
                        []
               )
        )
        ([ rect [ A.x "6", A.y "10", A.width "160", A.height "200", A.rx "14", A.fill "#000", A.opacity "0.08" ] [] ]
            ++ List.map (\k -> rect [ A.x "-8", A.y (i (30 + k * 26)), A.width "176", A.height "10", A.rx "4", A.fill "#c3c8ce" ] []) [ 0, 1, 2, 3, 4, 5 ]
            ++ [ rect [ A.width "160", A.height "200", A.rx "14", A.fill "url(#ef-white)", A.stroke "#d9d4ca" ] []
               , Svg.image [ attribute "href" "/assets/brands/srne.png", A.x "30", A.y "18", A.width "100", A.height "33", A.preserveAspectRatio "xMidYMid meet" ] []
               , rect [ A.x "26", A.y "62", A.width "108", A.height "56", A.rx "7", A.fill "#13242c" ] []
               , text_ [ A.x "38", A.y "86", A.class "ef-lcd" ] [ text ("PV " ++ Fmt.watts pv) ]
               , case alert of
                    Just a ->
                        text_ [ A.x "38", A.y "106", A.class "ef-lcd ef-lcd-alert", testid "ef-srne-lcd-alert" ] [ text a ]

                    Nothing ->
                        text_ [ A.x "38", A.y "106", A.class "ef-lcd ef-lcd-dim" ] [ text "24V MPPT" ]
               ]
            ++ List.map
                (\k ->
                    let
                        red =
                            alert /= Nothing && k == 2
                    in
                    circle
                        ([ A.cx (i (56 + k * 24))
                         , A.cy "138"
                         , A.r "5"
                         , A.fill
                            (if red then
                                "#ef4444"

                             else
                                "#ece7de"
                            )
                         , A.stroke
                            (if red then
                                "#b91c1c"

                             else
                                "#d3ccbf"
                            )
                         ]
                            ++ (if red then
                                    [ A.class "ef-fault-led" ]

                                else
                                    []
                               )
                        )
                        []
                )
                [ 0, 1, 2 ]
            ++ List.map (\k -> circle [ A.cx (i (28 + k * 21)), A.cy "176", A.r "6", A.fill "#8d949c", A.stroke "#5c636b" ] []) [ 0, 1, 2, 3, 4, 5 ]
        )


network : Float -> Float -> Float -> Svg msg
network x y w =
    let
        on =
            w > FM.idleWatts
    in
    g [ translate x y, testid "ef-network" ]
        ([ rect [ A.x "38", A.y "36", A.width "6", A.height "56", A.fill "#9aa3ad" ] []
         , ellipse [ A.cx "41", A.cy "30", A.rx "38", A.ry "22", A.fill "url(#ef-white)", A.stroke "#d9d4ca", A.transform "rotate(-18 41 30)" ] []
         , rect [ A.x "70", A.y "60", A.width "6", A.height "30", A.rx "3", A.fill "#3b3f45", A.transform "rotate(-12 73 75)" ] []
         , rect [ A.x "116", A.y "60", A.width "6", A.height "30", A.rx "3", A.fill "#3b3f45", A.transform "rotate(12 119 75)" ] []
         , rect [ A.x "60", A.y "86", A.width "76", A.height "26", A.rx "8", A.fill "#2f3338" ] []
         ]
            ++ List.map
                (\k ->
                    circle
                        [ A.cx (i (78 + k * 14))
                        , A.cy "99"
                        , A.r "3"
                        , A.fill
                            (if on then
                                "#5ee08a"

                             else
                                "#5a626b"
                            )
                        , A.class
                            (if on then
                                "ef-blink"

                             else
                                ""
                            )
                        , A.style ("animation-delay: " ++ f (toFloat k * 0.3) ++ "s")
                        ]
                        []
                )
                [ 0, 1, 2 ]
        )


smartPlug : Float -> Float -> Bool -> Svg msg
smartPlug x y on =
    g
        [ translate (x - 26) (y - 26)
        , testid "ef-plug24"
        , attribute "data-on"
            (if on then
                "true"

             else
                "false"
            )
        ]
        [ rect
            [ A.width "52"
            , A.height "52"
            , A.rx "14"
            , A.fill "url(#ef-white)"
            , A.stroke
                (if on then
                    "#ee7203"

                 else
                    "#d9d4ca"
                )
            , A.strokeWidth "2"
            ]
            []
        , rect [ A.x "18", A.y "16", A.width "4", A.height "12", A.rx "2", A.fill "#6b7078" ] []
        , rect [ A.x "30", A.y "16", A.width "4", A.height "12", A.rx "2", A.fill "#6b7078" ] []
        , circle
            [ A.cx "26"
            , A.cy "38"
            , A.r "4"
            , A.fill
                (if on then
                    "#5ee08a"

                 else
                    "#a7adb5"
                )
            ]
            []
        ]


lg : String -> String -> String -> Svg msg
lg id a b =
    linearGradient [ A.id id, A.x1 "0", A.y1 "0", A.x2 "0", A.y2 "1" ]
        [ stop [ A.offset "0", A.stopColor a ] []
        , stop [ A.offset "1", A.stopColor b ] []
        ]


defs : Svg msg
defs =
    Svg.defs []
        [ linearGradient [ A.id "ef-sky", A.x1 "0", A.y1 "0", A.x2 "0", A.y2 "1" ]
            [ stop [ A.offset "0", A.class "ef-sky-top" ] [], stop [ A.offset "1", A.class "ef-sky-bottom" ] [] ]
        , radialGradient [ A.id "ef-sun-core" ]
            [ stop [ A.offset "0", A.stopColor "#fff3b0" ] [], stop [ A.offset "0.7", A.stopColor "#ffcf3f" ] [], stop [ A.offset "1", A.stopColor "#f5a623" ] [] ]
        , radialGradient [ A.id "ef-sun-halo" ]
            [ stop [ A.offset "0", A.stopColor "#ffd75e", A.stopOpacity "0.55" ] [], stop [ A.offset "1", A.stopColor "#ffd75e", A.stopOpacity "0" ] [] ]
        , linearGradient [ A.id "ef-panel", A.x1 "0", A.y1 "0", A.x2 "1", A.y2 "1" ]
            [ stop [ A.offset "0", A.stopColor "#2c5b8e" ] [], stop [ A.offset "1", A.stopColor "#173253" ] [] ]
        , linearGradient [ A.id "ef-glint", A.x1 "0", A.y1 "0", A.x2 "1", A.y2 "1" ]
            [ stop [ A.offset "0", A.stopColor "#fff", A.stopOpacity "0.9" ] [], stop [ A.offset "0.45", A.stopColor "#fff", A.stopOpacity "0" ] [] ]
        , lg "ef-white" "#ffffff" "#efebe4"
        , lg "ef-graphite" "#4a5059" "#31363d"
        , lg "ef-blue" "#3f6f9e" "#2b4f75"
        , lg "ef-blue-dark" "#2f5a85" "#1f3d5c"
        , lg "ef-eco-body" "#5d6168" "#3c4046"
        , lg "ef-roof" "#d9805d" "#b8603f"
        , lg "ef-wall" "#fbf7f0" "#eee6d8"
        , Svg.filter [ A.id "ef-shadow", A.x "-20%", A.y "-20%", A.width "140%", A.height "160%" ]
            [ Svg.node "feDropShadow" [ A.dx "0", A.dy "6", A.stdDeviation "8", A.class "ef-shadow-flood" ] [] ]
        ]


{-| How many packs the main bank has: "5 × 15S LiFePO4 · 100 Ah · parallel" → 5;
otherwise its capacity in 4.8 kWh packs; 4 when nothing is known. Kept in 1..8.
-}
mainPackCount : Maybe String -> Maybe Float -> Int
mainPackCount description capacityWh =
    let
        lead =
            description
                |> Maybe.map String.trimLeft
                |> Maybe.andThen
                    (\d ->
                        let
                            digits =
                                String.fromList (takeWhileDigit (String.toList d))

                            rest =
                                String.dropLeft (String.length digits) d |> String.trimLeft
                        in
                        if digits /= "" && (String.startsWith "×" rest || String.startsWith "x" rest) then
                            String.toInt digits

                        else
                            Nothing
                    )

        n =
            case lead of
                Just k ->
                    k

                Nothing ->
                    case capacityWh of
                        Just c ->
                            if c > 0 then
                                round (c / 4800)

                            else
                                4

                        Nothing ->
                            4
    in
    clamp 1 8
        (if n <= 0 then
            4

         else
            n
        )


takeWhileDigit : List Char -> List Char
takeWhileDigit cs =
    case cs of
        c :: more ->
            if Char.isDigit c then
                c :: takeWhileDigit more

            else
                []

        [] ->
            []


{-| Main bank: `packs` 15S 100 Ah packs in parallel (from the bank's config), one shared charge gauge.
-}
mainRack : Float -> Float -> Maybe Float -> BatteryState -> Int -> Float -> Svg msg
mainRack x y soc state packs packKwh =
    let
        gap =
            6

        -- Up to 5 packs keep their height; more get thinner so the rack ends above the ground.
        h =
            min 50 (toFloat (floor ((5 * 56 - gap) / toFloat packs)) - gap)

        bigH =
            toFloat packs * (h + gap) - gap

        kwh =
            (if packKwh == toFloat (round packKwh) then
                String.fromInt (round packKwh)

             else
                String.fromFloat (toFloat (round (packKwh * 10)) / 10)
            )
                ++ " kWh"
    in
    g [ translate x y, A.class ("ef-battery is-" ++ FM.stateName state), testid "ef-main-rack", Html.Attributes.attribute "data-packs" (String.fromInt packs) ]
        ([ rect [ A.x "6", A.y "10", A.width "180", A.height (f (bigH + 4)), A.rx "14", A.fill "#000", A.opacity "0.1" ] [] ]
            ++ List.map
                (\k ->
                    g [ translate 0 (toFloat k * (h + gap)), testid "ef-main-pack" ]
                        ([ rect [ A.width "180", A.height (f h), A.rx "10", A.fill "url(#ef-graphite)" ] []
                         , rect
                            [ A.x "12"
                            , A.y (f (min 12 (h / 4)))
                            , A.width "8"
                            , A.height "8"
                            , A.rx "4"
                            , A.fill
                                (if state == Idle then
                                    "#7d8691"

                                 else
                                    "#5ee08a"
                                )
                            , A.class "ef-led"
                            ]
                            []
                         , text_ [ A.x "28", A.y (f (min 21 (h / 2.4))), A.class "ef-pack-text" ] [ text "15S · 100 Ah" ]
                         ]
                            ++ (if h >= 44 then
                                    [ rect [ A.x "12", A.y "31", A.width "96", A.height "4", A.rx "2", A.fill "#4a515b" ] [] ]

                                else
                                    []
                               )
                            ++ (if h >= 40 then
                                    [ text_ [ A.x "12", A.y (f (min 46 (h - 4))), A.class "ef-pack-sub" ] [ text kwh ] ]

                                else
                                    []
                               )
                        )
                )
                (List.range 0 (packs - 1))
            ++ [ socGauge 140 8 26 (bigH - 16) soc state ]
        )


{-| 24V bank: four 12 V 100 Ah blocks as 2S2P plus one 24 V 100 Ah block, one gauge.
-}
bank24 : Float -> Float -> Maybe Float -> BatteryState -> Svg msg
bank24 x y soc state =
    let
        bw =
            66

        bh =
            52

        block12 bx by =
            g [ translate bx by, testid "ef-24v-block" ]
                [ rect [ A.x "10", A.y "-6", A.width "12", A.height "8", A.rx "2", A.fill "#d64541" ] []
                , rect [ A.x (f (bw - 22)), A.y "-6", A.width "12", A.height "8", A.rx "2", A.fill "#2b2e33" ] []
                , rect [ A.width (f bw), A.height (f bh), A.rx "8", A.fill "url(#ef-blue)" ] []
                , text_ [ A.x "10", A.y "24", A.class "ef-pack-text" ] [ text "12V" ]
                , text_ [ A.x "10", A.y "40", A.class "ef-pack-sub" ] [ text "100 Ah" ]
                ]
    in
    g [ translate x y, A.class ("ef-battery is-" ++ FM.stateName state), testid "ef-battery24" ]
        [ path [ A.d ("M" ++ f (bw - 16) ++ " 0 Q " ++ f (bw + 2) ++ " -14 " ++ f (bw + 16) ++ " 0"), A.stroke "#8d949c", A.strokeWidth "3", A.fill "none" ] []
        , path [ A.d ("M" ++ f (bw - 16) ++ " " ++ f (bh + 14) ++ " Q " ++ f (bw + 2) ++ " " ++ f bh ++ " " ++ f (bw + 16) ++ " " ++ f (bh + 14)), A.stroke "#8d949c", A.strokeWidth "3", A.fill "none" ] []
        , block12 0 0
        , block12 (bw + 6) 0
        , block12 0 (bh + 14)
        , block12 (bw + 6) (bh + 14)
        , g [ translate 0 (2 * (bh + 14) + 4), testid "ef-24v-block" ]
            [ rect [ A.x "10", A.y "-6", A.width "12", A.height "8", A.rx "2", A.fill "#d64541" ] []
            , rect [ A.x (f (2 * bw - 16)), A.y "-6", A.width "12", A.height "8", A.rx "2", A.fill "#2b2e33" ] []
            , rect [ A.width (f (2 * bw + 6)), A.height (f bh), A.rx "8", A.fill "url(#ef-blue-dark)" ] []
            , text_ [ A.x "10", A.y "24", A.class "ef-pack-text" ] [ text "24V" ]
            , text_ [ A.x "10", A.y "40", A.class "ef-pack-sub" ] [ text "100 Ah" ]
            ]
        , socGauge (2 * bw + 18) 0 26 (3 * bh + 32) soc state
        ]


{-| DELTA 2 Extra Battery, sits under the DELTA 2.
-}
ecoflowExtraBattery : Float -> Float -> Svg msg
ecoflowExtraBattery x y =
    g [ translate x y, testid "ef-eco-extra" ]
        [ rect [ A.x "8", A.y "8", A.width "250", A.height "64", A.rx "14", A.fill "#000", A.opacity "0.1" ] []
        , rect [ A.width "250", A.height "64", A.rx "14", A.fill "url(#ef-eco-body)" ] []
        , rect [ A.x "12", A.y "10", A.width "226", A.height "44", A.rx "10", A.fill "#45494f" ] []
        , ecoflowLogo "#e6e9ec" [ A.x "24", A.y "22", A.width "92", A.height "11" ]
        , text_ [ A.x "24", A.y "48", A.class "ef-eco-model" ] [ text "EXTRA BATTERY" ]
        , rect [ A.x "200", A.y "20", A.width "24", A.height "22", A.rx "5", A.fill "#2d3136", A.stroke "#5b6168" ] []
        ]


ecoflowPaths : List String
ecoflowPaths =
    [ "M14.0043 2.07752H0V0H14.0043V2.07752ZM13.9842 7.27358H0V5.19151H13.9842V7.27358ZM13.9842 10.3895V12.4664H0V10.3882L13.9842 10.3895Z"
    , "M29.0852 2.09506L24.0934 2.10482C20.7522 2.09961 19.182 3.47638 19.182 6.23382C19.182 8.99126 20.7509 10.3739 24.085 10.3739H31.0843V12.4442L24.0921 12.4553C19.4316 12.4627 17.1013 10.3958 17.1013 6.25464C17.1013 2.11349 19.4154 0.0372788 24.0436 0.026001H31.0843V2.09961L29.0852 2.09506Z"
    , "M41.1417 0.026001C45.8351 0.026001 48.1822 2.09528 48.183 6.23382C48.1839 10.3724 45.8519 12.4462 41.187 12.4553C36.5256 12.4627 34.1951 10.3958 34.1956 6.25464C34.196 2.11349 36.5114 0.0372788 41.1417 0.026001ZM46.0829 6.23252C46.0829 3.47508 44.5192 2.09831 41.1903 2.10352C37.8497 2.09831 36.3054 3.47508 36.3054 6.23252C36.3054 8.98996 37.8477 10.3726 41.1818 10.3726C44.516 10.3726 46.0829 8.99451 46.0829 6.23252Z"
    , "M114.597 0.0170395V10.3675H110.596V0.0222438V0.0170395H108.593V10.3688H104.593V0.00597765V0.00012207H102.593V12.4652H114.604C116.103 12.4652 116.597 11.6688 116.597 10.4027V0.0170395H114.597Z"
    , "M82.3973 10.374H71.8891C71.4939 10.374 71.115 10.2164 70.8356 9.93572C70.5562 9.65507 70.3992 9.27444 70.3992 8.87755V0.00402832H68.3982V9.43189C68.3991 10.2345 68.7173 11.004 69.2829 11.571C69.8485 12.138 70.6151 12.4561 71.4142 12.4555H82.3973V10.374Z"
    , "M92.4281 0.026001C97.1214 0.026001 99.4686 2.09528 99.4694 6.23382C99.4703 10.3724 97.1383 12.4462 92.4734 12.4553C87.812 12.4627 85.4815 10.3958 85.4819 6.25464C85.4824 2.11349 87.7977 0.0372788 92.4281 0.026001ZM97.3693 6.23252C97.3693 3.47508 95.8056 2.09831 92.4766 2.10352C89.136 2.09831 87.5917 3.47508 87.5917 6.23252C87.5917 8.98996 89.1341 10.3726 92.4682 10.3726C95.8023 10.3726 97.3693 8.99451 97.3693 6.23252Z"
    , "M65.301 0.026001H51.2974V2.09961H65.301V0.026001Z"
    , "M65.2835 7.2828H53.2964V9.86456V12.4444H51.2974V7.2828V5.20789H65.2835V7.2828Z"
    ]
