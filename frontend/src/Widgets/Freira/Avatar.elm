module Widgets.Freira.Avatar exposing (view)

{-| Freira's face (React freira/avatar/FreiraAvatar.tsx), drawn in SVG: same
root element, classes and states (`is-idle`, `is-listening`, `is-thinking`,
`is-speaking`, `is-paused`) so the CSS animations apply; the mouth opens with
the voice level while speaking. A simpler drawing than the original badge.
-}

import Html exposing (Html, div)
import Html.Attributes exposing (attribute, class, style)
import Svg exposing (Svg)
import Svg.Attributes as SA


view : { size : Int, state : String, level : Float, extraClass : String } -> Html msg
view o =
    let
        lvl =
            clamp 0 1 o.level

        compact =
            o.size < 72

        ( vb, ( cx, cy, r ) ) =
            if compact then
                ( "30 8 140 154", ( 100, 85, 70 ) )

            else
                ( "0 0 200 220", ( 100, 110, 100 ) )

        mouthOpen =
            if o.state == "speaking" then
                2 + lvl * 9

            else
                1.2

        ringScale =
            if o.state == "listening" then
                1 + lvl * 0.06

            else
                1

        n =
            String.fromFloat

        cls =
            String.trim
                ("freira-avatar is-"
                    ++ o.state
                    ++ (if compact then
                            " is-compact"

                        else
                            ""
                       )
                    ++ " "
                    ++ o.extraClass
                )
    in
    div
        [ class cls
        , attribute "data-testid" "freira-avatar"
        , attribute "data-state" o.state
        , attribute "data-mouth"
            (if o.state == "speaking" then
                String.fromInt (round (lvl * 4))

             else
                "0"
            )
        , style "width" (String.fromInt o.size ++ "px")
        , style "height" (String.fromFloat (toFloat o.size * 1.1) ++ "px")
        , style "--fa-level" (String.fromFloat (toFloat (round (lvl * 1000)) / 1000))
        , attribute "role" "img"
        , attribute "aria-label" ("Freira — " ++ o.state)
        ]
        [ Svg.svg [ SA.viewBox vb, SA.width "100%", SA.height "100%", attribute "data-blink" "0" ]
            [ Svg.defs []
                [ Svg.linearGradient [ SA.id "fa-bg", SA.x1 "0.15", SA.y1 "0.1", SA.x2 "0.85", SA.y2 "0.95" ]
                    [ Svg.stop [ SA.offset "0%", SA.stopColor "#f59e0b" ] []
                    , Svg.stop [ SA.offset "100%", SA.stopColor "#b45309" ] []
                    ]
                ]
            , Svg.circle [ SA.cx (n cx), SA.cy (n cy), SA.r (n r), SA.fill "url(#fa-bg)" ] []
            , Svg.g [ SA.class "fa-body" ]
                [ Svg.path [ SA.d "M40 220 Q44 160 100 152 Q156 160 160 220 Z", SA.fill "#7c2d12" ] []
                , Svg.path [ SA.d "M78 158 L100 196 L122 158 Z", SA.fill "#9a3412" ] []
                ]
            , Svg.g [ SA.class "fa-head" ]
                [ Svg.g [ SA.class "fa-head-anim" ]
                    [ Svg.rect [ SA.x "88", SA.y "128", SA.width "24", SA.height "26", SA.rx "6", SA.fill "#c98b62" ] []
                    , Svg.ellipse [ SA.cx "100", SA.cy "96", SA.rx "33", SA.ry "39", SA.fill "#e0a77d" ] []
                    , Svg.g [ SA.class "fa-hat" ]
                        [ Svg.ellipse [ SA.cx "100", SA.cy "64", SA.rx "52", SA.ry "9", SA.fill "#5b3a22" ] []
                        , Svg.path [ SA.d "M70 64 Q72 34 100 34 Q128 34 130 64 Z", SA.fill "#6b4428" ] []
                        ]
                    , Svg.g [ SA.class "fa-eyes" ]
                        [ Svg.g [ SA.class "fa-pupils" ]
                            [ Svg.circle [ SA.cx "88", SA.cy "92", SA.r "3.4", SA.fill "#1f2937" ] []
                            , Svg.circle [ SA.cx "112", SA.cy "92", SA.r "3.4", SA.fill "#1f2937" ] []
                            ]
                        ]
                    , Svg.g [ SA.class "fa-brows", SA.fill "#4b2e1a" ]
                        [ Svg.rect [ SA.class "fa-brow-r", SA.x "80", SA.y "82", SA.width "15", SA.height "3", SA.rx "1.5" ] []
                        , Svg.rect [ SA.class "fa-brow-l", SA.x "105", SA.y "82", SA.width "15", SA.height "3", SA.rx "1.5" ] []
                        ]
                    , Svg.path [ SA.d "M84 104 Q100 122 116 104 Q112 132 100 134 Q88 132 84 104 Z", SA.fill "#6b4428", SA.opacity "0.85" ] []
                    , Svg.g [ SA.class "fa-mouth" ]
                        [ Svg.ellipse [ SA.class "fa-mouth-inner", SA.cx "100", SA.cy "113", SA.rx "7", SA.ry (n mouthOpen), SA.fill "#2a0e0a" ] [] ]
                    , Svg.g [ SA.class "fa-headset" ] [ Svg.circle [ SA.class "fa-led", SA.cx "70", SA.cy "100", SA.r "1.6" ] [] ]
                    ]
                ]
            , ring cx cy r compact ringScale
            ]
        ]


ring : Float -> Float -> Float -> Bool -> Float -> Svg msg
ring cx cy r compact scale =
    let
        n =
            String.fromFloat
    in
    Svg.g []
        [ Svg.circle [ SA.cx (n cx), SA.cy (n cy), SA.r (n (r - 1)), SA.fill "none", SA.stroke "#fde68a", SA.strokeWidth (if compact then "3" else "2.5"), SA.opacity "0.85" ] []
        , Svg.circle
            [ SA.class "fa-ring"
            , SA.cx (n cx)
            , SA.cy (n cy)
            , SA.r (n (r - 1))
            , SA.fill "none"
            , SA.stroke "#4ade80"
            , SA.strokeWidth (if compact then "6" else "4")
            , SA.style ("transform: scale(" ++ n scale ++ "); transform-origin: " ++ n cx ++ "px " ++ n cy ++ "px")
            ]
            []
        , Svg.circle
            [ SA.class "fa-think-ring"
            , SA.cx (n cx)
            , SA.cy (n cy)
            , SA.r (n (r - 1))
            , SA.fill "none"
            , SA.stroke "#93c5fd"
            , SA.strokeWidth (if compact then "6" else "3.5")
            , SA.strokeDasharray (if compact then "18 14" else "26 18")
            , SA.strokeLinecap "round"
            , SA.style ("transform-origin: " ++ n cx ++ "px " ++ n cy ++ "px")
            ]
            []
        ]
