module Pages.Central.Scene exposing (view)

{-| Immersive energy scene: the photoreal property as a backdrop with values
floating on it and animated neon flow wires (port of ImmersiveScene.tsx).
Coordinates are in the image space (1672×941).
-}

import Api exposing (Readings)
import Html exposing (Html, b, button, div, i, span, text)
import Html.Attributes exposing (class, style)
import Html.Events exposing (onClick)
import Pages.Central.Derive as Derive exposing (Snapshot)
import Shared exposing (testid)
import Svg exposing (Svg, g, path, svg)
import Svg.Attributes as SA
import Ui.CentralFmt exposing (jsNum, maybeOr, rnd, toFixed)


vw : Float
vw =
    1672


vh : Float
vh =
    941


w : Maybe Float -> String
w v =
    case v of
        Nothing ->
            "—"

        Just x ->
            if abs x >= 1000 then
                toFixed 1 (x / 1000) ++ " kW"

            else
                rnd x ++ " W"


pct : Maybe Float -> String
pct v =
    v |> Maybe.map (\x -> rnd x ++ "%") |> Maybe.withDefault "—"


wire : String -> String -> Bool -> Svg msg
wire d color active =
    g []
        [ path [ SA.d d, SA.class "flow flow-base", SA.stroke color, SA.strokeWidth "9" ] []
        , path
            [ SA.d d
            , SA.class
                (if active then
                    "flow flow-dash"

                 else
                    "flow "
                )
            , SA.stroke color
            , SA.strokeWidth "5"
            , style "opacity"
                (if active then
                    "1"

                 else
                    "0.4"
                )
            ]
            []
        ]


label : Float -> Float -> String -> List (Html msg) -> Html msg
label x y align children =
    div
        [ class "scene-label"
        , style "left" (jsNum (x / vw * 100) ++ "%")
        , style "top" (jsNum (y / vh * 100) ++ "%")
        , style "transform"
            (case align of
                "center" ->
                    "translate(-50%,-50%)"

                "right" ->
                    "translate(-100%,-50%)"

                _ ->
                    "translate(0,-50%)"
            )
        , style "text-align" align
        ]
        children


view : { snapshot : Snapshot, readings : Readings, live : Bool, onLock : msg, onUnlock : msg } -> Html msg
view { snapshot, readings, live, onLock, onUnlock } =
    let
        s =
            snapshot

        n =
            Derive.num readings

        battV =
            n s.primaryId "battery_voltage"

        battP =
            n s.primaryId "battery_power"
                |> maybeOr (Just (Maybe.withDefault 0 (n s.primaryId "battery_charge_power") - Maybe.withDefault 0 (n s.primaryId "battery_discharge_power")))

        battA =
            case ( battV, battP ) of
                ( Just bv, Just bp ) ->
                    if bv /= 0 then
                        Just (bp / bv)

                    else
                        Nothing

                _ ->
                    Nothing

        waterTemp =
            n s.qualityId "water_temperature" |> maybeOr (n s.tankId "water_temperature")

        solarOn =
            Maybe.withDefault 0 s.solarW > 5

        loadOn =
            Maybe.withDefault 0 s.consumptionW > 5

        lockColor =
            if s.carLocked == Just False then
                "#f0a742"

            else
                "#34d399"
    in
    div [ class "scene-wrap", testid "immersive-scene" ]
        [ div [ class "scene", style "background-image" "url(/assets/scene-wide.jpg)" ]
            ([ svg [ SA.class "scene-svg", SA.viewBox ("0 0 " ++ jsNum vw ++ " " ++ jsNum vh), SA.preserveAspectRatio "none" ]
                [ wire "M 250 190 H 520 V 320" "#f5c518" solarOn
                , wire "M 235 350 H 505" "#34d399" True
                , wire "M 560 400 H 780 V 300 H 980 V 205 H 1120" "#ef4444" loadOn
                , wire "M 1050 470 H 1250 V 560 H 1360" "#3b82f6" True
                , wire "M 720 700 H 470 V 560" "#38bdf8" True
                , wire "M 560 640 V 520 H 540" "#38bdf8" True
                ]
             , label 70
                60
                "left"
                [ div [ class "sl-brand" ] [ text "☀ Nun-solar" ]
                , div
                    [ class "sl-status"
                    , style "color"
                        (if live then
                            "#34d399"

                         else
                            "#ef6a5f"
                        )
                    ]
                    [ text
                        ("● "
                            ++ (if live then
                                    "live"

                                else
                                    "offline"
                               )
                        )
                    ]
                ]
             , div [ class "scene-icons" ]
                [ span [ style "cursor" "pointer" ] [ text "⚙" ]
                , span [] [ text "📊" ]
                , span [] [ text "🔔" ]
                ]
             , label 175
                200
                "left"
                [ div [ class "sl-k" ] [ text "🔆 SOLAR" ]
                , div [ class "sl-v", style "color" "#f5c518" ] [ text (w s.solarW) ]
                ]
             , label 175
                360
                "left"
                [ div [ class "sl-k" ] [ text "🔋 BATTERY" ]
                , div [ class "sl-v", style "color" "#34d399" ] [ text (pct s.batterySoc) ]
                , div [ class "sl-rows" ]
                    [ div [] [ span [] [ text "Voltage" ], b [] [ text (battV |> Maybe.map (\v -> toFixed 1 v ++ " V") |> Maybe.withDefault "-") ] ]
                    , div [] [ span [] [ text "Current" ], b [] [ text (battA |> Maybe.map (\a -> rnd a ++ " A") |> Maybe.withDefault "-") ] ]
                    , div [] [ span [] [ text "Power" ], b [] [ text (battP |> Maybe.map (\p -> rnd p ++ " W") |> Maybe.withDefault "-") ] ]
                    ]
                ]
             , label 1150
                205
                "left"
                [ div [ class "sl-k" ] [ text "🏠 CONSUMPTION" ]
                , div [ class "sl-v", style "color" "#ef4444" ] [ text (w s.consumptionW) ]
                ]
             , label 175
                835
                "left"
                [ div [ class "sl-k" ] [ text "💧 CISTERN" ]
                , div [ class "sl-v2", style "color" "#38bdf8" ] [ text (pct s.tankPct) ]
                ]
             , label 520
                835
                "left"
                [ div [ class "sl-k" ] [ text "⚗️ LAKE pH" ]
                , div [ class "sl-v2", style "color" "#bca7ff" ] [ text (s.ph |> Maybe.map (toFixed 1) |> Maybe.withDefault "—") ]
                ]
             , label 820
                835
                "left"
                [ div [ class "sl-k" ] [ text "🌡 WATER TEMP" ]
                , div [ class "sl-v2", style "color" "#f5786a" ] [ text (waterTemp |> Maybe.map (\t -> rnd t ++ " °C") |> Maybe.withDefault "—") ]
                ]
             ]
                ++ (case s.carId of
                        Just _ ->
                            [ div [ class "scene-veh" ]
                                [ div [ class "veh-head" ]
                                    [ span [] [ text ("🚗 " ++ Maybe.withDefault "Vehicle" s.carName) ]
                                    , span [ class "veh-status", style "color" lockColor ]
                                        [ text
                                            ("● "
                                                ++ (case s.carLocked of
                                                        Just True ->
                                                            "Locked"

                                                        Just False ->
                                                            "Unlocked"

                                                        Nothing ->
                                                            "live"
                                                   )
                                            )
                                        ]
                                    ]
                                , div [ class "veh-stats" ]
                                    [ div [] [ span [] [ text "🔋" ], b [ style "color" "#bca7ff" ] [ text (pct s.carSoc) ], i [] [ text "battery" ] ]
                                    , div [] [ span [] [ text "🛣" ], b [] [ text (s.carRange |> Maybe.map (\r -> rnd r ++ " km") |> Maybe.withDefault "—") ], i [] [ text "range" ] ]
                                    , div [] [ span [] [ text "⛽" ], b [] [ text (pct s.carFuel) ], i [] [ text "fuel" ] ]
                                    ]
                                , div [ class "veh-btns" ]
                                    [ button [ class "dm-btn dm-btn-primary", onClick onLock ] [ text "🔒 Lock" ]
                                    , button [ class "dm-btn", onClick onUnlock ] [ text "🔓 Unlock" ]
                                    ]
                                ]
                            ]

                        Nothing ->
                            []
                   )
            )
        ]
