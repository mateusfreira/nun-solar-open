module Pages.Rules.Card exposing (css, flowIcon, view)

{-| A rule as a read-only WHEN → DO flow card (conditions and actions as chips).
-}

import Json.Encode as E
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (attribute, class, style, title)
import Html.Events exposing (onClick)
import Pages.Rules.Ac as Ac
import Pages.Rules.Types as T exposing (Action, Cond(..), Rule)
import Shared exposing (testid)
import Svg
import Svg.Attributes as SA
import TimeFmt
import Time
import Ui.RulesMetrics as M


type alias Device a =
    { a | id : String, name : String }


css : List ( String, String ) -> List (Html.Attribute msg)
css =
    List.map (\( k, v ) -> style k v)


flowIcon : String -> Html msg
flowIcon kind =
    let
        base stroke extra =
            Svg.svg
                ([ SA.width "22", SA.height "22", SA.viewBox "0 0 24 24", SA.fill "none", SA.strokeWidth "1.8", SA.strokeLinecap "round", SA.strokeLinejoin "round", SA.stroke stroke ] ++ extra)

        cur =
            base "currentColor" []
    in
    case kind of
        "solar" ->
            cur [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "4", SA.fill "currentColor", SA.opacity ".25" ] [], Svg.path [ SA.d "M12 2v3M12 19v3M2 12h3M19 12h3M4.9 4.9l2.1 2.1M17 17l2.1 2.1M4.9 19.1l2.1-2.1M17 7l2.1-2.1" ] [] ]

        "battery" ->
            batteryIcon cur

        "ecoflow" ->
            batteryIcon cur

        "grid" ->
            boltIcon base

        "generator" ->
            boltIcon base

        "switch" ->
            cur [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9" ] [], Svg.line [ SA.x1 "12", SA.y1 "5", SA.x2 "12", SA.y2 "12", SA.strokeWidth "2.5" ] [] ]

        "temperature" ->
            cur [ Svg.path [ SA.d "M9 3a3 3 0 016 0v10a3 3 0 01-6 0z" ] [], Svg.circle [ SA.cx "12", SA.cy "18", SA.r "2.5", SA.fill "currentColor", SA.opacity ".4" ] [] ]

        "weather" ->
            cur [ Svg.path [ SA.d "M6 14a4 4 0 1 1 1.4-7.77A5 5 0 0 1 17 9a3 3 0 0 1 0 6H6z" ] [], Svg.line [ SA.x1 "8", SA.y1 "19", SA.x2 "8", SA.y2 "22" ] [], Svg.line [ SA.x1 "12", SA.y1 "20", SA.x2 "12", SA.y2 "23" ] [], Svg.line [ SA.x1 "16", SA.y1 "19", SA.x2 "16", SA.y2 "22" ] [] ]

        "time" ->
            cur [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9" ] [], Svg.polyline [ SA.points "12,6 12,12 16,14" ] [] ]

        "change" ->
            cur [ Svg.polyline [ SA.points "3,17 9,11 13,15 21,7" ] [], Svg.polyline [ SA.points "15,7 21,7 21,13" ] [] ]

        "log" ->
            cur [ Svg.rect [ SA.x "4", SA.y "2", SA.width "16", SA.height "20", SA.rx "2" ] [], Svg.path [ SA.d "M8 7h8M8 11h8M8 15h5" ] [] ]

        "webhook" ->
            cur [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9" ] [], Svg.ellipse [ SA.cx "12", SA.cy "12", SA.rx "4", SA.ry "9" ] [], Svg.path [ SA.d "M3 12h18" ] [] ]

        "telegram" ->
            cur [ Svg.path [ SA.d "M22 2L11 13" ] [], Svg.path [ SA.d "M22 2L15 22l-4-9-9-4z" ] [] ]

        "on" ->
            base "#22c55e" [] [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9", SA.fill "#22c55e", SA.opacity ".12" ] [], Svg.line [ SA.x1 "12", SA.y1 "5", SA.x2 "12", SA.y2 "12", SA.strokeWidth "2.5" ] [] ]

        "off" ->
            base "#ef4444" [] [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9", SA.fill "#ef4444", SA.opacity ".08" ] [], Svg.line [ SA.x1 "12", SA.y1 "5", SA.x2 "12", SA.y2 "12", SA.strokeWidth "2.5" ] [] ]

        "failure" ->
            base "#ef4444" [] [ Svg.path [ SA.d "M12 3L2 20h20L12 3z", SA.fill "#ef4444", SA.opacity ".12" ] [], Svg.line [ SA.x1 "12", SA.y1 "9", SA.x2 "12", SA.y2 "14", SA.strokeWidth "2.2" ] [], Svg.circle [ SA.cx "12", SA.cy "17", SA.r "1", SA.fill "#ef4444" ] [] ]

        _ ->
            cur [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9" ] [] ]


batteryIcon : (List (Svg.Svg msg) -> Html msg) -> Html msg
batteryIcon cur =
    cur [ Svg.rect [ SA.x "2", SA.y "7", SA.width "17", SA.height "10", SA.rx "2" ] [], Svg.path [ SA.d "M19 10h2a1 1 0 011 1v2a1 1 0 01-1 1h-2" ] [], Svg.rect [ SA.x "5", SA.y "10", SA.width "5", SA.height "4", SA.rx ".5", SA.fill "currentColor", SA.opacity ".3" ] [] ]


boltIcon : (String -> List (Svg.Attribute msg) -> List (Svg.Svg msg) -> Html msg) -> Html msg
boltIcon base =
    base "none" [ SA.fill "currentColor" ] [ Svg.path [ SA.d "M13 2L4.5 13H11l-1.5 9L19.5 11H13l1-9z" ] [] ]


chipBase : List ( String, String )
chipBase =
    [ ( "display", "inline-flex" )
    , ( "align-items", "flex-start" )
    , ( "gap", "10px" )
    , ( "padding", "10px 14px" )
    , ( "border-radius", "10px" )
    , ( "border-left", "3px solid" )
    , ( "background", "rgba(30,41,59,0.8)" )
    , ( "min-width", "140px" )
    ]


chip : List (Html.Attribute msg) -> List ( String, String ) -> String -> Html msg -> String -> List (Html msg) -> String -> Html msg
chip attrs extra iconColor icon titleColor titleContent sub =
    div (attrs ++ css (chipBase ++ extra))
        [ span (css [ ( "color", iconColor ), ( "flex-shrink", "0" ), ( "margin-top", "1px" ) ]) [ icon ]
        , div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "2px" ) ])
            [ span (css [ ( "font-size", "14px" ), ( "font-weight", "600" ), ( "color", titleColor ) ]) titleContent
            , span (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ) ]) [ text sub ]
            ]
        ]


nameOf : List (Device a) -> String -> String
nameOf devices id =
    devices |> List.filter (\d -> d.id == id) |> List.head |> Maybe.map .name |> Maybe.withDefault (String.left 8 id)


opLabel : String -> String
opLabel o =
    if o == "==" then
        "="

    else
        o


conditionChip : List (Device a) -> Cond -> Html msg
conditionChip devices c =
    case c of
        Stale s ->
            chip [] [ ( "border-color", "#ef4444" ), ( "background", "rgba(239,68,68,0.06)" ) ]
                "#ef4444"
                (flowIcon "off")
                "#e2e8f0"
                [ text ("No data > " ++ String.fromInt s.staleMinutes ++ " min") ]
                (nameOf devices s.deviceId ++ (s.metricName |> Maybe.map (\m -> " · " ++ m) |> Maybe.withDefault ""))

        Change ch ->
            chip [ testid "rule-row-change-chip" ]
                [ ( "border-color", "#eab308" ), ( "background", "rgba(234,179,8,0.06)" ) ]
                "#eab308"
                (flowIcon "change")
                "#e2e8f0"
                [ text
                    (M.shortLabel ch.metricName
                        ++ " "
                        ++ T.directionLabel ch.direction
                        ++ (case ch.minDelta of
                                Just d ->
                                    if d /= 0 then
                                        " by ≥ " ++ String.fromFloat d

                                    else
                                        ""

                                Nothing ->
                                    ""
                           )
                    )
                ]
                (nameOf devices ch.deviceId)

        Time t ->
            chip [] [ ( "border-color", "#64748b" ) ] "#64748b" (flowIcon "time") "#e2e8f0" [ text (t.after ++ " – " ++ t.before) ] "Time Window"

        Single s ->
            let
                cat =
                    M.category s.metricName

                color =
                    M.categoryColor cat

                unit =
                    M.metricUnit s.metricName
            in
            div (css (chipBase ++ [ ( "border-color", color ) ]))
                [ span (css [ ( "color", color ), ( "flex-shrink", "0" ), ( "margin-top", "1px" ) ]) [ flowIcon cat ]
                , div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "2px" ), ( "flex", "1" ) ])
                    [ span (css [ ( "font-size", "14px" ), ( "font-weight", "600" ), ( "color", "#e2e8f0" ) ])
                        [ text
                            (M.shortLabel s.metricName
                                ++ " "
                                ++ opLabel s.operator
                                ++ " "
                                ++ String.fromFloat s.value
                                ++ (if unit /= "" then
                                        " " ++ unit

                                    else
                                        ""
                                   )
                            )
                        ]
                    , span (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ) ]) [ text (nameOf devices s.deviceId) ]
                    , thresholdBar s.operator s.value (M.metricMax s.metricName) color
                    ]
                ]

        Compound _ ->
            text ""


pct : Float -> String
pct p =
    String.fromFloat p ++ "%"


thresholdBar : String -> Float -> Float -> String -> Html msg
thresholdBar operator value maxValue color =
    let
        p =
            Basics.min (Basics.max (value / maxValue * 100) 0) 100

        isGt =
            operator == ">" || operator == ">="

        isLt =
            operator == "<" || operator == "<="
    in
    div (css [ ( "position", "relative" ), ( "height", "4px" ), ( "background", "rgba(255,255,255,0.08)" ), ( "border-radius", "2px" ), ( "margin-top", "8px" ), ( "width", "100%" ) ])
        [ div
            (css
                [ ( "position", "absolute" )
                , ( "height", "100%" )
                , ( "border-radius", "2px" )
                , ( "opacity", "0.4" )
                , ( "background", color )
                , ( "left"
                  , if isGt then
                        pct p

                    else
                        "0"
                  )
                , ( "right"
                  , if isLt then
                        pct (100 - p)

                    else if isGt then
                        "0"

                    else
                        pct (100 - p)
                  )
                ]
            )
            []
        , div (css [ ( "position", "absolute" ), ( "left", pct p ), ( "top", "-2px" ), ( "width", "2px" ), ( "height", "8px" ), ( "background", color ), ( "border-radius", "1px" ), ( "transform", "translateX(-1px)" ) ]) []
        ]


actionChip : List (Device a) -> Action -> Html msg
actionChip devices a =
    case a.kind of
        "tcl_set_state" ->
            let
                s =
                    Ac.fromPayload a.payload

                color =
                    if s.power then
                        "#38bdf8"

                    else
                        "#ef4444"
            in
            div
                (testid "rule-ac-chip"
                    :: css
                        (chipBase
                            ++ [ ( "border-color", color )
                               , ( "background"
                                 , if s.power then
                                        "rgba(56,189,248,0.06)"

                                   else
                                        "rgba(239,68,68,0.06)"
                                 )
                               ]
                        )
                )
                [ span (css [ ( "flex-shrink", "0" ), ( "margin-top", "1px" ), ( "font-size", "18px" ) ]) [ text "❄️" ]
                , div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "2px" ) ])
                    [ span (css [ ( "font-size", "14px" ), ( "font-weight", "600" ), ( "color", color ) ]) [ text ("AC " ++ Ac.summary s) ]
                    , span (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ) ])
                        [ text
                            (case a.targetDeviceId of
                                Just t ->
                                    if t == "" then
                                        ""

                                    else
                                        nameOf devices t

                                Nothing ->
                                    ""
                            )
                        ]
                    ]
                ]

        "tuya_set_state" ->
            let
                isOn =
                    T.payloadBool "value" a

                color =
                    if isOn then
                        "#22c55e"

                    else
                        "#ef4444"
            in
            div
                (css
                    (chipBase
                        ++ [ ( "border-color", color )
                           , ( "background"
                             , if isOn then
                                    "rgba(34,197,94,0.06)"

                               else
                                    "rgba(239,68,68,0.06)"
                             )
                           ]
                    )
                )
                [ span (css [ ( "flex-shrink", "0" ), ( "margin-top", "1px" ) ])
                    [ flowIcon
                        (if isOn then
                            "on"

                         else
                            "off"
                        )
                    ]
                , div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "2px" ) ])
                    [ span (css [ ( "font-size", "14px" ), ( "font-weight", "600" ), ( "color", color ) ])
                        [ text
                            ("Turn "
                                ++ (if isOn then
                                        "ON"

                                    else
                                        "OFF"
                                   )
                            )
                        ]
                    , span (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ) ])
                        [ text
                            (case a.targetDeviceId of
                                Just t ->
                                    if t == "" then
                                        ""

                                    else
                                        nameOf devices t

                                Nothing ->
                                    ""
                            )
                        ]
                    ]
                ]

        "log_event" ->
            chip [] [ ( "border-color", "var(--text-secondary)" ), ( "background", "rgba(148,163,184,0.06)" ) ] "var(--text-secondary)" (flowIcon "log") "#e2e8f0" [ text "Log Event" ] (orDefault "event" (T.payloadString "message" a))

        "webhook" ->
            chip [] [ ( "border-color", "#8b5cf6" ), ( "background", "rgba(139,92,246,0.06)" ) ] "#8b5cf6" (flowIcon "webhook") "#e2e8f0" [ text "Webhook" ] (orDefault "..." (T.payloadString "url" a))

        "telegram_message" ->
            chip [] [ ( "border-color", "#0088cc" ), ( "background", "rgba(0,136,204,0.06)" ) ]
                "#0088cc"
                (flowIcon "telegram")
                "#e2e8f0"
                [ text
                    ("Telegram"
                        ++ (if T.payloadString "photoDeviceId" a /= "" then
                                " 📷"

                            else
                                ""
                           )
                    )
                ]
                (orDefault "..." (T.payloadString "message" a))

        "bambu_command" ->
            plainChip a.kind

        _ ->
            case ( a.kind, a.config ) of
                ( "ecoflow_set_quota", Just c ) ->
                    let
                        preset =
                            T.ecoPresetFor c.operateType

                        paramVal =
                            c.params
                                |> List.filter (\( k, _ ) -> Just k == Maybe.map .paramKey preset)
                                |> List.head
                                |> Maybe.map (\( _, v ) -> valueText v)
                                |> Maybe.withDefault "?"

                        deviceName =
                            if c.deviceId /= "" then
                                nameOf devices c.deviceId

                            else
                                "EcoFlow"
                    in
                    chip [] [ ( "border-color", "#06b6d4" ), ( "background", "rgba(6,182,212,0.06)" ) ]
                        "#06b6d4"
                        (flowIcon "ecoflow")
                        "#e2e8f0"
                        [ text ((preset |> Maybe.map .label |> Maybe.withDefault c.operateType) ++ " = " ++ paramVal) ]
                        deviceName

                _ ->
                    plainChip a.kind


valueText : E.Value -> String
valueText =
    T.jsString


plainChip : String -> Html msg
plainChip kind =
    div (css (chipBase ++ [ ( "border-color", "var(--text-secondary)" ) ]))
        [ span (css [ ( "font-size", "14px" ), ( "font-weight", "600" ), ( "color", "#e2e8f0" ) ]) [ text kind ] ]


orDefault : String -> String -> String
orDefault d s =
    if s == "" then
        d

    else
        s


actionWithFallback : List (Device a) -> Action -> Html msg
actionWithFallback devices a =
    let
        fb =
            T.fallbacks a
    in
    div (css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "4px" ) ])
        (actionChip devices a
            :: (if List.isEmpty fb then
                    []

                else
                    [ div (testid "rule-row-fallback" :: css [ ( "margin-left", "14px" ), ( "padding-left", "8px" ), ( "border-left", "2px solid #ef4444" ), ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "4px" ) ])
                        [ span (css [ ( "font-size", "10px" ), ( "font-weight", "700" ), ( "color", "#ef4444" ), ( "letter-spacing", "1px" ) ]) [ text "ON FAILURE →" ]
                        , div (css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "gap", "6px" ) ]) (List.map (actionChip devices) fb)
                        ]
                    ]
               )
        )


sectionLabel : String -> Html msg
sectionLabel s =
    span (css [ ( "font-size", "10px" ), ( "font-weight", "700" ), ( "color", "#64748b" ), ( "letter-spacing", "1.5px" ), ( "text-transform", "uppercase" ) ]) [ text s ]


view :
    { devices : List (Device a), zone : Time.Zone, onToggle : msg, onEdit : msg, onDelete : msg, onTest : msg }
    -> Rule
    -> Html msg
view cfg rule =
    let
        ( conditions, logic ) =
            T.flatten rule.condition

        boolStr b =
            if b then
                "true"

            else
                "false"
    in
    div
        ([ testid "rule-row"
         , class "rl-card"
         , attribute "data-rule-id" rule.id
         , attribute "data-rule-name" rule.name
         , attribute "data-rule-enabled" (boolStr rule.enabled)
         ]
            ++ css
                [ ( "background", "rgba(15,23,42,0.6)" )
                , ( "border"
                  , "1px solid "
                        ++ (if rule.enabled then
                                "rgba(34,197,94,0.25)"

                            else
                                "rgba(148,163,184,0.12)"
                           )
                  )
                , ( "border-radius", "12px" )
                , ( "padding", "16px 20px" )
                , ( "opacity"
                  , if rule.enabled then
                        "1"

                    else
                        "0.5"
                  )
                , ( "transition", "all 0.3s" )
                ]
        )
        [ div (class "rl-head" :: css [ ( "display", "flex" ), ( "justify-content", "space-between" ), ( "align-items", "center" ), ( "margin-bottom", "14px" ) ])
            [ div []
                (span (testid "rule-row-name" :: css [ ( "font-size", "15px" ), ( "font-weight", "600" ), ( "color", "#e2e8f0" ) ]) [ text rule.name ]
                    :: (case rule.description of
                            Just d ->
                                [ div (css [ ( "font-size", "12px" ), ( "color", "var(--text-secondary)" ), ( "margin-top", "2px" ) ]) [ text d ] ]

                            Nothing ->
                                []
                       )
                )
            , button
                [ class
                    ("toggle"
                        ++ (if rule.enabled then
                                " on"

                            else
                                " "
                           )
                    )
                , onClick cfg.onToggle
                ]
                []
            ]
        , div (class "rl-flow" :: css [ ( "display", "flex" ), ( "align-items", "stretch" ), ( "gap", "16px" ), ( "flex-wrap", "wrap" ), ( "margin", "8px 0" ) ])
            [ div (class "rl-when" :: css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "6px" ), ( "flex", "1 1 0" ), ( "min-width", "200px" ) ])
                [ sectionLabel "When"
                , div (css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "align-items", "center" ), ( "gap", "8px" ) ])
                    (conditions
                        |> List.indexedMap
                            (\i c ->
                                (if i > 0 then
                                    [ span (css [ ( "font-size", "11px" ), ( "font-weight", "700" ), ( "padding", "3px 10px" ), ( "border-radius", "4px" ), ( "background", "rgba(148,163,184,0.12)" ), ( "color", "var(--text-secondary)" ) ]) [ text logic ] ]

                                 else
                                    []
                                )
                                    ++ [ conditionChip cfg.devices c ]
                            )
                        |> List.concat
                    )
                ]
            , div (class "rl-arrow" :: css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "align-items", "center" ), ( "justify-content", "center" ), ( "gap", "2px" ), ( "padding", "18px 4px 0" ) ])
                [ span (css [ ( "font-size", "10px" ), ( "font-weight", "700" ), ( "color", "var(--border)" ), ( "letter-spacing", "1px" ) ]) [ text "THEN" ]
                , Svg.svg [ SA.width "44", SA.height "18", SA.viewBox "0 0 44 18", SA.fill "none" ]
                    [ Svg.path [ SA.d "M2 9h32", SA.stroke "var(--border)", SA.strokeWidth "2", SA.strokeDasharray "4 3" ] []
                    , Svg.path [ SA.d "M32 4l8 5-8 5", SA.stroke "var(--border)", SA.strokeWidth "2", SA.strokeLinecap "round", SA.strokeLinejoin "round" ] []
                    ]
                ]
            , div (class "rl-do" :: css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "6px" ), ( "flex", "1 1 0" ), ( "min-width", "160px" ) ])
                [ sectionLabel "Do"
                , div (css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "align-items", "center" ), ( "gap", "8px" ) ])
                    (List.map (actionWithFallback cfg.devices) rule.actions)
                ]
            ]
        , if List.isEmpty rule.onFailure then
            text ""

          else
            div (testid "rule-row-onfailure" :: css [ ( "display", "flex" ), ( "align-items", "center" ), ( "flex-wrap", "wrap" ), ( "gap", "10px" ), ( "margin-top", "6px" ), ( "padding", "8px 10px" ), ( "border", "1px solid rgba(239,68,68,0.35)" ), ( "border-radius", "8px" ), ( "background", "rgba(239,68,68,0.05)" ) ])
                [ span (css [ ( "color", "#ef4444" ), ( "display", "flex" ) ]) [ flowIcon "failure" ]
                , span (css [ ( "font-size", "10px" ), ( "font-weight", "700" ), ( "color", "#ef4444" ), ( "letter-spacing", "1.5px" ) ]) [ text "IF ANY STEP FAILS →" ]
                , div (css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "gap", "6px" ) ]) (List.map (actionChip cfg.devices) rule.onFailure)
                ]
        , div (class "rl-footer" :: css [ ( "display", "flex" ), ( "justify-content", "space-between" ), ( "align-items", "center" ), ( "flex-wrap", "wrap" ), ( "gap", "8px" ), ( "margin-top", "14px" ), ( "padding-top", "10px" ), ( "border-top", "1px solid rgba(148,163,184,0.08)" ), ( "font-size", "11px" ), ( "color", "#64748b" ) ])
            [ div (css [ ( "display", "flex" ), ( "gap", "16px" ), ( "flex-wrap", "wrap" ), ( "min-width", "0" ) ])
                ([ span [] [ text ("Cooldown: " ++ T.cooldownLabel rule.cooldownMs) ]
                 , span [ testid "rule-row-failure-policy", title "What happens when a step fails" ]
                    [ text
                        ("On failure: "
                            ++ (if rule.onFailurePolicy == "continue" then
                                    "continue"

                                else
                                    "stop"
                               )
                        )
                    ]
                 , span [ testid "rule-row-retry", title "Retry delay after a failed run" ] [ text ("Retry: " ++ T.retryLabel rule.retryAfterMs) ]
                 ]
                    ++ (case rule.lastTriggered of
                            Just ts ->
                                if ts /= 0 then
                                    [ span [] [ text ("Last: " ++ TimeFmt.dateTime cfg.zone ts) ] ]

                                else
                                    []

                            Nothing ->
                                []
                       )
                )
            , div (class "rl-footer-actions" :: css [ ( "display", "flex" ), ( "gap", "6px" ) ])
                [ button [ class "dm-btn dm-btn-sm", testid ("rule-test-" ++ rule.id), onClick cfg.onTest, title "Force-trigger the rule's actions" ] [ text "Test" ]
                , button [ class "dm-btn dm-btn-sm", testid "rule-row-edit-btn", onClick cfg.onEdit ] [ text "Edit" ]
                , button [ class "dm-btn dm-btn-sm dm-btn-danger", testid "rule-row-delete-btn", onClick cfg.onDelete ] [ text "Delete" ]
                ]
            ]
        ]
