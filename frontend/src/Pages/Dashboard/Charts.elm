module Pages.Dashboard.Charts exposing
    ( Ctx
    , bubbleChart
    , bubbleLayout
    , dailyCalendar
    , effectiveDays
    , forecastChart
    , overviewChart
    , overviewLabel
    , ruleDialog
    , seriesMeta
    , shineChart
    , shineMetrics
    )

{-| The dashboard's chart cards: Shine Historical Data, Forecast & Weather,
Energy Overview (with "create a rule from the chart"), Device Power bubbles,
and the Daily Breakdown calendar they share.
-}

import Api exposing (Device, Readings)
import Dict
import Html exposing (Html, button, div, input, label, option, select, span, strong, text)
import Html.Attributes as HA exposing (class, style)
import Html.Events exposing (onClick, onInput, stopPropagationOn)
import Html.Keyed as Keyed
import Json.Decode as D
import Pages.Dashboard.Dates as Dates
import Pages.Dashboard.Devices as Dev
import Pages.Dashboard.Energy as Energy exposing (DailyEnergy, SocMarkKind(..), toFixed)
import Pages.Dashboard.Types exposing (Forecast, Msg(..), Overview, RuleDialog, Shine, rangeDays, ranges)
import Set
import Shared exposing (testid)
import Svg
import Svg.Attributes as SA
import Time
import TimeFmt
import Ui.DashboardChart as Chart


type alias Ctx =
    { width : Float
    , narrow : Bool
    , zone : Time.Zone
    , now : Int
    , price : Float
    , currency : String
    }


ifThen : Bool -> a -> a -> a
ifThen c a b =
    if c then
        a

    else
        b


chartHeight : Bool -> Float -> Float
chartHeight narrow desktop =
    if narrow then
        toFloat (round (desktop * 0.8))

    else
        desktop


effectiveDays : String -> String -> String -> Int
effectiveDays range from to =
    if range == "custom" then
        case ( Dates.dateToUtcMs from, Dates.dateToUtcMs to ) of
            ( Just a, Just b ) ->
                max 1 (round (toFloat (b - a) / 86400000) + 1)

            _ ->
                7

    else
        rangeDays range


{-| The range buttons. While the chosen range loads, its button says so. -}
timeSelector : String -> String -> Bool -> (String -> Msg) -> Html Msg
timeSelector prefix current busy toMsg =
    let
        btn r label =
            button
                ([ testid (prefix ++ "-" ++ r)
                 , class ("time-btn " ++ ifThen (current == r) "active" "" ++ ifThen (current == r && busy) " is-busy" "")
                 , onClick (toMsg r)
                 , HA.attribute "aria-pressed" (ifThen (current == r) "true" "false")
                 ]
                    ++ ifThen (current == r && busy) [ HA.attribute "aria-busy" "true" ] []
                )
                [ text label ]
    in
    div [ class "time-selector", testid prefix ]
        (List.map (\r -> btn r r) ranges ++ [ btn "custom" "Custom" ])


{-| Where a chart sits while its data changes:

  - first load: a skeleton of the chart's size (no jump when it arrives);
  - reload: the previous chart stays, dimmed, under a small "loading" note;
  - new data: the chart fades and sweeps in (re-created through its `key`);
  - failure: what was shown stays, with the reason and a "Try again".

-}
chartStage :
    { loading : Bool
    , loadingText : String
    , emptyText : String
    , error : Maybe String
    , retry : Msg
    , height : Float
    , key : String
    , isEmpty : Bool
    }
    -> Html Msg
    -> List (Html Msg)
chartStage o chart =
    let
        retryBtn =
            button [ class "ns-chart-retry", onClick o.retry, testid "chart-retry" ] [ text "Try again" ]

        errorNote e =
            div [ class "ns-chart-note is-error", HA.attribute "role" "alert", testid "chart-error" ]
                [ span [] [ text e ], retryBtn ]

        minH =
            style "min-height" (String.fromFloat o.height ++ "px")
    in
    if o.isEmpty then
        if o.loading then
            [ div [ class "ns-chart-skeleton", minH, HA.attribute "aria-busy" "true" ]
                [ div [ class "ns-chart-skeleton-bars" ] (List.repeat 12 (span [] []))
                , div [ class "loading ns-chart-skeleton-text" ] [ spinner, text o.loadingText ]
                ]
            ]

        else
            case o.error of
                Just e ->
                    [ div [ class "ns-chart-empty is-error", minH ] [ div [ class "loading", style "color" "var(--accent-load)" ] [ text e ], retryBtn ] ]

                Nothing ->
                    [ div [ class "ns-chart-empty", minH ] [ div [ class "loading" ] [ text o.emptyText ] ] ]

    else
        [ div
            [ class ("ns-chart-stage" ++ ifThen o.loading " is-loading" "")
            , HA.attribute "aria-busy" (ifThen o.loading "true" "false")
            ]
            ([ Keyed.node "div" [ class "ns-chart-keyed" ] [ ( o.key, div [ class "ns-chart-in" ] [ chart ] ) ] ]
                ++ ifThen o.loading [ div [ class "ns-chart-overlay" ] [ div [ class "loading ns-chart-pill" ] [ spinner, text o.loadingText ] ] ] []
            )
        ]
            ++ (case ( o.loading, o.error ) of
                    ( False, Just e ) ->
                        [ errorNote e ]

                    _ ->
                        []
               )


spinner : Html msg
spinner =
    span [ class "ns-spinner", HA.attribute "aria-hidden" "true" ] []


{-| Identifies a data set, so a chart is re-created (and animates) only when its data changes. -}
dataKey : List Int -> String
dataKey stamps =
    case ( stamps, List.reverse stamps ) of
        ( first :: _, last :: _ ) ->
            String.fromInt (List.length stamps) ++ ":" ++ String.fromInt first ++ ":" ++ String.fromInt last

        _ ->
            "empty"


customRange : Ctx -> List (Html.Attribute Msg) -> String -> String -> (Bool -> String -> Msg) -> Html Msg
customRange ctx attrs from to toMsg =
    div (class "custom-date-range" :: attrs)
        [ label []
            [ text "From:"
            , input
                ([ HA.type_ "date", HA.value from, onInput (toMsg True), class "date-input" ]
                    ++ ifThen (to /= "") [ HA.max to ] []
                )
                []
            ]
        , label []
            [ text "To:"
            , input
                ([ HA.type_ "date", HA.value to, onInput (toMsg False), class "date-input", HA.max (Dates.utcDate ctx.now) ]
                    ++ ifThen (from /= "") [ HA.min from ] []
                )
                []
            ]
        ]



-- DAILY CALENDAR


dailyCalendar : Ctx -> Bool -> Msg -> List DailyEnergy -> Html Msg
dailyCalendar ctx collapsed toggleMsg days =
    case days of
        [] ->
            text ""

        first :: _ ->
            let
                firstCol =
                    modBy 7 (Dates.weekday first.date + 6)

                cells =
                    List.repeat firstCol Nothing ++ List.map Just days

                padded =
                    cells ++ List.repeat (modBy 7 (7 - modBy 7 (List.length cells))) Nothing

                rows =
                    chunk 7 padded

                maxKwh =
                    List.foldl (\d m -> max d.pvKwh m) 1 days

                hasPrice =
                    ctx.price > 0

                weekdayShort i =
                    List.drop i [ "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" ] |> List.head |> Maybe.withDefault ""

                dayColor wd =
                    if wd == 0 then
                        Just "#ef4444"

                    else if wd == 6 then
                        Just "#3b82f6"

                    else
                        Nothing

                cellView ri ci mc =
                    case mc of
                        Nothing ->
                            div [ class "dec-empty" ] []

                        Just cell ->
                            let
                                dayNum =
                                    String.toInt (String.right 2 cell.date) |> Maybe.withDefault 0

                                wd =
                                    Dates.weekday cell.date

                                intensity =
                                    min (cell.pvKwh / maxKwh) 1

                                col =
                                    dayColor wd
                            in
                            div
                                [ class "dec-cell"
                                , testid "daily-energy-cell"
                                , HA.attribute "data-date" cell.date
                                , style "background" ("rgba(245, 158, 11, " ++ String.fromFloat (0.04 + intensity * 0.12) ++ ")")
                                , style "border" "1px solid var(--border)"
                                , style "border-radius" "8px"
                                , style "padding" "6px 8px"
                                , style "text-align" "center"
                                , style "min-width" "0"
                                ]
                                ([ div [ class "dec-date" ]
                                    (div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "baseline", style "margin-bottom" "2px" ]
                                        [ span [ style "font-size" "16px", style "font-weight" "700", style "color" (Maybe.withDefault "var(--text-primary)" col) ] [ text (String.fromInt dayNum) ]
                                        , span [ style "font-size" "9px", style "color" (Maybe.withDefault "var(--text-secondary)" col), style "font-weight" (ifThen (wd == 0 || wd == 6) "600" "400") ] [ text (weekdayShort wd) ]
                                        ]
                                        :: ifThen (dayNum == 1 || (ri == 0 && ci == firstCol))
                                            [ div [ style "font-size" "9px", style "color" "var(--text-secondary)", style "margin-bottom" "2px" ] [ text (Dates.monthShort cell.date) ] ]
                                            []
                                    )
                                 , div [ class "dec-pv", style "font-size" "13px", style "font-weight" "700", style "color" "#f59e0b", testid "cell-pv" ]
                                    [ text (toFixed 1 cell.pvKwh), span [ style "font-size" "9px", style "font-weight" "400", style "margin-left" "1px" ] [ text "kWh" ] ]
                                 ]
                                    ++ ifThen (cell.consumptionKwh > 0)
                                        [ div [ class "dec-used", style "font-size" "12px", style "font-weight" "700", style "color" "#3b82f6", style "margin-top" "1px", testid "cell-usage" ]
                                            [ text (toFixed 1 cell.consumptionKwh), span [ style "font-size" "9px", style "font-weight" "400", style "margin-left" "1px" ] [ text "kWh used" ] ]
                                        ]
                                        []
                                    ++ ifThen (hasPrice && cell.selfConsumedKwh > 0)
                                        [ div [ class "dec-save", style "font-size" "11px", style "font-weight" "600", style "color" "#22c55e", style "margin-top" "1px" ]
                                            [ text (ctx.currency ++ " " ++ toFixed 2 (cell.selfConsumedKwh * ctx.price)) ]
                                        ]
                                        []
                                )

                grid7 =
                    [ style "display" "grid", style "grid-template-columns" "repeat(7, 1fr)", style "gap" "4px" ]
            in
            div [ class "dec", style "margin-bottom" "12px", testid "daily-energy-calendar" ]
                ([ button
                    [ onClick toggleMsg
                    , style "background" "none"
                    , style "border" "none"
                    , style "color" "var(--text-secondary)"
                    , style "cursor" "pointer"
                    , style "font-size" "12px"
                    , style "font-weight" "600"
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "gap" "6px"
                    , style "padding" "4px 0"
                    , style "margin-bottom" (ifThen collapsed "0" "8px")
                    ]
                    [ Svg.svg [ SA.width "12", SA.height "12", SA.viewBox "0 0 24 24", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "2", SA.strokeLinecap "round", SA.strokeLinejoin "round", style "transition" "transform 0.2s", style "transform" (ifThen collapsed "rotate(-90deg)" "rotate(0)") ]
                        [ Svg.path [ SA.d "M6 9l6 6 6-6" ] [] ]
                    , text ("Daily Breakdown (" ++ String.fromInt (List.length days) ++ " days)")
                    ]
                 ]
                    ++ ifThen collapsed
                        []
                        [ div [ class "dec-box", style "background" "var(--bg-secondary)", style "border" "1px solid var(--border)", style "border-radius" "var(--radius)", style "padding" "12px", style "overflow-x" "auto" ]
                            (div (class "dec-head" :: style "margin-bottom" "4px" :: grid7)
                                (List.indexedMap
                                    (\i d ->
                                        div
                                            [ style "text-align" "center"
                                            , style "font-size" "10px"
                                            , style "font-weight" "700"
                                            , style "color" (ifThen (i == 6) "#ef4444" (ifThen (i == 5) "#3b82f6" "var(--text-secondary)"))
                                            , style "text-transform" "uppercase"
                                            , style "letter-spacing" "0.5px"
                                            , style "padding" "2px 0"
                                            ]
                                            [ text d ]
                                    )
                                    [ "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun" ]
                                )
                                :: List.indexedMap (\ri row -> div (class "dec-row" :: grid7) (List.indexedMap (cellView ri) row)) rows
                            )
                        ]
                )


{-| Every optional part keeps its place in the card (an empty text node when
absent), so the chart below it is never re-created when a part appears.
-}
slot : List (Html msg) -> List (Html msg)
slot parts =
    if List.isEmpty parts then
        [ text "" ]

    else
        parts


chunk : Int -> List a -> List (List a)
chunk n list =
    if List.isEmpty list then
        []

    else
        List.take n list :: chunk n (List.drop n list)



-- SHINE HISTORICAL DATA


shineMetrics : List { field : String, label : String, color : String, defaultVisible : Bool }
shineMetrics =
    [ { field = "pvElectricity", label = "PV Power", color = "#f59e0b", defaultVisible = True }
    , { field = "backupLoad", label = "Home Load", color = "#3b82f6", defaultVisible = True }
    , { field = "batteryCharging", label = "Charge", color = "#22c55e", defaultVisible = True }
    , { field = "batteryDischarge", label = "Discharge", color = "#ef4444", defaultVisible = True }
    , { field = "gridInput", label = "AC Input", color = "#64748b", defaultVisible = False }
    , { field = "feedOutput", label = "AC Feed", color = "#06b6d4", defaultVisible = False }
    , { field = "meterPower", label = "Grid Meter", color = "#a855f7", defaultVisible = False }
    , { field = "genTotalPower", label = "Generator", color = "#f97316", defaultVisible = False }
    ]


socMarkColor : String
socMarkColor =
    "#ef4444"


shineTick : Time.Zone -> Int -> Float -> String
shineTick zone days ts =
    let
        p =
            TimeFmt.parts zone (round ts)
    in
    if days <= 1 then
        p.hour ++ ":" ++ p.minute

    else if days <= 3 then
        p.day ++ "/" ++ p.month ++ " " ++ p.hour ++ ":" ++ p.minute

    else
        p.day ++ "/" ++ p.month


summaryCard : String -> String -> String -> Bool -> Html msg
summaryCard lbl value color large =
    div [ style "display" "flex", style "flex-direction" "column", style "gap" "2px", style "min-width" (ifThen large "140px" "90px") ]
        [ span [ style "font-size" "10px", style "color" "var(--text-secondary)", style "text-transform" "uppercase", style "letter-spacing" "0.5px" ] [ text lbl ]
        , span [ style "font-size" (ifThen large "18px" "14px"), style "font-weight" "700", style "color" color ] [ text value ]
        ]


shineChart : Ctx -> Shine -> Html Msg
shineChart ctx s =
    let
        days =
            effectiveDays s.range s.customFrom s.customTo

        timeline =
            s.data |> Maybe.map .timeline |> Maybe.withDefault []

        daily =
            Energy.computeDailyEnergy ctx.zone timeline

        sum f =
            List.foldl (\d acc -> acc + f d) 0 daily

        hasPrice =
            ctx.price > 0

        legendBtn active attrs children =
            button
                ([ style "background" "none"
                 , style "border" "none"
                 , style "cursor" "pointer"
                 , style "display" "flex"
                 , style "align-items" "center"
                 , style "gap" "4px"
                 , style "opacity" (ifThen active "1" "0.35")
                 , style "font-size" "12px"
                 , style "color" "var(--text-primary)"
                 , style "padding" "2px 4px"
                 ]
                    ++ attrs
                )
                children

        visibleMetrics =
            List.filter (\m -> Set.member m.field s.visible) shineMetrics

        xs =
            List.map (.timestamp >> toFloat) timeline

        lo =
            List.minimum xs |> Maybe.withDefault 0

        hi =
            List.maximum xs |> Maybe.withDefault 0

        chart =
            Chart.view
                { width = ctx.width
                , height = chartHeight ctx.narrow 350
                , narrow = ctx.narrow
                , xs = xs
                , xAxis = Chart.Numeric { format = shineTick ctx.zone days, ticks = Dates.timeTicks ctx.zone (ifThen ctx.narrow 5 8) lo hi }
                , xFontSize = 11
                , yAxes = [ { id = "0", right = False, domain = Nothing, label = Just "W", stroke = "var(--text-secondary)", fontSize = 12 } ]
                , series =
                    List.map
                        (\m ->
                            { key = m.field, name = m.label, color = m.color, yAxis = "0", values = List.map (\p -> Just (Energy.timelineField m.field p)) timeline, strokeWidth = 1.5, area = Nothing }
                        )
                        visibleMetrics
                , legend = False
                , refLines =
                    if s.showSocMarks then
                        List.map
                            (\mk ->
                                { x = toFloat mk.timestamp
                                , color = socMarkColor
                                , label = ifThen (mk.kind == Full) "100%" "0%"
                                , testid = ifThen (mk.kind == Full) "soc-mark-full" "soc-mark-empty"
                                }
                            )
                            s.socMarks

                    else
                        []
                , defs = []
                , hover = s.hover
                , onHover = Just (ShineHover s.deviceId)
                , onClick = Nothing
                , tooltipLabel =
                    \i ->
                        List.drop i timeline
                            |> List.head
                            |> Maybe.map (\p -> TimeFmt.parts ctx.zone p.timestamp |> (\q -> q.day ++ "/" ++ q.month ++ " " ++ q.hour ++ ":" ++ q.minute))
                            |> Maybe.withDefault ""
                , tooltipValue = \_ v -> toFixed 0 v ++ " W"
                }
    in
    div [ class "chart-container", testid "chart-container", HA.attribute "data-chart" "shine-historical", HA.attribute "data-loading" (ifThen s.loading "true" "false") ]
        (List.concatMap slot
            [ [ div [ class "chart-header" ]
                    [ span [ class "chart-title", testid "chart-title" ] [ text "Shine Historical Data" ]
                    , timeSelector "shine-history-range" s.range s.loading (ShineRange s.deviceId)
                    ]
              ]
            , ifThen (s.range == "custom") [ customRange ctx [] s.customFrom s.customTo (ShineCustom s.deviceId) ] []
            , ifThen (hasPrice && s.data /= Nothing && not (List.isEmpty daily))
                [ div
                    [ style "display" "flex"
                    , style "gap" "12px"
                    , style "flex-wrap" "wrap"
                    , style "margin-bottom" "12px"
                    , style "padding" "10px 14px"
                    , style "background" "linear-gradient(135deg, rgba(34,197,94,0.08), rgba(245,158,11,0.08))"
                    , style "border" "1px solid rgba(34,197,94,0.25)"
                    , style "border-radius" "var(--radius)"
                    ]
                    [ summaryCard "Total Savings" (ctx.currency ++ " " ++ toFixed 2 (sum .selfConsumedKwh * ctx.price)) "#22c55e" True
                    , summaryCard "Self-consumed" (toFixed 1 (sum .selfConsumedKwh) ++ " kWh") "#f59e0b" False
                    , summaryCard "PV Generation" (toFixed 1 (sum .pvKwh) ++ " kWh") "#f59e0b" False
                    , summaryCard "Consumption" (toFixed 1 (sum .consumptionKwh) ++ " kWh") "#3b82f6" False
                    , summaryCard "Grid Export" (toFixed 1 (sum .feedOutputKwh) ++ " kWh") "#06b6d4" False
                    , summaryCard "Grid Import" (toFixed 1 (sum .gridInputKwh) ++ " kWh") "#64748b" False
                    , summaryCard "Rate" (ctx.currency ++ " " ++ toFixed 2 ctx.price ++ "/kWh") "var(--text-secondary)" False
                    ]
                ]
                []
            , ifThen (s.data /= Nothing && not (List.isEmpty daily)) [ dailyCalendar ctx s.calendarCollapsed (ShineCollapse s.deviceId) daily ] []
            , [ div [ style "display" "flex", style "gap" "12px", style "flex-wrap" "wrap", style "margin-bottom" "8px" ]
                    (List.map
                        (\m ->
                            legendBtn (Set.member m.field s.visible)
                                [ onClick (ShineToggleSeries s.deviceId m.field) ]
                                [ span [ style "width" "12px", style "height" "3px", style "border-radius" "2px", style "background" m.color, style "display" "inline-block" ] []
                                , text m.label
                                ]
                        )
                        shineMetrics
                        ++ [ legendBtn s.showSocMarks
                                [ onClick (ShineToggleMarks s.deviceId), testid "soc-marks-toggle", HA.title "Mark when the battery reached 100% or 0%" ]
                                [ span [ style "width" "3px", style "height" "12px", style "border-radius" "2px", style "background" socMarkColor, style "display" "inline-block" ] []
                                , text "Battery full/empty"
                                ]
                           ]
                    )
              ]
            , chartStage
                { loading = s.loading
                , loadingText = "Loading historical data..."
                , emptyText = "No historical data available"
                , error = s.error
                , retry = ShineRetry s.deviceId
                , height = chartHeight ctx.narrow 350
                , key = dataKey (List.map .timestamp timeline)
                , isEmpty = List.isEmpty timeline
                }
                chart
            , ifThen (not hasPrice && not (List.isEmpty timeline))
                [ div [ style "font-size" "11px", style "color" "var(--text-secondary)", style "margin-top" "8px", style "text-align" "center" ]
                    [ text "Set ELECTRICITY_PRICE in .env to see money savings (e.g. ELECTRICITY_PRICE=0.85)" ]
                ]
                []
            ]
        )



-- FORECAST & WEATHER


weatherIcon : Int -> String
weatherIcon code =
    if code <= 1 then
        "☀️"

    else if code <= 3 then
        "⛅"

    else if code <= 48 then
        "☁️"

    else if code <= 67 then
        "🌧️"

    else if code <= 77 then
        "❄️"

    else if code <= 82 then
        "🌧️"

    else
        "⚡"


forecastChart : Ctx -> Forecast -> Html Msg
forecastChart ctx fc =
    if fc.loading then
        div [ class "loading" ] [ text "Loading forecast..." ]

    else
        let
            cur field dec =
                fc.current |> Maybe.andThen (\v -> D.decodeValue (D.field field dec) v |> Result.toMaybe)

            current =
                case fc.current of
                    Just _ ->
                        let
                            rain =
                                cur "rain" D.float |> Maybe.withDefault 0
                        in
                        [ div [ style "display" "flex", style "align-items" "center", style "gap" "8px", style "font-size" "13px" ]
                            ([ span [ style "font-size" "20px" ] [ text (weatherIcon (cur "weathercode" D.int |> Maybe.withDefault 0)) ]
                             , span [ style "color" "var(--text-primary)", style "font-weight" "600" ]
                                [ text ((cur "temperature_2m" D.float |> Maybe.map (toFixed 0) |> Maybe.withDefault "") ++ "°C") ]
                             , span [ style "color" "var(--text-secondary)" ]
                                [ text ((cur "cloud_cover" D.float |> Maybe.map String.fromFloat |> Maybe.withDefault "") ++ "% clouds") ]
                             ]
                                ++ ifThen (rain > 0) [ span [ style "color" "#3b82f6" ] [ text (String.fromFloat rain ++ " mm rain") ] ] []
                            )
                        ]

                    Nothing ->
                        []

            storm =
                case fc.storm of
                    Just st ->
                        if st.severity >= 2 then
                            [ div
                                [ style "display" "flex"
                                , style "align-items" "center"
                                , style "gap" "10px"
                                , style "padding" "10px 14px"
                                , style "border-radius" "var(--radius)"
                                , style "margin-bottom" "12px"
                                , style "background" (st.color ++ "15")
                                , style "border" ("1px solid " ++ st.color ++ "40")
                                ]
                                [ span [ style "font-size" "22px" ] [ text (ifThen (st.severity >= 3) "⚡" "🌧️") ]
                                , div []
                                    [ div [ style "font-weight" "700", style "color" st.color, style "font-size" "14px" ] [ text st.label ]
                                    , div [ style "font-size" "12px", style "color" "var(--text-secondary)" ]
                                        [ text
                                            ((if st.hoursToStorm < 1 then
                                                "Expected within the hour"

                                              else if st.hoursToStorm < 24 then
                                                "Expected in ~" ++ String.fromInt (round st.hoursToStorm) ++ "h"

                                              else
                                                "Expected in ~" ++ String.fromInt (round (st.hoursToStorm / 24)) ++ "d"
                                             )
                                                ++ ifThen (st.severity >= 3) " — Consider charging battery from grid" ""
                                            )
                                        ]
                                    ]
                                ]
                            ]

                        else
                            []

                    Nothing ->
                        []

            todayUtc =
                Dates.utcDate ctx.now

            dailyTotals =
                if List.isEmpty fc.dailyTotals then
                    []

                else
                    [ div [ style "display" "flex", style "gap" "8px", style "flex-wrap" "wrap", style "margin-bottom" "12px" ]
                        (List.map
                            (\( date, kwh ) ->
                                let
                                    isToday =
                                        date == todayUtc
                                in
                                div
                                    [ style "background" (ifThen isToday "rgba(245,158,11,0.1)" "var(--bg-secondary)")
                                    , style "border" ("1px solid " ++ ifThen isToday "rgba(245,158,11,0.3)" "var(--border)")
                                    , style "border-radius" "var(--radius)"
                                    , style "padding" "8px 14px"
                                    , style "text-align" "center"
                                    , style "min-width" "80px"
                                    ]
                                    [ div [ style "font-size" "10px", style "color" "var(--text-secondary)", style "text-transform" "uppercase" ]
                                        [ text (ifThen isToday "Today" (List.drop (Dates.weekday date) [ "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" ] |> List.head |> Maybe.withDefault "")) ]
                                    , div [ style "font-size" "11px", style "color" "var(--text-secondary)" ] [ text (String.fromInt (String.toInt (String.right 2 date) |> Maybe.withDefault 0)) ]
                                    , div [ style "font-size" "16px", style "font-weight" "700", style "color" "#f59e0b" ] [ text (toFixed 1 kwh) ]
                                    , div [ style "font-size" "10px", style "color" "var(--text-secondary)" ] [ text "kWh" ]
                                    ]
                            )
                            fc.dailyTotals
                        )
                    ]

            subTitle top t =
                div [ style "font-size" "12px", style "font-weight" "600", style "color" "var(--text-secondary)", style "margin-top" (ifThen top "16px" "0"), style "margin-bottom" "4px" ] [ text t ]

            timeAxis xs =
                let
                    lo =
                        List.minimum xs |> Maybe.withDefault 0

                    hi =
                        List.maximum xs |> Maybe.withDefault 0
                in
                Chart.Numeric { format = \t -> TimeFmt.hhmm ctx.zone (round t), ticks = Dates.timeTicks ctx.zone (ifThen ctx.narrow 5 8) lo hi }

            solarChart =
                if List.isEmpty fc.solar then
                    []

                else
                    let
                        xs =
                            List.map (Tuple.first >> toFloat) fc.solar
                    in
                    [ subTitle False "Expected PV Production"
                    , Chart.view
                        { width = ctx.width
                        , height = chartHeight ctx.narrow 200
                        , narrow = ctx.narrow
                        , xs = xs
                        , xAxis = timeAxis xs
                        , xFontSize = 11
                        , yAxes = [ { id = "0", right = False, domain = Nothing, label = Just "W", stroke = "var(--text-secondary)", fontSize = 12 } ]
                        , series = [ { key = "forecastW", name = "Forecast", color = "#f59e0b", yAxis = "0", values = List.map (Tuple.second >> Just) fc.solar, strokeWidth = 2, area = Just "url(#forecastGradient)" } ]
                        , legend = False
                        , refLines = []
                        , defs =
                            [ Svg.linearGradient [ SA.id "forecastGradient", SA.x1 "0", SA.y1 "0", SA.x2 "0", SA.y2 "1" ]
                                [ Svg.stop [ SA.offset "0%", SA.stopColor "#f59e0b", SA.stopOpacity "0.3" ] []
                                , Svg.stop [ SA.offset "100%", SA.stopColor "#f59e0b", SA.stopOpacity "0.02" ] []
                                ]
                            ]
                        , hover = fc.hoverSolar
                        , onHover = Just (ForecastHover True)
                        , onClick = Nothing
                        , tooltipLabel = \i -> List.drop i fc.solar |> List.head |> Maybe.map (\( t, _ ) -> TimeFmt.hhmm ctx.zone t) |> Maybe.withDefault ""
                        , tooltipValue = \_ v -> toFixed 0 v ++ " W"
                        }
                    ]

            weatherChart =
                if List.isEmpty fc.weather then
                    []

                else
                    let
                        xs =
                            List.map (.timestamp >> toFloat) fc.weather
                    in
                    [ subTitle True "Cloud Cover & Precipitation (48h)"
                    , Chart.view
                        { width = ctx.width
                        , height = chartHeight ctx.narrow 150
                        , narrow = ctx.narrow
                        , xs = xs
                        , xAxis = timeAxis xs
                        , xFontSize = 11
                        , yAxes =
                            [ { id = "cloud", right = False, domain = Just ( 0, 100 ), label = Just "%", stroke = "var(--text-secondary)", fontSize = 11 }
                            , { id = "rain", right = True, domain = Nothing, label = Just "mm", stroke = "#3b82f6", fontSize = 11 }
                            ]
                        , series =
                            [ { key = "cloudCover", name = "Cloud %", color = "var(--text-secondary)", yAxis = "cloud", values = List.map (.cloudCover >> Just) fc.weather, strokeWidth = 1.5, area = Nothing }
                            , { key = "precipitation", name = "Rain mm", color = "#3b82f6", yAxis = "rain", values = List.map (.precipitation >> Just) fc.weather, strokeWidth = 1.5, area = Nothing }
                            ]
                        , legend = False
                        , refLines = []
                        , defs = []
                        , hover = fc.hoverWeather
                        , onHover = Just (ForecastHover False)
                        , onClick = Nothing
                        , tooltipLabel =
                            \i ->
                                List.drop i fc.weather
                                    |> List.head
                                    |> Maybe.map
                                        (\w ->
                                            (List.drop (Dates.weekday (Energy.dateKey ctx.zone w.timestamp)) [ "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" ] |> List.head |> Maybe.withDefault "")
                                                ++ " "
                                                ++ TimeFmt.hhmm ctx.zone w.timestamp
                                        )
                                    |> Maybe.withDefault ""
                        , tooltipValue = \_ v -> String.fromFloat v
                        }
                    ]
        in
        div [ class "chart-container", testid "chart-container", HA.attribute "data-chart" "forecast-weather" ]
            (div [ class "chart-header" ]
                (span [ class "chart-title", testid "chart-title" ] [ text "Forecast & Weather" ] :: current)
                :: storm
                ++ dailyTotals
                ++ solarChart
                ++ weatherChart
            )



-- ENERGY OVERVIEW


seriesMeta : String -> { metric : String, label : String, unit : String, color : String }
seriesMeta key =
    case key of
        "pvPower" ->
            { metric = "pv_power", label = "Solar", unit = "W", color = "#f59e0b" }

        "outputPower" ->
            { metric = "ac_output_power", label = "Load", unit = "W", color = "#ef4444" }

        _ ->
            { metric = "battery_soc", label = "Battery", unit = "%", color = "#22c55e" }


overviewLabel : Time.Zone -> Int -> Int -> String
overviewLabel zone days ts =
    let
        p =
            TimeFmt.parts zone ts
    in
    if days <= 1 then
        p.hour ++ ":" ++ p.minute

    else if days <= 3 then
        p.day ++ "/" ++ p.month ++ " " ++ p.hour ++ ":" ++ p.minute

    else
        p.day ++ "/" ++ p.month


overviewChart : Ctx -> Overview -> Html Msg
overviewChart ctx o =
    let
        days =
            effectiveDays o.range o.customFrom o.customTo

        dataAge =
            o.lastUpdated |> Maybe.map (\t -> round (toFloat (ctx.now - t) / 60000))

        labels =
            List.map (\p -> overviewLabel ctx.zone days p.timestamp) o.points

        chart =
            Chart.view
                { width = ctx.width
                , height = chartHeight ctx.narrow 300
                , narrow = ctx.narrow
                , xs = List.indexedMap (\i _ -> toFloat i) o.points
                , xAxis = Chart.Category labels
                , xFontSize = 12
                , yAxes =
                    [ { id = "power", right = False, domain = Nothing, label = Just "W", stroke = "var(--text-secondary)", fontSize = 12 }
                    , { id = "soc", right = True, domain = Just ( 0, 100 ), label = Just "%", stroke = "var(--text-secondary)", fontSize = 12 }
                    ]
                , series =
                    [ { key = "pvPower", name = "Solar (W)", color = "#f59e0b", yAxis = "power", values = List.map .pv o.points, strokeWidth = 2, area = Nothing }
                    , { key = "outputPower", name = "Load (W)", color = "#ef4444", yAxis = "power", values = List.map .out o.points, strokeWidth = 2, area = Nothing }
                    , { key = "batterySoc", name = "Battery (%)", color = "#22c55e", yAxis = "soc", values = List.map .soc o.points, strokeWidth = 2, area = Nothing }
                    ]
                , legend = True
                , refLines = []
                , defs = []
                , hover = o.hover
                , onHover = Just OverviewHover
                , onClick = Just OverviewClick
                , tooltipLabel = \i -> List.drop i labels |> List.head |> Maybe.withDefault ""
                , tooltipValue = \_ v -> String.fromFloat (toFloat (round (v * 10)) / 10)
                }

        picker =
            case o.picker of
                Just pk ->
                    [ div
                        [ testid "chart-rule-picker"
                        , style "position" "absolute"
                        , style "left" (String.fromFloat (max 8 (min (pk.x + 80) (ctx.width + 40 - 236))) ++ "px")
                        , style "top" (String.fromFloat (pk.y + 100) ++ "px")
                        , style "background" "var(--bg-secondary)"
                        , style "border" "1px solid var(--border)"
                        , style "border-radius" "8px"
                        , style "box-shadow" "0 4px 12px rgba(0,0,0,0.3)"
                        , style "padding" "10px"
                        , style "z-index" "200"
                        , style "min-width" "220px"
                        ]
                        [ div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "margin-bottom" "6px" ]
                            [ span [ style "font-size" "11px", style "color" "var(--text-secondary)", style "font-weight" "600" ] [ text ("Create rule @ " ++ pk.time) ]
                            , button [ onClick ClosePicker, style "background" "none", style "border" "none", style "color" "var(--text-secondary)", style "cursor" "pointer", style "font-size" "14px", style "padding" "0 4px" ] [ text "✕" ]
                            ]
                        , div [ style "display" "flex", style "flex-direction" "column", style "gap" "4px" ]
                            (List.map
                                (\( key, v ) ->
                                    let
                                        meta =
                                            seriesMeta key
                                    in
                                    button
                                        [ testid ("chart-rule-picker-" ++ key)
                                        , onClick (PickSeries key v)
                                        , style "background" "var(--bg-card)"
                                        , style "border" ("1px solid " ++ meta.color)
                                        , style "border-radius" "6px"
                                        , style "padding" "6px 10px"
                                        , style "color" "var(--text-primary)"
                                        , style "cursor" "pointer"
                                        , style "font-size" "12px"
                                        , style "text-align" "left"
                                        , style "display" "flex"
                                        , style "justify-content" "space-between"
                                        , style "align-items" "center"
                                        ]
                                        [ span [] [ text meta.label ]
                                        , strong [ style "color" meta.color ] [ text (toFixed 0 v ++ " " ++ meta.unit) ]
                                        ]
                                )
                                pk.values
                            )
                        ]
                    ]

                Nothing ->
                    []
    in
    div [ class "chart-container", testid "chart-container", HA.attribute "data-chart" "energy-overview", style "position" "relative", HA.attribute "data-loading" (ifThen o.loading "true" "false") ]
        (List.concatMap slot
            [ [ div [ class "chart-header" ]
                    [ span [ class "chart-title", testid "chart-title" ]
                        (text "Energy Overview"
                            :: (case dataAge of
                                    Just age ->
                                        if age > 2 then
                                            [ span [ style "font-size" "11px", style "color" (ifThen (age > 30) "var(--accent-load)" "var(--text-secondary)"), style "margin-left" "8px" ]
                                                [ text ("(data " ++ String.fromInt age ++ "m ago)") ]
                                            ]

                                        else
                                            []

                                    Nothing ->
                                        []
                               )
                        )
                    , timeSelector "energy-overview-range" o.range o.loading OverviewRange
                    ]
              ]
            , ifThen (o.range == "custom") [ customRange ctx [ testid "energy-overview-custom-range" ] o.customFrom o.customTo OverviewCustom ] []
            , ifThen (List.isEmpty o.daily) [] [ div [ style "margin-bottom" "12px" ] [ dailyCalendar ctx o.calendarCollapsed OverviewCollapse o.daily ] ]
            , chartStage
                { loading = o.loading
                , loadingText = "Loading chart data..."
                , emptyText = "No data available for this period"
                , error = ifThen o.failed (Just "Could not refresh this chart. Showing the last data loaded.") Nothing
                , retry = OverviewRetry
                , height = chartHeight ctx.narrow 300
                , key = o.range ++ ":" ++ dataKey (List.map .timestamp o.points)
                , isEmpty = List.isEmpty o.points
                }
                chart
            , picker
            ]
        )



-- BUBBLE CHART


bubblePower : Readings -> Device -> Float
bubblePower readings d =
    [ "power_consumption", "ac_output_power", "output_power", "current_power" ]
        |> List.filterMap (\m -> Api.metric d.id m readings |> Maybe.map .value)
        |> List.head
        |> Maybe.withDefault 0


formatBubblePower : Float -> String
formatBubblePower w =
    if w == 0 then
        "Off"

    else if w >= 1000 then
        toFixed 1 (w / 1000) ++ "kW"

    else
        String.fromInt (round w) ++ "W"


isBatteryOrSystem : Device -> Bool
isBatteryOrSystem d =
    List.member d.kind [ "felicity_inverter", "ecoflow_delta", "lifepo4_battery", "virtual" ] || Api.metaString [ "role" ] d == Just "battery"


{-| Largest bubble in the centre, the rest spiral outward without overlapping.
-}
bubbleLayout : Bool -> Readings -> List Device -> List { device : Device, power : Float, radius : Float, x : Float, y : Float }
bubbleLayout narrow readings devices =
    let
        ( w, h ) =
            ifThen narrow ( 340, 400 ) ( 700, 300 )

        squish =
            ifThen narrow 1.25 0.7

        items =
            devices
                |> List.filter (not << isBatteryOrSystem)
                |> List.map (\d -> ( d, bubblePower readings d ))
                |> List.indexedMap (\i ( d, p ) -> ( i, d, p ))
                |> List.sortWith
                    (\( i1, _, p1 ) ( i2, _, p2 ) ->
                        case compare p2 p1 of
                            EQ ->
                                compare i1 i2

                            o ->
                                o
                    )
                |> List.map (\( _, d, p ) -> ( d, p ))

        maxPower =
            List.foldl (\( _, p ) m -> max p m) 1 items

        withRadius =
            List.map
                (\( d, p ) ->
                    ( d
                    , p
                    , if p > 0 then
                        max 24 (sqrt (p / maxPower) * ifThen narrow 50 55)

                      else
                        ifThen narrow 19 18
                    )
                )
                items

        cx =
            w / 2

        cy =
            h / 2

        place i ( d, p, r ) placed =
            if i == 0 then
                placed ++ [ { device = d, power = p, radius = r, x = cx, y = cy } ]

            else
                let
                    try angleStep =
                        if toFloat angleStep * 0.3 >= pi * 20 then
                            Nothing

                        else
                            let
                                angle =
                                    toFloat angleStep * 0.3

                                dist =
                                    30 + angle * 8

                                tx =
                                    cx + cos angle * dist

                                ty =
                                    cy + sin angle * dist * squish

                                overlaps =
                                    List.any
                                        (\b ->
                                            let
                                                dx =
                                                    tx - b.x

                                                dy =
                                                    ty - b.y

                                                minD =
                                                    r + b.radius + 4
                                            in
                                            dx * dx + dy * dy < minD * minD
                                        )
                                        placed
                            in
                            if not overlaps && tx > r && tx < w - r && ty > r && ty < h - r then
                                Just ( tx, ty )

                            else
                                try (angleStep + 1)
                in
                case try 0 of
                    Just ( x, y ) ->
                        placed ++ [ { device = d, power = p, radius = r, x = x, y = y } ]

                    Nothing ->
                        placed ++ [ { device = d, power = p, radius = r, x = cx + toFloat (modBy 5 i - 2) * 50, y = cy + toFloat (i // 5) * 50 } ]
    in
    List.foldl (\( i, b ) acc -> place i b acc) [] (List.indexedMap Tuple.pair withRadius)


bubbleChart : Ctx -> Readings -> List Device -> Html Msg
bubbleChart ctx readings devices =
    let
        consumers =
            List.filter (not << isBatteryOrSystem) devices

        bubbles =
            bubbleLayout ctx.narrow readings devices

        total =
            List.foldl (\b s -> s + b.power) 0 bubbles

        activeCount =
            List.length (List.filter (\b -> b.power > 0) bubbles)

        ( w, h ) =
            ifThen ctx.narrow ( 340, 400 ) ( 700, 300 )

        f =
            String.fromFloat
    in
    div [ class "chart-container", testid "chart-container", HA.attribute "data-chart" "device-power" ]
        [ div [ class "chart-header", testid "bubble-chart-header" ]
            [ span [ class "chart-title", testid "chart-title" ] [ text "Device Power" ]
            , div [ style "display" "flex", style "gap" "12px", style "align-items" "center", style "font-size" "13px" ]
                [ span [ style "color" "var(--text-secondary)" ] [ text (String.fromInt activeCount ++ "/" ++ String.fromInt (List.length consumers) ++ " active") ]
                , span [ style "font-weight" "700", style "color" "var(--accent-load)" ] [ text (formatBubblePower total ++ " total") ]
                ]
            ]
        , if List.isEmpty consumers then
            div [ class "loading" ] [ text "No consumer devices configured" ]

          else
            Svg.svg
                [ SA.viewBox ("0 0 " ++ f w ++ " " ++ f h)
                , testid "bubble-chart-svg"
                , style "width" "100%"
                , style "height" "auto"
                , style "max-height" (ifThen ctx.narrow "440px" "320px")
                ]
                (List.map
                    (\b ->
                        let
                            active =
                                b.power > 0

                            color =
                                ifThen active "var(--accent-load)" "var(--border)"

                            none =
                                style "pointer-events" "none"
                        in
                        Svg.g
                            [ testid "bubble-chart-bubble"
                            , HA.attribute "data-device-id" b.device.id
                            , HA.attribute "data-device-name" b.device.name
                            , Html.Events.onClick (OpenPopup b.device.id)
                            , style "cursor" "pointer"
                            ]
                            (ifThen active [ Svg.circle [ SA.cx (f b.x), SA.cy (f b.y), SA.r (f (b.radius + 6)), SA.fill color, SA.opacity "0.1", style "transition" "r 0.5s ease" ] [] ] []
                                ++ [ Svg.circle [ SA.cx (f b.x), SA.cy (f b.y), SA.r (f b.radius), SA.fill "var(--bg-card)", SA.stroke color, SA.strokeWidth (ifThen active "2" "1"), style "transition" "r 0.5s ease, stroke 0.3s" ] []
                                   , Svg.text_
                                        [ SA.x (f b.x)
                                        , SA.y (f (b.y - ifThen (b.radius > 28) 8 2))
                                        , SA.textAnchor "middle"
                                        , SA.dominantBaseline "central"
                                        , SA.fontSize (ifThen (b.radius > 28) "18" "14")
                                        , none
                                        ]
                                        [ Svg.text (Dev.deviceIcon b.device.name b.device.kind) ]
                                   ]
                                ++ ifThen (b.radius > 28)
                                    [ Svg.text_ [ SA.x (f b.x), SA.y (f (b.y + 12)), SA.textAnchor "middle", SA.fill "var(--text-secondary)", SA.fontSize "9", none ]
                                        [ Svg.text (ifThen (String.length b.device.name > 10) (String.left 9 b.device.name ++ "..") b.device.name) ]
                                    ]
                                    []
                                ++ ifThen (b.radius > 22)
                                    [ Svg.text_ [ SA.x (f b.x), SA.y (f (b.y + ifThen (b.radius > 28) 24 14)), SA.textAnchor "middle", SA.fill color, SA.fontSize "10", SA.fontWeight "700", none ]
                                        [ Svg.text (formatBubblePower b.power) ]
                                    ]
                                    []
                            )
                    )
                    bubbles
                )
        ]



-- RULE FROM CHART


operators : List ( String, String )
operators =
    [ ( ">", ">" ), ( "<", "<" ), ( ">=", ">=" ), ( "<=", "<=" ), ( "==", "=" ), ( "!=", "!=" ) ]


ruleDialog : Readings -> RuleDialog -> Html Msg
ruleDialog readings d =
    let
        metricsOf id =
            Dict.get id readings |> Maybe.map Dict.keys |> Maybe.withDefault []

        metricOptions =
            (metricsOf d.conditionDevice ++ ifThen (d.metric /= "") [ d.metric ] [])
                |> List.foldl
                    (\m acc ->
                        if List.member m acc then
                            acc

                        else
                            acc ++ [ m ]
                    )
                    []

        field lbl flex child =
            label [ class "dm-field", style "flex" flex, style "min-width" "0" ] [ span [ class "dm-field-label" ] [ text lbl ], child ]

        opt value lbl selected =
            option [ HA.value value, HA.selected selected ] [ text lbl ]
    in
    div [ class "efh-popup-overlay", onClick CloseRuleDialog, testid "rule-from-chart-overlay" ]
        [ div
            [ class "efh-popup"
            , stopPropagationOn "click" (D.succeed ( NoOp, True ))
            , style "max-width" "720px"
            , style "max-height" "90vh"
            , style "overflow-y" "auto"
            ]
            [ div [ class "efh-popup-header" ]
                [ div []
                    [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text "Create rule from chart" ]
                    , div [ style "font-size" "12px", style "color" "var(--text-secondary)", style "margin-top" "2px" ]
                        [ text "Pre-filled from: ", strong [] [ text d.label ] ]
                    ]
                , button [ class "efh-popup-close", testid "rule-from-chart-close", onClick CloseRuleDialog ] [ text "✕" ]
                ]
            , div [ style "padding" "12px 16px 16px" ]
                [ case d.devices of
                    Nothing ->
                        div [ class "loading" ] [ text "Loading devices..." ]

                    Just devices ->
                        div [ class "dm-form-card", testid "rule-form" ]
                            ([ div [ class "dm-form-title", testid "rule-form-title" ] [ text "Create Rule" ] ]
                                ++ (case d.error of
                                        Just e ->
                                            [ div [ class "dm-error", testid "rule-form-error" ] [ text e ] ]

                                        Nothing ->
                                            []
                                   )
                                ++ [ div [ class "dm-form-grid" ]
                                        [ label [ class "dm-field" ]
                                            [ span [ class "dm-field-label" ] [ text "Rule Name" ]
                                            , input [ class "dm-input", testid "rule-name-input", HA.value d.name, onInput RuleName, HA.placeholder "e.g. Turn on pump when solar excess" ] []
                                            ]
                                        ]
                                   , div [ class "dm-section-label" ] [ text "Conditions" ]
                                   , div [ testid "rule-condition-row", style "display" "flex", style "flex-wrap" "wrap", style "gap" "8px", style "align-items" "flex-end", style "margin-bottom" "8px" ]
                                        [ field "Device" "2" <|
                                            select [ class "dm-input", testid "rule-condition-device", onInput RuleDevice ]
                                                (opt "" "-- Select --" (d.conditionDevice == "")
                                                    :: List.map (\dv -> opt dv.id dv.name (dv.id == d.conditionDevice)) devices
                                                )
                                        , field "Metric" "2" <|
                                            select [ class "dm-input", testid "rule-condition-metric", onInput RuleMetric, HA.disabled (d.conditionDevice == "") ]
                                                (opt "" "-- Select --" (d.metric == "")
                                                    :: List.map (\m -> opt m (Dev.metricLabel m) (m == d.metric)) metricOptions
                                                )
                                        , field "Op" "1" <|
                                            select [ class "dm-input", testid "rule-condition-operator", onInput RuleOperator ]
                                                (List.map (\( v, l ) -> opt v l (v == d.operator)) operators)
                                        , field "Value" "1" <|
                                            input [ class "dm-input", testid "rule-condition-value", HA.type_ "number", HA.value d.value, onInput RuleValue ] []
                                        ]
                                   , div [ class "dm-section-label" ] [ text "Actions" ]
                                   , div [ style "display" "flex", style "flex-wrap" "wrap", style "gap" "8px", style "align-items" "flex-end", style "margin-bottom" "8px" ]
                                        [ field "Action" "1" <|
                                            select [ class "dm-input", testid "rule-action-type", onInput RuleActionType ]
                                                [ opt "log_event" "Log Event" (d.actionType == "log_event")
                                                , opt "telegram_message" "Telegram Message" (d.actionType == "telegram_message")
                                                ]
                                        , field "Message" "2" <|
                                            input
                                                [ class "dm-input"
                                                , testid (ifThen (d.actionType == "telegram_message") "rule-action-telegram-message" "rule-action-log-message")
                                                , HA.value d.message
                                                , onInput RuleMessage
                                                , HA.placeholder "{{device}} {{metric}} is {{value}}"
                                                ]
                                                []
                                        ]
                                   , div [ class "dm-form-actions" ]
                                        [ button [ class "dm-btn dm-btn-primary", testid "rule-form-save-btn", onClick SaveRule, HA.disabled d.saving ]
                                            [ text (ifThen d.saving "Saving..." "Create Rule") ]
                                        , button [ class "dm-btn", testid "rule-form-cancel-btn", onClick CloseRuleDialog ] [ text "Cancel" ]
                                        ]
                                   ]
                            )
                ]
            ]
        ]
