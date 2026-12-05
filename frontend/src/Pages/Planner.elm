module Pages.Planner exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Solar Setup Planner: summary of the analysed period, scenario comparison,
upgrade simulator and recommendations (port of SolarPlanner*.tsx). Needs the
Felicity cloud inverter; App.tsx shows a hint when there is none.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, br, button, div, input, label, p, span, strong, text)
import Html.Attributes as HA exposing (attribute, class, step, style, title, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as D
import Pages.Planner.Chart as Chart
import Pages.Planner.Simulator as Sim exposing (DayTimeline, TimelinePoint)
import Pages.PlannerTabs as PlannerTabs
import Process
import Shared exposing (Effect, Event, Shared, testid)
import Task
import Time
import Ui.CentralFmt exposing (jsNum, pad2, toFixed)



-- DATA


type alias Summary =
    { avgDailyProductionKwh : Float
    , avgDailyConsumptionKwh : Float
    , avgSelfSufficiency : Float
    , avgGridImportKwh : Float
    , avgExcessSolarKwh : Float
    }


type alias DailyStat =
    { date : String, pvKwh : Float, consumptionKwh : Float, selfSufficiencyPct : Float }


type alias Analysis =
    { analyzedDays : Int
    , currentBatteryKwh : Maybe Float
    , estimatedSystemKwp : Float
    , summary : Summary
    , dailyStats : List DailyStat
    , scenarios : Maybe (Dict String DayTimeline)
    , weekTimelines : List DayTimeline
    }


num0 : String -> D.Decoder Float
num0 f =
    D.oneOf [ D.field f D.float, D.succeed 0 ]


pointDecoder : D.Decoder TimelinePoint
pointDecoder =
    D.map8 (\ts pv feed grid bc bd bl mp -> TimelinePoint ts pv feed grid bc bd bl mp 0)
        (D.oneOf [ D.field "timestamp" D.int, D.succeed 0 ])
        (num0 "pvElectricity")
        (num0 "feedOutput")
        (num0 "gridInput")
        (num0 "batteryCharging")
        (num0 "batteryDischarge")
        (num0 "backupLoad")
        (num0 "meterPower")


dayDecoder : D.Decoder DayTimeline
dayDecoder =
    D.map2 DayTimeline (D.field "date" D.string) (D.oneOf [ D.field "timeline" (D.list pointDecoder), D.succeed [] ])


analysisDecoder : D.Decoder Analysis
analysisDecoder =
    D.map7 Analysis
        (D.oneOf [ D.field "analyzedDays" D.int, D.succeed 0 ])
        (D.maybe (D.field "currentBatteryKwh" D.float))
        (num0 "estimatedSystemKwp")
        (D.field "summary"
            (D.map5 Summary
                (num0 "avgDailyProductionKwh")
                (num0 "avgDailyConsumptionKwh")
                (num0 "avgSelfSufficiency")
                (num0 "avgGridImportKwh")
                (num0 "avgExcessSolarKwh")
            )
        )
        (D.oneOf [ D.field "dailyStats" (D.list (D.map4 DailyStat (D.field "date" D.string) (num0 "pvKwh") (num0 "consumptionKwh") (num0 "selfSufficiencyPct"))), D.succeed [] ])
        (D.maybe (D.field "scenarios" (D.dict (D.nullable dayDecoder) |> D.map (Dict.toList >> List.filterMap (\( k, v ) -> Maybe.map (Tuple.pair k) v) >> Dict.fromList))))
        (D.oneOf [ D.field "weekTimelines" (D.list dayDecoder), D.succeed [] ])



-- DATES (UTC, like Date#toISOString)


isoDate : Int -> String
isoDate ms =
    let
        p =
            Time.millisToPosix ms
    in
    String.fromInt (Time.toYear Time.utc p) ++ "-" ++ pad2 (monthNum (Time.toMonth Time.utc p)) ++ "-" ++ pad2 (Time.toDay Time.utc p)


monthNum : Time.Month -> Int
monthNum m =
    case m of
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


{-| "YYYY-MM-DD" → days since 1970-01-01 (proleptic Gregorian).
-}
dateToDays : String -> Maybe Int
dateToDays s =
    case String.split "-" s |> List.map String.toInt of
        [ Just y0, Just m, Just d ] ->
            let
                y =
                    if m <= 2 then
                        y0 - 1

                    else
                        y0

                era =
                    (if y >= 0 then
                        y

                     else
                        y - 399
                    )
                        // 400

                yoe =
                    y - era * 400

                mp =
                    modBy 12 (m + 9)

                doy =
                    (153 * mp + 2) // 5 + d - 1

                doe =
                    yoe * 365 + yoe // 4 - yoe // 100 + doy
            in
            Just (era * 146097 + doe - 719468)

        _ ->
            Nothing


daysBetween : String -> String -> Int
daysBetween from to =
    case ( dateToDays from, dateToDays to ) of
        ( Just a, Just b ) ->
            b - a + 1

        _ ->
            0


todayStr : Shared -> String
todayStr shared =
    isoDate shared.now


daysAgo : Shared -> Int -> String
daysAgo shared n =
    isoDate (shared.now - (n - 1) * 86400000)



-- MODEL


type Remote
    = Idle
    | Loading
    | Failed String
    | Loaded Analysis


type alias Model =
    { deviceId : Maybe String
    , fromDate : String
    , toDate : String
    , data : Remote
    , token : Int
    , scenSelected : List String
    , simDates : List String
    , battery : Float
    , panels : Float
    , consumption : Float
    , inverterSelf : Float
    , debounced : { battery : Float, panels : Float, consumption : Float, inverterSelf : Float }
    , debounceToken : Int
    }


cloudDevice : Shared -> Maybe Device
cloudDevice shared =
    shared.devices
        |> List.filter (\d -> d.kind == "felicity_inverter" && Api.connString "type" d == Just "fsolar_cloud")
        |> List.head


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        model =
            { deviceId = Nothing
            , fromDate = daysAgo shared 30
            , toDate = todayStr shared
            , data = Idle
            , token = 0
            , scenSelected = [ "worstCase" ]
            , simDates = []
            , battery = 0
            , panels = 0
            , consumption = 0
            , inverterSelf = 100
            , debounced = { battery = 0, panels = 0, consumption = 0, inverterSelf = 100 }
            , debounceToken = 0
            }
    in
    case cloudDevice shared of
        Just d ->
            load { model | deviceId = Just d.id }

        Nothing ->
            ( model, Cmd.none )


load : Model -> ( Model, Cmd Msg )
load model =
    case model.deviceId of
        Just id ->
            let
                tok =
                    model.token + 1
            in
            ( { model | data = Loading, token = tok }
            , Api.getJson ("/api/devices/" ++ id ++ "/solar-analysis?from=" ++ model.fromDate ++ "&to=" ++ model.toDate) analysisDecoder (Loaded_ tok)
            )

        Nothing ->
            ( model, Cmd.none )



-- UPDATE


type Msg
    = CheckDevice
    | Loaded_ Int (Result Http.Error Analysis)
    | Preset Int
    | FromDate String
    | ToDate String
    | ToggleScenario String
    | ToggleDate String
    | SimPreset String
    | SimAll
    | Slider String String
    | Debounced Int


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    let
        noFx ( m, c ) =
            ( m, c, [] )
    in
    case msg of
        CheckDevice ->
            case ( model.deviceId, cloudDevice shared ) of
                ( Nothing, Just d ) ->
                    noFx (load { model | deviceId = Just d.id })

                _ ->
                    ( model, Cmd.none, [] )

        Loaded_ tok res ->
            if tok /= model.token then
                ( model, Cmd.none, [] )

            else
                case res of
                    Ok a ->
                        ( { model | data = Loaded a, simDates = List.map .date a.weekTimelines }, Cmd.none, [] )

                    Err e ->
                        ( { model | data = Failed (Api.errorMessage e) }, Cmd.none, [] )

        Preset days ->
            noFx (load { model | fromDate = daysAgo shared days, toDate = todayStr shared })

        FromDate d ->
            noFx (load { model | fromDate = d })

        ToDate d ->
            noFx (load { model | toDate = d })

        ToggleScenario key ->
            ( { model
                | scenSelected =
                    if List.member key model.scenSelected then
                        List.filter (\k -> k /= key) model.scenSelected

                    else if List.length model.scenSelected >= 3 then
                        List.drop 1 model.scenSelected ++ [ key ]

                    else
                        model.scenSelected ++ [ key ]
              }
            , Cmd.none
            , []
            )

        ToggleDate date ->
            ( { model
                | simDates =
                    if List.member date model.simDates then
                        if List.length model.simDates > 1 then
                            List.filter (\x -> x /= date) model.simDates

                        else
                            model.simDates

                    else
                        model.simDates ++ [ date ]
              }
            , Cmd.none
            , []
            )

        SimPreset key ->
            case model.data of
                Loaded a ->
                    case a.scenarios |> Maybe.andThen (Dict.get key) of
                        Just sc ->
                            ( { model | simDates = [ sc.date ] }, Cmd.none, [] )

                        Nothing ->
                            ( model, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        SimAll ->
            case model.data of
                Loaded a ->
                    ( { model | simDates = List.map .date a.weekTimelines }, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        Slider which raw ->
            let
                v =
                    String.toFloat raw |> Maybe.withDefault 0

                m =
                    case which of
                        "battery" ->
                            { model | battery = v }

                        "panels" ->
                            { model | panels = v }

                        "consumption" ->
                            { model | consumption = v }

                        _ ->
                            { model | inverterSelf = v }

                tok =
                    model.debounceToken + 1
            in
            ( { m | debounceToken = tok }, Process.sleep 150 |> Task.perform (\_ -> Debounced tok), [] )

        Debounced tok ->
            if tok /= model.debounceToken then
                ( model, Cmd.none, [] )

            else
                ( { model | debounced = { battery = model.battery, panels = model.panels, consumption = model.consumption, inverterSelf = model.inverterSelf } }, Cmd.none, [] )


subscriptions : Shared -> Model -> Sub Msg
subscriptions shared model =
    if model.deviceId == Nothing && cloudDevice shared /= Nothing then
        Time.every 100 (\_ -> CheckDevice)

    else
        Sub.none


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    div []
        [ PlannerTabs.view shared False
        , case cloudDevice shared of
            Nothing ->
                div [ class "loading" ]
                    [ text "No Felicity cloud device configured. Add one in Devices."
                    , Html.p [] [ Html.a [ HA.href "/planner/off-grid", testid "planner-offgrid-cta" ] [ text "🌱 Planning a new system? Try Off-grid Start →" ] ]
                    ]

            Just _ ->
                planner shared model
        ]


activePreset : Shared -> Model -> String
activePreset shared model =
    if model.toDate /= todayStr shared then
        "custom"

    else
        case daysBetween model.fromDate model.toDate of
            7 ->
                "7d"

            14 ->
                "14d"

            30 ->
                "30d"

            _ ->
                "custom"


planner : Shared -> Model -> Html Msg
planner shared model =
    let
        active =
            activePreset shared model
    in
    div [ class "sp-container", testid "solar-planner" ]
        (div [ class "sp-header" ]
            [ span [ class "chart-title" ] [ text "Solar Setup Planner" ]
            , div [ class "sp-date-controls" ]
                [ div [ class "time-selector", testid "sp-range" ]
                    (List.map
                        (\( key, days ) ->
                            button
                                [ testid ("sp-range-" ++ key)
                                , class
                                    ("time-btn "
                                        ++ (if active == key then
                                                "active"

                                            else
                                                ""
                                           )
                                    )
                                , onClick (Preset days)
                                ]
                                [ text key ]
                        )
                        [ ( "7d", 7 ), ( "14d", 14 ), ( "30d", 30 ) ]
                    )
                , div [ class "sp-date-pickers" ]
                    [ input [ type_ "date", class "dm-input sp-date-input", testid "sp-date-from", value model.fromDate, HA.max model.toDate, onInput FromDate ] []
                    , span [ class "sp-date-separator" ] [ text "to" ]
                    , input [ type_ "date", class "dm-input sp-date-input", testid "sp-date-to", value model.toDate, HA.min model.fromDate, HA.max (todayStr shared), onInput ToDate ] []
                    ]
                ]
            ]
            :: (case model.data of
                    Loaded a ->
                        if a.analyzedDays == 0 then
                            [ div [ class "loading" ] [ text "No historical data available" ] ]

                        else
                            content shared model a

                    Failed err ->
                        [ div [ class "loading", style "color" "var(--accent-load)" ] [ text err ] ]

                    _ ->
                        [ div [ class "loading" ] [ text ("Analyzing " ++ String.fromInt (daysBetween model.fromDate model.toDate) ++ " days of data...") ] ]
               )
        )


content : Shared -> Model -> Analysis -> List (Html Msg)
content shared model a =
    let
        worstCaseSelf =
            a.scenarios
                |> Maybe.andThen (Dict.get "worstCase")
                |> Maybe.andThen (\wc -> List.filter (\d -> d.date == wc.date) a.dailyStats |> List.head)
                |> Maybe.map .selfSufficiencyPct
    in
    (if a.analyzedDays < 7 then
        [ div [ class "sp-info-banner" ] [ text ("Limited data (" ++ String.fromInt a.analyzedDays ++ " days). Results improve with more history.") ] ]

     else
        []
    )
        ++ [ summaryGrid a ]
        ++ (case a.scenarios of
                Just sc ->
                    [ div [ class "card-title", style "margin" "20px 0 12px" ] [ text "Scenario Comparison" ]
                    , scenariosView shared model sc a.dailyStats
                    , div [ class "card-title", style "margin" "20px 0 12px" ] [ text "Upgrade Simulator" ]
                    , simulatorView shared model sc a
                    ]

                Nothing ->
                    []
           )
        ++ [ recommendations a worstCaseSelf ]



-- Summary


summaryGrid : Analysis -> Html Msg
summaryGrid a =
    let
        s =
            a.summary

        suffColor =
            if s.avgSelfSufficiency >= 80 then
                "var(--accent-battery)"

            else if s.avgSelfSufficiency >= 50 then
                "var(--accent-solar)"

            else
                "var(--accent-load)"

        card lbl val unit icon color key =
            div [ class "card", testid "sp-summary-card", attribute "data-summary-key" key, style "border-left" ("3px solid " ++ color) ]
                [ div [ class "card-title" ] [ text (icon ++ " " ++ lbl) ]
                , div [ class "card-value", style "color" color ] [ text val, span [ class "card-unit" ] [ text unit ] ]
                ]
    in
    div [ class "sp-summary-grid", testid "sp-summary-grid" ]
        [ card "Avg Production" (toFixed 1 s.avgDailyProductionKwh) "kWh/day" "☀️" "var(--accent-solar)" "avg-production"
        , card "Avg Consumption" (toFixed 1 s.avgDailyConsumptionKwh) "kWh/day" "🔌" "var(--accent-load)" "avg-consumption"
        , card "Self-Sufficiency" (jsNum s.avgSelfSufficiency) "%" "🎯" suffColor "self-sufficiency"
        , card "Grid Import" (toFixed 1 s.avgGridImportKwh) "kWh/day" "🏭" "var(--accent-grid)" "grid-import"
        , card "System Size" (toFixed 1 a.estimatedSystemKwp) "kWp" "⚡" "var(--accent-solar)" "system-size"
        , card "Excess Solar" (toFixed 1 s.avgExcessSolarKwh) "kWh/day" "🔋" "var(--accent-battery)" "excess-solar"
        ]



-- Scenarios


scenarioMeta : List ( String, String, ( String, String ) )
scenarioMeta =
    [ ( "bestProduction", "Best Production", ( "☀️", "var(--accent-solar)" ) )
    , ( "worstProduction", "Worst Production", ( "🌧️", "#64748b" ) )
    , ( "highestConsumption", "High Consumption", ( "🔥", "var(--accent-load)" ) )
    , ( "lowestConsumption", "Low Consumption", ( "🌿", "var(--accent-battery)" ) )
    , ( "worstCase", "Worst Case", ( "⛈️", "#7c3aed" ) )
    , ( "bestCase", "Best Case", ( "⭐", "#eab308" ) )
    ]


scenarioLabel : String -> String
scenarioLabel key =
    scenarioMeta |> List.filter (\( k, _, _ ) -> k == key) |> List.head |> Maybe.map (\( _, l, _ ) -> l) |> Maybe.withDefault key


at : Int -> List a -> Maybe a
at i l =
    List.drop i l |> List.head


lineColors : List String
lineColors =
    [ "#f59e0b", "#3b82f6", "#22c55e" ]


dashPatterns : List String
dashPatterns =
    [ "", "8 4", "4 2" ]


formatIndex : Int -> String
formatIndex idx =
    let
        total =
            idx * 5
    in
    pad2 (total // 60) ++ ":" ++ pad2 (modBy 60 total)


scenariosView : Shared -> Model -> Dict String DayTimeline -> List DailyStat -> Html Msg
scenariosView shared model scenarios dailyStats =
    let
        narrow =
            shared.width <= 640

        selected =
            List.filter (\k -> Dict.member k scenarios) model.scenSelected

        maxLen =
            selected |> List.filterMap (\k -> Dict.get k scenarios) |> List.map (.timeline >> List.length) |> List.maximum |> Maybe.withDefault 0

        series =
            selected
                |> List.indexedMap
                    (\i key ->
                        let
                            tl =
                                Dict.get key scenarios |> Maybe.map .timeline |> Maybe.withDefault []

                            color =
                                at (modBy 3 i) lineColors |> Maybe.withDefault "#f59e0b"

                            dash =
                                at i dashPatterns |> Maybe.withDefault ""

                            vals f =
                                List.map (f >> Just) tl ++ List.repeat (maxLen - List.length tl) Nothing

                            base =
                                Chart.lineSeries "" color []
                        in
                        [ { base | name = scenarioLabel key ++ " - PV", dash = dash, values = vals .pvElectricity }
                        , { base | name = scenarioLabel key ++ " - Load", dash = dash, width = 1, opacity = 0.6, values = vals .backupLoad }
                        ]
                    )
                |> List.concat
    in
    div []
        [ div [ class "sp-scenario-strip" ]
            (scenarioMeta
                |> List.filterMap
                    (\( key, lbl, ( icon, color ) ) ->
                        Dict.get key scenarios
                            |> Maybe.map
                                (\sc ->
                                    let
                                        isSel =
                                            List.member key model.scenSelected

                                        stats =
                                            List.filter (\d -> d.date == sc.date) dailyStats |> List.head
                                    in
                                    button
                                        [ testid "sp-scenario-card"
                                        , attribute "data-scenario-key" key
                                        , attribute "data-scenario-selected"
                                            (if isSel then
                                                "true"

                                             else
                                                "false"
                                            )
                                        , class
                                            ("sp-scenario-card "
                                                ++ (if isSel then
                                                        "selected"

                                                    else
                                                        ""
                                                   )
                                            )
                                        , style "border-left-color"
                                            (if isSel then
                                                color

                                             else
                                                "var(--border)"
                                            )
                                        , onClick (ToggleScenario key)
                                        ]
                                        ([ div [ style "font-size" "18px" ] [ text icon ]
                                         , div [ style "font-weight" "600", style "font-size" "13px" ] [ text lbl ]
                                         , div [ style "font-size" "12px", style "color" "var(--text-secondary)" ] [ text sc.date ]
                                         ]
                                            ++ (case stats of
                                                    Just st ->
                                                        [ div [ style "font-size" "11px", style "color" "var(--text-secondary)", style "margin-top" "4px" ]
                                                            [ text ("PV: " ++ toFixed 1 st.pvKwh ++ " kWh")
                                                            , br [] []
                                                            , text ("Load: " ++ toFixed 1 st.consumptionKwh ++ " kWh")
                                                            , br [] []
                                                            , text ("Self: " ++ jsNum st.selfSufficiencyPct ++ "%")
                                                            ]
                                                        ]

                                                    Nothing ->
                                                        []
                                               )
                                        )
                                )
                    )
            )
        , if List.isEmpty selected || maxLen == 0 then
            text ""

          else
            div [ style "margin-top" "16px" ]
                [ Chart.view
                    { height =
                        if narrow then
                            280

                        else
                            350
                    , count = maxLen
                    , tickEvery = 23
                    , xLabel = formatIndex
                    , series = series
                    , refLines = []
                    , rightDomain = Nothing
                    , narrow = narrow
                    }
                ]
        ]



-- Simulator


simPresets : List ( String, String, String )
simPresets =
    [ ( "worstCase", "Worst", "⛈️" ), ( "bestCase", "Best", "⭐" ), ( "bestProduction", "Top PV", "☀️" ), ( "worstProduction", "Low PV", "🌧️" ) ]


simulatorView : Shared -> Model -> Dict String DayTimeline -> Analysis -> Html Msg
simulatorView shared model scenarios a =
    let
        narrow =
            shared.width <= 640

        battKwh =
            Maybe.withDefault 0 a.currentBatteryKwh

        deb =
            model.debounced

        selectedTimelines =
            case List.filter (\d -> List.member d.date model.simDates) a.weekTimelines of
                [] ->
                    scenarioMeta
                        |> List.filterMap (\( k, _, _ ) -> Dict.get k scenarios)
                        |> List.filter (\sc -> List.member sc.date model.simDates && not (List.isEmpty sc.timeline))
                        |> List.take 1

                some ->
                    some

        dayLabels =
            List.map .date selectedTimelines

        numDays =
            List.length selectedTimelines

        isMulti =
            numDays > 1

        result =
            if List.isEmpty selectedTimelines then
                Nothing

            else
                Just (Sim.simulate selectedTimelines deb.battery deb.panels battKwh a.estimatedSystemKwp (1 + deb.consumption / 100) deb.inverterSelf)

        statsFor date =
            List.filter (\d -> d.date == date) a.dailyStats |> List.head

        slider lbl tid cls ( lo, hi, st ) v shown which =
            div [ class "sp-slider-group" ]
                [ label [ class "dm-field-label" ] [ text lbl ]
                , input
                    [ type_ "range"
                    , class ("sp-slider " ++ cls)
                    , testid tid
                    , HA.min lo
                    , HA.max hi
                    , step st
                    , value (jsNum v)
                    , onInput (Slider which)
                    ]
                    []
                , span [ class "sp-slider-value" ] [ text shown ]
                ]

        multiTick idx =
            let
                dayIdx =
                    idx // 288

                inDay =
                    modBy 288 idx

                date =
                    at dayIdx dayLabels |> Maybe.withDefault ""
            in
            if inDay == 0 && date /= "" then
                String.dropLeft 5 date

            else if (inDay * 5) // 60 == 12 then
                "12:00"

            else
                ""
    in
    div []
        [ div [ style "margin-bottom" "12px" ]
            [ div [ style "display" "flex", style "align-items" "center", style "gap" "8px", style "margin-bottom" "8px", style "flex-wrap" "wrap" ]
                ([ span [ class "dm-field-label", style "margin" "0" ] [ text "Simulate Days" ]
                 , button [ class "dm-btn dm-btn-sm", onClick SimAll ] [ text ("All " ++ String.fromInt (List.length a.weekTimelines)) ]
                 ]
                    ++ List.map
                        (\( key, lbl, icon ) ->
                            button
                                [ class "dm-btn dm-btn-sm"
                                , onClick (SimPreset key)
                                , title (lbl ++ " (" ++ (Dict.get key scenarios |> Maybe.map .date |> Maybe.withDefault "undefined") ++ ")")
                                ]
                                [ text (icon ++ " " ++ lbl) ]
                        )
                        simPresets
                )
            , div [ class "sp-day-chips" ]
                (List.map
                    (\d ->
                        button
                            [ class
                                ("sp-day-chip "
                                    ++ (if List.member d.date model.simDates then
                                            "selected"

                                        else
                                            ""
                                       )
                                )
                            , onClick (ToggleDate d.date)
                            ]
                            (span [ class "sp-day-chip-date" ] [ text (String.dropLeft 5 d.date) ]
                                :: (case statsFor d.date of
                                        Just st ->
                                            [ span [ class "sp-day-chip-info" ] [ text (toFixed 1 st.pvKwh ++ "kWh / " ++ jsNum st.selfSufficiencyPct ++ "%") ] ]

                                        Nothing ->
                                            []
                                   )
                            )
                    )
                    a.weekTimelines
                )
            ]
        , div [ class "sp-simulator" ]
            [ div [ class "sp-simulator-controls" ]
                [ div [ class "card", style "margin-bottom" "12px" ]
                    [ div [ class "card-title" ] [ text "Current System" ]
                    , div [ style "font-size" "13px", style "margin-top" "8px" ]
                        [ text "🔋 Battery: "
                        , strong []
                            [ text
                                (if battKwh > 0 then
                                    jsNum battKwh ++ " kWh"

                                 else
                                    "None detected"
                                )
                            ]
                        , br [] []
                        , text "☀️ Panels: "
                        , strong [] [ text ("~" ++ jsNum a.estimatedSystemKwp ++ " kWp") ]
                        ]
                    ]
                , slider "Additional Battery" "sp-slider-battery" "sp-slider-battery" ( "0", "50", "1" ) model.battery ("+" ++ jsNum model.battery ++ " kWh") "battery"
                , slider "Additional Panels" "sp-slider-panels" "sp-slider-solar" ( "0", "20", "0.5" ) model.panels ("+" ++ jsNum model.panels ++ " kWp") "panels"
                , slider "Consumption Change"
                    "sp-slider-consumption"
                    "sp-slider-load"
                    ( "-50", "100", "5" )
                    model.consumption
                    ((if model.consumption > 0 then
                        "+"

                      else
                        ""
                     )
                        ++ jsNum model.consumption
                        ++ "%"
                    )
                    "consumption"
                , slider "Inverter Self-Consumption" "sp-slider-inverter-self" "sp-slider-load" ( "0", "500", "10" ) model.inverterSelf (jsNum model.inverterSelf ++ " W") "inverterSelf"
                ]
            , div [ class "sp-simulator-chart" ]
                [ case result of
                    Just r ->
                        let
                            col f =
                                List.map (f >> Just) r.points

                            base =
                                Chart.lineSeries "" "" []
                        in
                        Chart.view
                            { height =
                                if isMulti then
                                    400

                                else
                                    350
                            , count = List.length r.points
                            , tickEvery =
                                if isMulti then
                                    Basics.max 71 ((numDays * 288) // 14)

                                else
                                    23
                            , xLabel =
                                if isMulti then
                                    multiTick

                                else
                                    formatIndex
                            , series =
                                [ { base | name = "Consumption", color = "#ef4444", width = 2, values = col .consumption }
                                , { base | name = "PV Production", color = "#f59e0b", width = 2, values = col .simPv }
                                ]
                                    ++ (if isMulti then
                                            []

                                        else
                                            [ { base | name = "Original PV", color = "#f59e0b", dash = "6 3", opacity = 0.3, width = 1, values = col .origPv } ]
                                       )
                                    ++ [ { base | name = "Grid Import", color = "#3b82f6", width = 1.5, values = col .simGridImport }
                                       , { base | name = "Battery +chg/-dchg", color = "#22c55e", width = 1.5, area = True, values = col .batteryPower }
                                       , { base | name = "Battery SOC", color = "#a855f7", width = 1.5, area = True, right = True, values = col .batterySoc }
                                       ]
                            , refLines =
                                if isMulti then
                                    List.range 1 (numDays - 1) |> List.map (\i -> i * 288)

                                else
                                    []
                            , rightDomain = Just ( 0, 100 )
                            , narrow = narrow
                            }

                    Nothing ->
                        text ""
                ]
            ]
        , case result of
            Just r ->
                let
                    imp =
                        r.impact

                    card key title_ val unit color extra =
                        div [ class "card", testid "sp-impact-card", attribute "data-impact-key" key ]
                            ([ div [ class "card-title" ] [ text title_ ]
                             , div [ class "card-value", style "color" color ] [ text val, span [ class "card-unit" ] [ text unit ] ]
                             ]
                                ++ (if extra == "" then
                                        []

                                    else
                                        [ div [ style "font-size" "11px", style "color" "var(--text-secondary)", style "margin-top" "4px" ] [ text extra ] ]
                                   )
                            )

                    hoursTotal =
                        numDays * 24
                in
                div [ class "sp-impact-grid", testid "sp-impact-grid" ]
                    [ card "grid-reduction" "Grid Reduction" (String.fromInt imp.gridReduction) "%" "var(--accent-grid)" ""
                    , card "self-sufficiency" "Self-Sufficiency" (String.fromInt imp.selfSufficiency) "%" "var(--accent-battery)" ("was " ++ String.fromInt imp.origSelfSufficiency ++ "%")
                    , card "battery-cycled" "Battery Cycled" (String.fromInt imp.batteryUtilization) "%" "var(--accent-solar)" (jsNum imp.batteryChargedKwh ++ " in / " ++ jsNum imp.batteryDischargedKwh ++ " out kWh")
                    , card "grid-free"
                        "Grid-Free"
                        (jsNum imp.hoursIndependent)
                        "h"
                        "#7c3aed"
                        ("of " ++ String.fromInt hoursTotal ++ "h (" ++ String.fromInt (round (imp.hoursIndependent / toFloat hoursTotal * 100)) ++ "%)")
                    ]

            Nothing ->
                text ""
        ]



-- Recommendations


recommendations : Analysis -> Maybe Float -> Html Msg
recommendations a worstCaseSelf =
    let
        s =
            a.summary

        batteryRec =
            if s.avgExcessSolarKwh > 0 then
                Just (toFloat (round (s.avgExcessSolarKwh * 0.8 * 10)) / 10)

            else
                Nothing

        capturePercent =
            case batteryRec of
                Just br_ ->
                    if s.avgExcessSolarKwh > 0 && br_ /= 0 then
                        Just (Basics.min 100 (round (br_ / s.avgExcessSolarKwh * 100)))

                    else
                        Nothing

                Nothing ->
                    Nothing

        deficit =
            s.avgDailyConsumptionKwh - s.avgDailyProductionKwh

        perKwp =
            if a.estimatedSystemKwp > 0 then
                s.avgDailyProductionKwh / a.estimatedSystemKwp

            else
                0

        panelRec =
            if s.avgSelfSufficiency < 90 && deficit > 0 && perKwp > 0 then
                Just (toFloat (round (deficit / perKwp * 10)) / 10)

            else
                Nothing

        nonZero m =
            case m of
                Just x ->
                    if x /= 0 then
                        Just x

                    else
                        Nothing

                Nothing ->
                    Nothing

        rec color icon title_ body =
            div [ class "sp-recommendation", testid "sp-recommendation", style "border-left-color" color ]
                [ div [ style "font-size" "20px", style "margin-bottom" "4px" ] [ text icon ]
                , div []
                    [ strong [] [ text title_ ]
                    , p [ style "font-size" "13px", style "color" "var(--text-secondary)", style "margin" "4px 0 0" ] [ text body ]
                    ]
                ]
    in
    div [ style "display" "flex", style "flex-direction" "column", style "gap" "12px", style "margin-top" "16px" ]
        ([ div [ class "card-title" ] [ text "Recommendations" ] ]
            ++ (case batteryRec of
                    Just b ->
                        [ rec "var(--accent-battery)"
                            "🔋"
                            "Battery Storage"
                            ("Adding ~"
                                ++ jsNum b
                                ++ " kWh of battery would capture ~"
                                ++ (capturePercent |> Maybe.map String.fromInt |> Maybe.withDefault "null")
                                ++ "% of your daily excess solar ("
                                ++ toFixed 1 s.avgExcessSolarKwh
                                ++ " kWh/day)."
                                ++ (case nonZero a.currentBatteryKwh of
                                        Just c ->
                                            " Current: " ++ jsNum c ++ " kWh."

                                        Nothing ->
                                            ""
                                   )
                            )
                        ]

                    Nothing ->
                        []
               )
            ++ (case panelRec of
                    Just pr ->
                        [ rec "var(--accent-solar)"
                            "☀️"
                            "Additional Panels"
                            ("Adding ~"
                                ++ jsNum pr
                                ++ " kWp would cover your average daily deficit of "
                                ++ toFixed 1 deficit
                                ++ " kWh. Current system: ~"
                                ++ jsNum a.estimatedSystemKwp
                                ++ " kWp producing "
                                ++ toFixed 1 s.avgDailyProductionKwh
                                ++ " kWh/day."
                            )
                        ]

                    Nothing ->
                        []
               )
            ++ [ rec "#7c3aed"
                    "⚡"
                    "Combined Upgrade"
                    ((case ( nonZero batteryRec, nonZero panelRec ) of
                        ( Just b, Just pr ) ->
                            "With +" ++ jsNum b ++ " kWh battery and +" ++ jsNum pr ++ " kWp panels, you could reach near 100% self-sufficiency on average days."

                        ( Just b, Nothing ) ->
                            "Adding " ++ jsNum b ++ " kWh of storage alone could significantly reduce your grid dependency."

                        ( Nothing, Just pr ) ->
                            "Adding " ++ jsNum pr ++ " kWp of panels alone would help close your production gap."

                        ( Nothing, Nothing ) ->
                            "Your system is performing well! Current self-sufficiency: " ++ jsNum s.avgSelfSufficiency ++ "%."
                     )
                        ++ (case worstCaseSelf of
                                Just w ->
                                    " Worst case self-sufficiency: " ++ jsNum w ++ "%."

                                Nothing ->
                                    ""
                           )
                    )
               ]
        )
