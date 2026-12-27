module Pages.Safety exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| The Safety page (/safety): a status hero (the all-clear/alarm line and one
tile each for gas, smoke and temperatures), the gas and smoke detectors side
by side, and every temperature NunSolar reads, with the Telegram alerts that watch
them. The detectors (Tuya `rqbj` gas + CO, `ywbj` smoke) are read through
their cloud event logs, so every alarm is in the history. One button per
detector turns on its missing alerts; a temperature alert is set, changed or
removed in place. The rules come from /api/rules and are read again after
every change. Pure logic lives in `Pages.Safety.Model`.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, article, b, button, details, div, form, h1, h2, h3, h4, header, i, input, label, li, ol, p, section, small, span, strong, summary, table, tbody, td, text, th, thead, tr, ul)
import Html.Attributes exposing (attribute, autofocus, class, colspan, disabled, property, step, style, title, type_, value)
import Html.Events exposing (onClick, onInput, onSubmit)
import Http
import I18n exposing (Locale(..))
import Json.Decode as D
import Json.Encode as E
import Pages.Safety.Model as M exposing (GasState, Level(..), Rule, SmokeState, TempRow)
import Shared exposing (Effect, Event, Shared, testid)
import Svg
import Svg.Attributes as SA
import Task exposing (Task)
import Time
import TimeFmt
import Ui.CentralFmt exposing (toFixed)
import Url


type History
    = Loaded (List M.AlarmStart)
    | Failed


type alias Model =
    { rules : Maybe (List Rule)
    , rulesError : Bool
    , busy : Bool
    , notice : Maybe ( Bool, String ) -- (ok, text)
    , history : Dict String History -- "deviceId|metric"
    , historyKey : String
    , editing : Dict String String -- temperature row key → limit being typed
    }


type Msg
    = GotRules (Result Http.Error (List Rule))
    | Tick Time.Posix
    | GotHistory String String (Result Http.Error (List ( Int, Float )))
    | CreateSmoke SmokeState (List String)
    | CreateGas GasState (List String)
    | Done String (Result Http.Error ())
    | StartEdit TempRow
    | EditText String String
    | CancelEdit String
    | SaveLimit TempRow Float
    | RemoveLimit TempRow


day : Int
day =
    24 * 3600000


loadRules : Cmd Msg
loadRules =
    Api.getJson "/api/rules" (D.list M.ruleDecoder) GotRules


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        model =
            { rules = Nothing, rulesError = False, busy = False, notice = Nothing, history = Dict.empty, historyKey = "", editing = Dict.empty }

        ( withHistory, historyCmd ) =
            refreshHistory shared model
    in
    ( withHistory, Cmd.batch [ loadRules, historyCmd ] )



-- DERIVED


type alias Derived =
    { smoke : List SmokeState
    , gas : List GasState
    , temps : List TempRow
    , sum : M.Overall
    }


derive : Shared -> Model -> Derived
derive shared model =
    let
        smoke =
            shared.devices |> List.filter (M.isSmokeDetector shared.readings) |> List.map (M.smokeState shared.readings shared.now)

        gas =
            shared.devices |> List.filter (M.isGasDetector shared.readings) |> List.map (M.gasState shared.readings shared.now)

        temps =
            M.tempRows shared.devices shared.readings (Maybe.withDefault [] model.rules) shared.now
    in
    { smoke = smoke, gas = gas, temps = temps, sum = M.overall smoke temps gas }


{-| (device, metric) of every alarm history the page shows.
-}
historySources : Shared -> List ( String, String )
historySources shared =
    List.concat
        [ shared.devices |> List.filter (M.isGasDetector shared.readings) |> List.concatMap (\d -> [ ( d.id, "gas_alarm" ), ( d.id, "co_alarm" ) ])
        , shared.devices |> List.filter (M.isSmokeDetector shared.readings) |> List.map (\d -> ( d.id, "smoke_alarm" ))
        ]


{-| Reads the 30-day alarm histories again when the detectors change or a new alarm comes in.
-}
refreshHistory : Shared -> Model -> ( Model, Cmd Msg )
refreshHistory shared model =
    let
        d =
            derive shared model

        newestAlarm =
            List.maximum
                (0
                    :: List.filterMap .lastAlarmAt d.smoke
                    ++ List.filterMap .lastGasAlarmAt d.gas
                    ++ List.filterMap .lastCoAlarmAt d.gas
                )
                |> Maybe.withDefault 0

        sources =
            historySources shared

        key =
            (sources |> List.map (\( i, m ) -> i ++ "|" ++ m) |> String.join ",") ++ "#" ++ String.fromFloat newestAlarm
    in
    if key == model.historyKey || List.isEmpty sources then
        ( model, Cmd.none )

    else
        ( { model | historyKey = key }
        , sources |> List.map (\( i, m ) -> fetchHistory shared.now i m) |> Cmd.batch
        )


fetchHistory : Int -> String -> String -> Cmd Msg
fetchHistory now deviceId metric =
    let
        url =
            "/api/devices/"
                ++ Url.percentEncode deviceId
                ++ "/readings?metric="
                ++ metric
                ++ "&from="
                ++ String.fromInt (now - 30 * day)
                ++ "&to="
                ++ String.fromInt now
                ++ "&limit=5000"
    in
    Api.getJson url (D.list (D.map2 Tuple.pair (D.field "timestamp" D.int) (D.field "value" D.float))) (GotHistory deviceId metric)


{-| The device's alarms, newest first; Nothing while loading.
-}
deviceHistory : Model -> String -> List String -> Maybe History
deviceHistory model deviceId metrics =
    let
        parts =
            List.map (\m -> Dict.get (deviceId ++ "|" ++ m) model.history) metrics
    in
    if List.any ((==) (Just Failed)) parts then
        Just Failed

    else if List.any ((==) Nothing) parts then
        Nothing

    else
        parts
            |> List.concatMap
                (\h ->
                    case h of
                        Just (Loaded l) ->
                            l

                        _ ->
                            []
                )
            |> List.sortBy (\a -> -a.at)
            |> Loaded
            |> Just



-- UPDATE


{-| One rule call as a task (several are chained by the alert buttons).
-}
ruleCall : String -> String -> Maybe E.Value -> Task Http.Error ()
ruleCall method url body =
    Http.task
        { method = method
        , headers = []
        , url = url
        , body = body |> Maybe.map Http.jsonBody |> Maybe.withDefault Http.emptyBody
        , resolver =
            Http.stringResolver
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ _ ->
                            Ok ()

                        Http.BadStatus_ meta b ->
                            case D.decodeString (D.field "error" D.string) b of
                                Ok m ->
                                    Err (Http.BadBody m)

                                Err _ ->
                                    Err (Http.BadStatus meta.statusCode)

                        Http.Timeout_ ->
                            Err Http.Timeout

                        Http.NetworkError_ ->
                            Err Http.NetworkError

                        Http.BadUrl_ u ->
                            Err (Http.BadUrl u)
                )
        , timeout = Just 30000
        }


createRule : E.Value -> Task Http.Error ()
createRule body =
    ruleCall "POST" "/api/rules" (Just body)


updateRule : String -> E.Value -> Task Http.Error ()
updateRule id body =
    ruleCall "PUT" ("/api/rules/" ++ Url.percentEncode id) (Just body)


enable : String -> Task Http.Error ()
enable id =
    updateRule id (E.object [ ( "enabled", E.bool True ) ])


run : Model -> Task Http.Error () -> String -> ( Model, Cmd Msg, List Effect )
run model work okText =
    ( { model | busy = True, notice = Nothing }, Task.attempt (Done okText) work, [] )


rowLabel : Shared -> TempRow -> String
rowLabel shared row =
    Shared.t shared row.label
        ++ (case row.unit of
                Just n ->
                    " " ++ String.fromInt n

                Nothing ->
                    ""
           )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    let
        tv =
            Shared.tv shared

        rules =
            Maybe.withDefault [] model.rules
    in
    case msg of
        GotRules (Ok r) ->
            ( { model | rules = Just r, rulesError = False }, Cmd.none, [] )

        GotRules (Err _) ->
            ( { model | rulesError = True }, Cmd.none, [] )

        Tick _ ->
            let
                ( m, cmd ) =
                    refreshHistory shared model
            in
            ( m, cmd, [] )

        GotHistory deviceId metric result ->
            let
                h =
                    case result of
                        Ok rows ->
                            Loaded (M.alarmStarts metric rows)

                        Err _ ->
                            Failed
            in
            ( { model | history = Dict.insert (deviceId ++ "|" ++ metric) h model.history }, Cmd.none, [] )

        CreateSmoke s kinds ->
            let
                vars =
                    [ ( "device", s.device.name ) ]

                one kind =
                    case M.smokeRule rules kind s.device.id of
                        Just existing ->
                            enable existing.id

                        Nothing ->
                            createRule
                                (M.buildSmokeRule kind
                                    s.device.id
                                    { name = tv ("safety.rule." ++ kind ++ ".name") vars, message = tv ("safety.rule." ++ kind ++ ".message") vars }
                                )
            in
            run model (kinds |> List.map one |> Task.sequence |> Task.map (\_ -> ())) (tv "safety.alertsCreated" [ ( "n", String.fromInt (List.length kinds) ) ])

        CreateGas g kinds ->
            let
                vars =
                    [ ( "device", g.device.name ), ( "v", String.fromFloat M.gasWarnLel ) ]

                one kind =
                    case M.gasRule rules kind g.device.id of
                        Just existing ->
                            enable existing.id

                        Nothing ->
                            createRule
                                (M.buildGasRule kind
                                    g.device.id
                                    { name = tv ("safety.rule.gas." ++ kind ++ ".name") vars, message = tv ("safety.rule.gas." ++ kind ++ ".message") vars }
                                )
            in
            run model (kinds |> List.map one |> Task.sequence |> Task.map (\_ -> ())) (tv "safety.alertsCreated" [ ( "n", String.fromInt (List.length kinds) ) ])

        Done okText result ->
            ( { model
                | busy = False
                , notice =
                    Just
                        (case result of
                            Ok () ->
                                ( True, okText )

                            Err e ->
                                ( False, tv "safety.saveFailed" [ ( "error", Api.errorMessage e ) ] )
                        )
              }
            , loadRules
            , []
            )

        StartEdit row ->
            ( { model | editing = Dict.insert row.key (String.fromFloat (Maybe.withDefault row.suggested row.limit)) model.editing }, Cmd.none, [] )

        EditText key txt ->
            ( { model | editing = Dict.insert key txt model.editing }, Cmd.none, [] )

        CancelEdit key ->
            ( { model | editing = Dict.remove key model.editing }, Cmd.none, [] )

        SaveLimit row limit ->
            let
                what =
                    rowLabel shared row

                v =
                    String.fromFloat limit

                body =
                    M.buildLimitRule row
                        limit
                        { name = tv "safety.rule.temp.name" [ ( "device", row.device.name ), ( "what", what ), ( "v", v ) ]
                        , message = tv "safety.rule.temp.message" [ ( "what", what ), ( "v", v ) ]
                        }

                work =
                    case row.rule of
                        Just r ->
                            updateRule r.id body

                        Nothing ->
                            createRule body
            in
            run { model | editing = Dict.remove row.key model.editing } work (tv "safety.limitSaved" [ ( "v", v ) ])

        RemoveLimit row ->
            case row.rule of
                Just r ->
                    run model (ruleCall "DELETE" ("/api/rules/" ++ Url.percentEncode r.id) Nothing) (Shared.t shared "safety.limitRemoved")

                Nothing ->
                    ( model, Cmd.none, [] )


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Time.every 1000 Tick


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


{-| `toLocaleString(locale, {day, month, hour, minute: 2-digit})`.
-}
whenText : Shared -> Int -> String
whenText shared ms =
    let
        p =
            TimeFmt.parts (TimeFmt.zoneFor shared.timezone shared.zone) ms
    in
    case shared.i18n.locale of
        PtBR ->
            p.day ++ "/" ++ p.month ++ ", " ++ p.hour ++ ":" ++ p.minute

        En ->
            let
                h =
                    Maybe.withDefault 0 (String.toInt p.hour)

                h12 =
                    if modBy 12 h == 0 then
                        12

                    else
                        modBy 12 h
            in
            p.month
                ++ "/"
                ++ p.day
                ++ ", "
                ++ String.padLeft 2 '0' (String.fromInt h12)
                ++ ":"
                ++ p.minute
                ++ (if h < 12 then
                        " AM"

                    else
                        " PM"
                   )


ago : Shared -> Int -> String
ago shared t =
    Shared.tv shared "safety.ago" [ ( "ago", M.fmtAgo (shared.now - t) ) ]


num : Float -> String
num =
    String.fromFloat


icon : List (Svg.Svg msg) -> Html msg
icon paths =
    Svg.svg [ SA.viewBox "0 0 24 24", attribute "aria-hidden" "true", SA.class "sf-icon" ] paths


smokeIcon : Html msg
smokeIcon =
    icon [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "9" ] [], Svg.circle [ SA.cx "12", SA.cy "12", SA.r "3" ] [] ]


gasIcon : Html msg
gasIcon =
    icon [ Svg.path [ SA.d "M12 3c3 4 6 7 6 11a6 6 0 0 1-12 0c0-2 1-4 2-5 0 2 1 3 2 3 0-3 1-6 2-9z" ] [] ]


thermoIcon : Html msg
thermoIcon =
    icon [ Svg.path [ SA.d "M10 4a2 2 0 0 1 4 0v10a4 4 0 1 1-4 0z" ] [], Svg.path [ SA.d "M12 9v7" ] [] ]


heroIcon : Level -> Html msg
heroIcon level =
    Svg.svg [ SA.viewBox "0 0 24 24", attribute "aria-hidden" "true", SA.class "sf-hero-icon" ]
        (Svg.path [ SA.d "M12 2.5 4 5.5v6c0 5 3.4 8.7 8 10 4.6-1.3 8-5 8-10v-6z" ] []
            :: (if level == Clear then
                    [ Svg.path [ SA.d "m8.5 12 2.5 2.5 4.5-5" ] [] ]

                else
                    [ Svg.path [ SA.d "M12 7.5v6" ] [], Svg.path [ SA.d "M12 16.5v.5" ] [] ]
               )
        )


type alias Check msg =
    { label : String
    , value : List (Html msg)
    , testid : String
    , bad : Bool
    , unknown : Bool -- the value is "—": no data yet
    }


{-| A check whose value is plain text ("—" means unknown).
-}
textCheck : String -> String -> String -> Bool -> Check msg
textCheck label tid v bad =
    { label = label, value = [ text v ], testid = tid, bad = bad, unknown = v == "—" }


checks : List (Check msg) -> Html msg
checks items =
    ul [ class "sf-checks" ]
        (items
            |> List.map
                (\c ->
                    li
                        [ class
                            (if c.bad then
                                "is-bad"

                             else if c.unknown then
                                "is-unknown"

                             else
                                ""
                            )
                        ]
                        [ span [ class "sf-check-ico", attribute "aria-hidden" "true" ]
                            [ text
                                (if c.bad then
                                    "!"

                                 else if c.unknown then
                                    "?"

                                 else
                                    "✓"
                                )
                            ]
                        , span [ class "sf-check-label" ] [ text c.label ]
                        , span [ class "sf-check-value", testid c.testid ] c.value
                        ]
                )
        )


cardHead : Html msg -> String -> String -> String -> Level -> String -> String -> Bool -> Html msg
cardHead ico name status statusTid level reportTid report reportBad =
    header [ class "sf-card-head" ]
        [ span [ class "sf-icon-wrap" ] [ ico ]
        , div [ class "sf-card-title" ]
            [ h3 [] [ text name ]
            , strong
                ([ class "sf-status", testid statusTid ]
                    ++ (if level == Alarm then
                            [ attribute "role" "alert" ]

                        else
                            []
                       )
                )
                [ text status ]
            ]
        , span
            [ class
                ("sf-report"
                    ++ (if reportBad then
                            " is-bad"

                        else
                            ""
                       )
                )
            , testid reportTid
            ]
            [ text report ]
        ]


historySection : Shared -> String -> String -> String -> Maybe History -> (M.AlarmStart -> String) -> Html msg
historySection shared tid titleKey noneKey history line =
    let
        t =
            Shared.t shared

        status txt =
            span [ class "sf-muted" ] [ text txt ]

        ( note, list ) =
            case history of
                Nothing ->
                    ( status "…", [] )

                Just Failed ->
                    ( status (t "safety.smoke.historyError"), [] )

                Just (Loaded []) ->
                    ( status (t noneKey), [] )

                Just (Loaded l) ->
                    ( text "", [ ol [] (List.take 8 l |> List.map (\h -> li [] [ text (line h) ])) ] )
    in
    section [ class "sf-history", testid tid ]
        (div [ class "sf-history-head" ] [ h4 [] [ text (t titleKey) ], note ] :: list)


{-| The Telegram alerts folded into one line ("7 of 7 on"); open by itself while some are off.
-}
alertsSection : Shared -> Model -> String -> String -> String -> List ( String, Maybe Rule, String ) -> Msg -> Html Msg
alertsSection shared model tid countTid createTid alerts onCreate =
    let
        n =
            List.length alerts

        on =
            M.alertsOn (List.map (\( _, r, _ ) -> r) alerts)

        missing =
            n - on
    in
    div [ class "sf-alerts-wrap" ]
        [ details
            [ class
                ("sf-alerts"
                    ++ (if missing > 0 then
                            " is-missing"

                        else
                            ""
                       )
                )
            , testid tid
            , property "open" (E.bool (missing > 0))
            ]
            [ summary []
                [ span [ class "sf-alerts-dot", attribute "aria-hidden" "true" ] []
                , span [] [ text (Shared.t shared "safety.alertsTitle") ]
                , b [ testid countTid ] [ text (Shared.tv shared "safety.alertsOn" [ ( "on", String.fromInt on ), ( "n", String.fromInt n ) ]) ]
                ]
            , ul []
                (alerts
                    |> List.map
                        (\( itemTid, rule, label ) ->
                            let
                                isOn =
                                    rule |> Maybe.map .enabled |> Maybe.withDefault False
                            in
                            li [ testid itemTid, attribute "data-on" (if isOn then "1" else "0") ]
                                [ span [ class (if isOn then "sf-on" else "sf-off"), attribute "aria-hidden" "true" ] [ text (if isOn then "●" else "○") ]
                                , text label
                                ]
                        )
                )
            ]
        , if missing == 0 then
            text ""

          else
            button [ type_ "button", class "sf-btn", disabled (model.busy || model.rules == Nothing), onClick onCreate, testid createTid ]
                [ text (Shared.tv shared "safety.alertsCreate" [ ( "n", String.fromInt missing ) ]) ]
        ]


missingKinds : List ( String, Maybe Rule ) -> List String
missingKinds =
    List.filter (\( _, r ) -> r |> Maybe.map (.enabled >> not) |> Maybe.withDefault True) >> List.map Tuple.first


smokeStatus : Shared -> SmokeState -> String
smokeStatus shared s =
    case s.level of
        Alarm ->
            Shared.t shared "safety.smoke.alarm"

        Unknown ->
            Shared.t shared "safety.smoke.unknown"

        _ ->
            Shared.t shared "safety.smoke.clear"


gasStatus : Shared -> GasState -> String
gasStatus shared g =
    let
        t =
            Shared.t shared
    in
    if g.gasAlarm == Just True then
        t "safety.gas.alarm"

    else if g.coAlarm == Just True then
        t "safety.gas.coAlarm"

    else if g.level == Unknown then
        t "safety.gas.unknown"

    else if g.online == Just False then
        t "safety.gas.offline"

    else if g.preheat then
        t "safety.gas.preheat"

    else if (g.gasLevel |> Maybe.map ((/=) 0) |> Maybe.withDefault False) then
        Shared.tv shared "safety.gas.some" [ ( "v", g.gasLevel |> Maybe.map num |> Maybe.withDefault "" ) ]

    else
        t "safety.gas.clear"


reportText : Shared -> Maybe Int -> String
reportText shared at =
    at |> Maybe.map (ago shared) |> Maybe.withDefault (Shared.t shared "safety.smoke.never")


smokeCard : Shared -> Model -> SmokeState -> Html Msg
smokeCard shared model s =
    let
        t =
            Shared.t shared

        id =
            s.device.id

        rules =
            Maybe.withDefault [] model.rules

        battery =
            case s.battery of
                Nothing ->
                    "—"

                Just bat ->
                    if bat == 1 then
                        t "safety.smoke.battery.low"

                    else if bat == 2 then
                        t "safety.smoke.battery.middle"

                    else
                        t "safety.smoke.battery.high"

        alerts =
            M.smokeAlertKinds |> List.map (\k -> ( k, M.smokeRule rules k id ))

        yesNo cond yes no =
            case cond of
                Nothing ->
                    "—"

                Just True ->
                    t yes

                Just False ->
                    t no

        faulty =
            Maybe.map ((/=) 0) s.fault
    in
    article [ class ("sf-card sf-" ++ M.levelName s.level), testid ("sf-smoke-" ++ id), attribute "data-level" (M.levelName s.level) ]
        [ cardHead smokeIcon s.device.name (smokeStatus shared s) ("sf-smoke-status-" ++ id) s.level ("sf-smoke-report-" ++ id) (reportText shared s.lastReportAt) (s.silent && s.lastReportAt /= Nothing)
        , checks
            [ textCheck (t "safety.smoke.batteryLabel") ("sf-smoke-battery-" ++ id) battery (s.battery == Just 1)
            , textCheck (t "safety.smoke.tamperLabel") ("sf-smoke-tamper-" ++ id) (yesNo s.tamper "safety.smoke.tamper.on" "safety.smoke.tamper.off") (s.tamper == Just True)
            , textCheck (t "safety.smoke.faultLabel") ("sf-smoke-fault-" ++ id) (yesNo faulty "safety.smoke.fault.yes" "safety.smoke.fault.no") (faulty == Just True)
            ]
        , problemsList ("sf-smoke-problems-" ++ id) (List.map t s.problems)
        , historySection shared ("sf-smoke-history-" ++ id) "safety.smoke.historyTitle" "safety.smoke.historyNone" (deviceHistory model id [ "smoke_alarm" ]) (\h -> whenText shared h.at)
        , alertsSection shared
            model
            ("sf-smoke-alerts-" ++ id)
            ("sf-alerts-count-" ++ id)
            ("sf-alerts-create-" ++ id)
            (alerts |> List.map (\( k, r ) -> ( "sf-alert-" ++ k ++ "-" ++ id, r, t ("safety.alert." ++ k) )))
            (CreateSmoke s (missingKinds alerts))
        ]


problemsList : String -> List String -> Html msg
problemsList tid problems =
    if List.isEmpty problems then
        text ""

    else
        ul [ class "sf-problems", testid tid ] (List.map (\x -> li [] [ text x ]) problems)


{-| The gas level against a 0–20 % LEL bar with the 5 % alert mark.
-}
gasGaugeView : Shared -> GasState -> Html msg
gasGaugeView shared g =
    let
        t =
            Shared.t shared

        pct =
            clamp 0 100 (Maybe.withDefault 0 g.gasLevel)

        ( fill, tone ) =
            M.gasGauge g

        scale =
            Shared.tv shared "safety.gas.scale" [ ( "v", num M.gasWarnLel ) ]
    in
    div [ class ("sf-gauge" ++ tone) ]
        [ div [ class "sf-gauge-top" ]
            [ span [ class "sf-gauge-label" ] [ text (t "safety.gas.levelLabel") ]
            , span [ class "sf-gauge-value", testid ("sf-gas-level-" ++ g.device.id) ] [ text (g.gasLevel |> Maybe.map (\v -> num v ++ " % LEL") |> Maybe.withDefault "—") ]
            ]
        , div
            [ class "sf-gauge-bar"
            , attribute "role" "meter"
            , attribute "aria-valuemin" "0"
            , attribute "aria-valuemax" "100"
            , attribute "aria-valuenow" (num pct)
            , attribute "aria-label" (t "safety.gas.levelLabel")
            ]
            [ span [ class "sf-gauge-fill", style "width" (num fill ++ "%") ] []
            , span [ class "sf-gauge-mark", style "left" (num (M.gasWarnLel / 20 * 100) ++ "%"), title scale ] []
            ]
        , div [ class "sf-gauge-scale" ] [ span [] [ text "0" ], span [] [ text scale ], span [] [ text "20 %" ] ]
        ]


gasCard : Shared -> Model -> GasState -> Html Msg
gasCard shared model g =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        id =
            g.device.id

        rules =
            Maybe.withDefault [] model.rules

        alerts =
            M.gasAlertKinds |> List.map (\k -> ( k, M.gasRule rules k id ))

        selfTest =
            case g.selfTest of
                Nothing ->
                    "—"

                Just v ->
                    if v == 1 then
                        t "safety.gas.selfTest.ok"

                    else if v == 0 then
                        t "safety.gas.selfTest.failed"

                    else
                        t "safety.gas.selfTest.running"

        faulty =
            g.fault |> Maybe.map ((/=) 0) |> Maybe.withDefault False

        -- Like the original, a check with a note after its value is never "unknown".
        co =
            { label = t "safety.gas.coLabel"
            , testid = "sf-gas-co-" ++ id
            , bad = g.coAlarm == Just True
            , unknown = False
            , value =
                [ text
                    (case g.coAlarm of
                        Nothing ->
                            "—"

                        Just True ->
                            t "safety.gas.co.alarm"

                        Just False ->
                            t "safety.gas.co.normal"
                    )
                , case g.coValue of
                    Just v ->
                        small [ title (t "safety.gas.coValueHint") ] [ text (" · " ++ tv "safety.gas.coValue" [ ( "v", num v ) ]) ]

                    Nothing ->
                        text ""
                ]
            }

        online =
            { label = t "safety.gas.onlineLabel"
            , testid = "sf-gas-online-" ++ id
            , bad = g.online == Just False || g.silent
            , unknown = False
            , value =
                [ text
                    (case g.online of
                        Nothing ->
                            "—"

                        Just True ->
                            t "safety.gas.online.yes"

                        Just False ->
                            t "safety.gas.online.no"
                    )
                , case g.onlineAt of
                    Just at ->
                        small [] [ text (" · " ++ tv "safety.gas.checked" [ ( "ago", M.fmtAgo (shared.now - at) ) ]) ]

                    Nothing ->
                        text ""
                ]
            }
    in
    article [ class ("sf-card sf-" ++ M.levelName g.level), testid ("sf-gas-" ++ id), attribute "data-level" (M.levelName g.level) ]
        [ cardHead gasIcon g.device.name (gasStatus shared g) ("sf-gas-status-" ++ id) g.level ("sf-gas-report-" ++ id) (reportText shared g.lastReportAt) g.silent
        , gasGaugeView shared g
        , checks
            [ co
            , online
            , textCheck (t "safety.gas.selfTestLabel") ("sf-gas-selftest-" ++ id) selfTest (g.selfTest == Just 0)
            , textCheck (t "safety.smoke.faultLabel")
                ("sf-gas-fault-" ++ id)
                (case g.fault of
                    Nothing ->
                        "—"

                    Just _ ->
                        if faulty then
                            t "safety.smoke.fault.yes"

                        else
                            t "safety.smoke.fault.no"
                )
                faulty
            ]
        , problemsList ("sf-gas-problems-" ++ id) (List.map (\k -> tv k [ ( "v", num (Maybe.withDefault 0 g.gasLevel) ) ]) g.problems)
        , historySection shared
            ("sf-gas-history-" ++ id)
            "safety.gas.historyTitle"
            "safety.gas.historyNone"
            (deviceHistory model id [ "gas_alarm", "co_alarm" ])
            (\h ->
                whenText shared h.at
                    ++ " · "
                    ++ t
                        (if h.metric == "co_alarm" then
                            "safety.gas.kind.co"

                         else
                            "safety.gas.kind.gas"
                        )
            )
        , alertsSection shared
            model
            ("sf-gas-alerts-" ++ id)
            ("sf-gas-alerts-count-" ++ id)
            ("sf-gas-alerts-create-" ++ id)
            (alerts |> List.map (\( k, r ) -> ( "sf-gas-alert-" ++ k ++ "-" ++ id, r, tv ("safety.gasAlert." ++ k) [ ( "v", num M.gasWarnLel ) ] )))
            (CreateGas g (missingKinds alerts))
        ]


limitCell : Shared -> Model -> TempRow -> Html Msg
limitCell shared model row =
    let
        t =
            Shared.t shared

        busy =
            model.busy || model.rules == Nothing
    in
    case Dict.get row.key model.editing of
        Just txt ->
            let
                parsed =
                    String.toFloat (String.trim (String.replace "," "." txt)) |> Maybe.andThen (\n -> if isNaN n || isInfinite n then Nothing else Just n)

                submit =
                    case parsed of
                        Just n ->
                            [ onSubmit (SaveLimit row n) ]

                        Nothing ->
                            [ Html.Events.preventDefaultOn "submit" (D.succeed ( EditText row.key txt, True )) ]
            in
            form (class "sf-limit-form" :: submit)
                [ label []
                    [ span [ class "sf-sr" ] [ text (t "safety.temp.limitLabel") ]
                    , input [ type_ "number", step "0.5", value txt, onInput (EditText row.key), autofocus True, testid ("sf-limit-input-" ++ row.key) ] []
                    ]
                , span [] [ text "°C" ]
                , button [ type_ "submit", class "sf-btn", disabled (parsed == Nothing || busy), testid ("sf-limit-save-" ++ row.key) ] [ text (t "safety.save") ]
                , button [ type_ "button", class "sf-link", onClick (CancelEdit row.key) ] [ text (t "safety.cancel") ]
                ]

        Nothing ->
            span [ class "sf-limit" ]
                (case row.limit of
                    Just l ->
                        [ span [ testid ("sf-limit-" ++ row.key) ] [ text (Shared.tv shared "safety.temp.above" [ ( "v", num l ) ]) ]
                        , button [ type_ "button", class "sf-link", onClick (StartEdit row), testid ("sf-limit-edit-" ++ row.key) ] [ text (t "safety.change") ]
                        , button [ type_ "button", class "sf-link", disabled busy, onClick (RemoveLimit row), testid ("sf-limit-remove-" ++ row.key) ] [ text (t "safety.remove") ]
                        ]

                    Nothing ->
                        [ button [ type_ "button", class "sf-link", onClick (StartEdit row), testid ("sf-limit-set-" ++ row.key) ] [ text (t "safety.temp.setAlert") ] ]
                )



tempTable : Shared -> Model -> List TempRow -> Html Msg
tempTable shared model temps =
    let
        t =
            Shared.t shared
    in
    table [ class "sf-temps" ]
        (thead [] [ tr [] [ th [] [ text (t "safety.temp.colWhere") ], th [] [ text (t "safety.temp.colNow") ], th [] [ text (t "safety.temp.colAlert") ] ] ]
            :: (M.tempGroups
                    |> List.filter (\g -> List.any (\r -> r.group == g) temps)
                    |> List.map
                        (\g ->
                            tbody [ testid ("sf-temp-group-" ++ g) ]
                                (tr [ class "sf-group" ] [ th [ colspan 3 ] [ text (t ("safety.temp.group." ++ g)) ] ]
                                    :: (temps
                                            |> List.filter (\r -> r.group == g)
                                            |> List.map
                                                (\row ->
                                                    tr [ testid ("sf-temp-" ++ row.key), attribute "data-level" row.level, class ("sf-row-" ++ row.level) ]
                                                        [ td [] [ strong [] [ text row.device.name ], small [] [ text (rowLabel shared row) ] ]
                                                        , td [ class "sf-temp-now" ]
                                                            [ span [ testid ("sf-temp-value-" ++ row.key) ] [ text (toFixed 1 row.value ++ " °C") ]
                                                            , span [ class "sf-temp-bar", attribute "aria-hidden" "true" ] [ i [ style "width" (num (M.tempBarWidth row) ++ "%") ] [] ]
                                                            , small []
                                                                [ text
                                                                    (if row.stale then
                                                                        Shared.tv shared "safety.temp.old" [ ( "ago", M.fmtAgo (shared.now - row.at) ) ]

                                                                     else if row.level == "hot" then
                                                                        t "safety.temp.hot"

                                                                     else
                                                                        ago shared row.at
                                                                    )
                                                                ]
                                                            ]
                                                        , td [] [ limitCell shared model row ]
                                                        ]
                                                )
                                       )
                                )
                        )
               )
        )


type alias Tile =
    { key : String
    , title : String
    , level : Level
    , icon : Html Msg
    , value : String
    , sub : String
    }


{-| One tile each for gas, smoke and temperatures: the worst detector's status, the hottest reading.
-}
tiles : Shared -> Derived -> List Tile
tiles shared d =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        detectors n =
            tv "safety.tile.detectors" [ ( "n", String.fromInt n ) ]

        worstGas =
            M.worst .level d.gas

        worstSmoke =
            M.worst .level d.smoke

        hot =
            List.length d.sum.hot
    in
    [ { key = "gas"
      , title = t "safety.tile.gas"
      , level = worstGas |> Maybe.map .level |> Maybe.withDefault Unknown
      , icon = gasIcon
      , value = worstGas |> Maybe.map (gasStatus shared) |> Maybe.withDefault (t "safety.tile.none")
      , sub = detectors (List.length d.gas)
      }
    , { key = "smoke"
      , title = t "safety.tile.smoke"
      , level = worstSmoke |> Maybe.map .level |> Maybe.withDefault Unknown
      , icon = smokeIcon
      , value = worstSmoke |> Maybe.map (smokeStatus shared) |> Maybe.withDefault (t "safety.tile.none")
      , sub = detectors (List.length d.smoke)
      }
    , { key = "temps"
      , title = t "safety.tile.temps"
      , level = M.tempLevel d.temps
      , icon = thermoIcon
      , value =
            if hot > 0 then
                tv "safety.tile.hot" [ ( "n", String.fromInt hot ) ]

            else
                tv "safety.tile.sensors" [ ( "n", String.fromInt (List.length d.temps) ) ]
      , sub =
            M.hottest d.temps
                |> Maybe.map (\r -> tv "safety.tile.hottest" [ ( "v", toFixed 1 r.value ), ( "where", r.device.name ) ])
                |> Maybe.withDefault "—"
      }
    ]


tileView : Tile -> Html Msg
tileView x =
    div [ class ("sf-tile sf-" ++ M.levelName x.level), testid ("sf-tile-" ++ x.key), attribute "data-level" (M.levelName x.level) ]
        [ span [ class "sf-tile-ico" ] [ x.icon ]
        , div []
            [ span [ class "sf-tile-title" ] [ text x.title ]
            , strong [ class "sf-tile-value" ] [ text x.value ]
            , small [] [ text x.sub ]
            ]
        ]


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        d =
            derive shared model

        sum =
            d.sum

        bannerText =
            case sum.level of
                Alarm ->
                    List.concat
                        [ sum.gas |> List.map (\g -> tv (if g.gasAlarm == Just True then "safety.banner.gas" else "safety.banner.co") [ ( "device", g.device.name ) ])
                        , sum.smoke |> List.map (\s -> tv "safety.banner.smoke" [ ( "device", s.device.name ) ])
                        , sum.hot |> List.map (\r -> tv "safety.banner.hot" [ ( "device", r.device.name ), ( "what", rowLabel shared r ), ( "v", toFixed 1 r.value ) ])
                        ]
                        |> String.join " · "

                Warn ->
                    tv "safety.banner.warn" [ ( "n", String.fromInt sum.warn ) ]

                _ ->
                    t "safety.banner.ok"

        level =
            M.levelName sum.level

        sectionView key titleKey noteKey body =
            section [ class "sf-section", testid ("sf-" ++ key ++ "-section") ]
                [ div [ class "sf-section-head" ] [ h2 [] [ text (t titleKey) ], p [ class "sf-note" ] [ text (t noteKey) ] ]
                , body
                ]

        detectors key titleKey emptyKey noteKey cards =
            sectionView key
                titleKey
                noteKey
                (if not shared.devicesLoaded then
                    p [ class "sf-muted" ] [ text "…" ]

                 else if List.isEmpty cards then
                    p [ class "sf-muted", testid ("sf-" ++ key ++ "-empty") ] [ text (t emptyKey) ]

                 else
                    div [ class "sf-card-list" ] cards
                )
    in
    div [ class "sf-page", testid "safety-page" ]
        [ header [ class "sf-head" ] [ h1 [] [ text (t "safety.title") ], p [] [ text (t "safety.subtitle") ] ]
        , div [ class ("sf-hero sf-" ++ level) ]
            [ div [ class "sf-hero-main" ]
                [ heroIcon sum.level
                , div
                    [ class "sf-banner"
                    , testid "sf-banner"
                    , attribute "data-level" level
                    , attribute "role"
                        (if sum.level == Alarm then
                            "alert"

                         else
                            "status"
                        )
                    ]
                    [ text bannerText ]
                ]
            , div [ class "sf-tiles" ] (List.map tileView (tiles shared d))
            ]
        , case model.notice of
            Just ( ok, txt ) ->
                p
                    [ class
                        ("sf-notice sf-notice-"
                            ++ (if ok then
                                    "ok"

                                else
                                    "error"
                               )
                        )
                    , testid "sf-notice"
                    , attribute "role" "status"
                    ]
                    [ text txt ]

            Nothing ->
                text ""
        , if model.rulesError then
            p [ class "sf-notice sf-notice-error", testid "sf-rules-error" ] [ text (t "safety.rulesError") ]

          else
            text ""
        , div [ class "sf-detectors" ]
            [ detectors "gas" "safety.gas.title" "safety.gas.none" "safety.gas.note" (List.map (gasCard shared model) d.gas)
            , detectors "smoke" "safety.smoke.title" "safety.smoke.none" "safety.smoke.note" (List.map (smokeCard shared model) d.smoke)
            ]
        , sectionView "temp"
            "safety.temp.title"
            "safety.temp.note"
            (if List.isEmpty d.temps then
                p [ class "sf-muted", testid "sf-temp-empty" ] [ text (t "safety.temp.none") ]

             else
                tempTable shared model d.temps
            )
        ]
