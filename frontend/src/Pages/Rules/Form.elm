module Pages.Rules.Form exposing (Model, Msg, Outcome(..), init, update, view)

{-| The rule editor: conditions (threshold, time, no-data, value-changed),
steps with per-step fallbacks, rule-level failure handling, settings.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Html exposing (Html, button, div, input, label, option, select, span, strong, text)
import Html.Attributes as A exposing (class, placeholder, style, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Rules.Ac as Ac
import Pages.Rules.Card exposing (css)
import Pages.Rules.Types as T exposing (Action, Cond(..), Rule)
import Set exposing (Set)
import Shared exposing (testid)
import Ui.RulesMetrics as M


type alias Model =
    { editing : Maybe Rule
    , name : String
    , description : String
    , enabled : Bool
    , cooldownMs : Int
    , logic : String
    , conditions : List ( Int, Cond )
    , actions : List ( Int, Action )
    , ruleOnFailure : List ( Int, Action )
    , nextId : Int
    , policy : String
    , retryAfterMs : Int
    , saving : Bool
    , testing : Bool
    , testResult : Maybe Bool
    , testNote : Maybe String
    , error : String
    , observed : Dict String (List String)
    , requested : Set String
    , openFallbacks : Set Int
    }


type Path
    = Step Int
    | StepFallback Int Int
    | RuleFallback Int


type ActionEdit
    = SetType String
    | SetTarget String
    | SetTuyaValue String
    | SetAcPower String
    | SetAcMode String
    | SetAcTemp String
    | SetAcFan String
    | SetPrinterCommand String
    | SetLogMessage String
    | SetEcoDevice String
    | SetEcoSetting String
    | SetEcoNumber String
    | SetEcoToggle String
    | SetUrl String
    | SetTelegramMessage String
    | SetTelegramChat String
    | SetTelegramPhoto String
    | RemoveAction
    | AddFallback


type CondEdit
    = CondDevice String
    | CondMetric String
    | CondOperator String
    | CondValue String
    | TimeAfter String
    | TimeBefore String
    | StaleDevice String
    | StaleMetric String
    | StaleMinutes String
    | ChangeDevice String
    | ChangeMetric String
    | ChangeDirection String
    | ChangeMinDelta String
    | RemoveCondition


type Msg
    = SetName String
    | SetDescription String
    | ToggleEnabled
    | SetCooldown String
    | SetLogic String
    | EditCond Int CondEdit
    | AddCondition Cond
    | EditAction Path ActionEdit
    | AddAction
    | AddRuleFallback
    | ToggleFallback Int
    | SetPolicy String
    | SetRetry String
    | Observed String (Result Http.Error (List String))
    | Save
    | Saved (Result Http.Error ())
    | Test
    | Tested (Result Http.Error ( Bool, Maybe String ))
    | Cancel


type Outcome
    = Stay
    | Done
    | Cancelled


init : Maybe Rule -> ( Model, Cmd Msg )
init rule =
    let
        conditions =
            case rule of
                Nothing ->
                    [ T.emptyCondition ]

                Just r ->
                    case r.condition of
                        Compound cc ->
                            List.map
                                (\c ->
                                    case c of
                                        Compound _ ->
                                            T.emptyCondition

                                        _ ->
                                            c
                                )
                                cc.conditions

                        c ->
                            [ c ]

        actions =
            case rule |> Maybe.map .actions of
                Just ((_ :: _) as l) ->
                    l

                _ ->
                    [ T.emptyAction ]

        model =
            { editing = rule
            , name = rule |> Maybe.map .name |> Maybe.withDefault ""
            , description = rule |> Maybe.andThen .description |> Maybe.withDefault ""
            , enabled = rule |> Maybe.map .enabled |> Maybe.withDefault True
            , cooldownMs = rule |> Maybe.map .cooldownMs |> Maybe.withDefault 60000
            , logic =
                case rule |> Maybe.map .condition of
                    Just (Compound cc) ->
                        cc.logic

                    _ ->
                        "AND"
            , conditions = List.indexedMap Tuple.pair conditions
            , actions = List.indexedMap (\i a -> ( 1000 + i, a )) actions
            , ruleOnFailure = rule |> Maybe.map .onFailure |> Maybe.withDefault [] |> List.indexedMap (\i a -> ( 2000 + i, a ))
            , nextId = 3000
            , policy = rule |> Maybe.map .onFailurePolicy |> Maybe.withDefault "stop"
            , retryAfterMs = rule |> Maybe.map .retryAfterMs |> Maybe.withDefault 300000
            , saving = False
            , testing = False
            , testResult = Nothing
            , testNote = Nothing
            , error = ""
            , observed = Dict.empty
            , requested = Set.empty
            , openFallbacks =
                actions
                    |> List.indexedMap (\i a -> ( 1000 + i, not (List.isEmpty (T.fallbacks a)) ))
                    |> List.filter Tuple.second
                    |> List.map Tuple.first
                    |> Set.fromList
            }
    in
    prefetch ( model, Cmd.none )


condDevice : Cond -> String
condDevice c =
    case c of
        Single s ->
            s.deviceId

        Stale s ->
            s.deviceId

        Change ch ->
            ch.deviceId

        _ ->
            ""


{-| Metrics observed in each referenced device's recent readings (once per device).
-}
prefetch : ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
prefetch ( model, cmd ) =
    List.foldl
        (\id ( m, c ) ->
            let
                ( m2, c2 ) =
                    loadObserved id m
            in
            ( m2, Cmd.batch [ c, c2 ] )
        )
        ( model, cmd )
        (List.map (condDevice << Tuple.second) model.conditions)


loadObserved : String -> Model -> ( Model, Cmd Msg )
loadObserved id model =
    if id == "" || Set.member id model.requested then
        ( model, Cmd.none )

    else
        ( { model | requested = Set.insert id model.requested }
        , Api.getJson ("/api/devices/" ++ id ++ "/readings/latest") (D.list (D.field "metricName" D.string)) (Observed id)
        )


{-| Rows carry a stable id: an event from a row that is about to be re-rendered
still reaches the right item.
-}
updateKey : Int -> (a -> a) -> List ( Int, a ) -> List ( Int, a )
updateKey k f =
    List.map
        (\( j, x ) ->
            if j == k then
                ( j, f x )

            else
                ( j, x )
        )


removeKey : Int -> List ( Int, a ) -> List ( Int, a )
removeKey k =
    List.filter (\( j, _ ) -> j /= k)


vals : List ( Int, a ) -> List a
vals =
    List.map Tuple.second


append : a -> { m | nextId : Int } -> List ( Int, a ) -> ( List ( Int, a ), Int )
append x m l =
    ( l ++ [ ( m.nextId, x ) ], m.nextId + 1 )


updateAt : Int -> (a -> a) -> List a -> List a
updateAt i f =
    List.indexedMap
        (\j x ->
            if i == j then
                f x

            else
                x
        )


removeAt : Int -> List a -> List a
removeAt i l =
    List.take i l ++ List.drop (i + 1) l


allowedFor : List Device -> Dict String (List String) -> String -> List String
allowedFor devices observed id =
    let
        device =
            devices |> List.filter (\d -> d.id == id) |> List.head
    in
    dedupe (M.deviceMetrics id (Maybe.map .kind device) ++ Maybe.withDefault [] (Dict.get id observed))


dedupe : List String -> List String
dedupe =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []


parseFloat0 : String -> Float
parseFloat0 s =
    String.toFloat (String.trim s) |> Maybe.withDefault 0


parseInt0 : String -> Int
parseInt0 s =
    case String.toInt (String.trim s) of
        Just n ->
            n

        Nothing ->
            String.toFloat (String.trim s) |> Maybe.map truncate |> Maybe.withDefault 0


editCond : List Device -> Dict String (List String) -> CondEdit -> Cond -> Cond
editCond devices observed edit c =
    case ( edit, c ) of
        ( CondDevice newId, Single s ) ->
            let
                allowed =
                    allowedFor devices observed newId

                next =
                    if s.metricName /= "" && List.member s.metricName allowed then
                        s.metricName

                    else if s.metricName == "" then
                        List.head allowed |> Maybe.withDefault ""

                    else
                        ""
            in
            Single { s | deviceId = newId, metricName = next }

        ( CondMetric m, Single s ) ->
            Single { s | metricName = m }

        ( CondOperator o, Single s ) ->
            Single { s | operator = o }

        ( CondValue v, Single s ) ->
            Single { s | value = parseFloat0 v }

        ( TimeAfter v, Time t ) ->
            Time { t | after = v }

        ( TimeBefore v, Time t ) ->
            Time { t | before = v }

        ( StaleDevice id, Stale s ) ->
            Stale { s | deviceId = id, metricName = Nothing }

        ( StaleMetric m, Stale s ) ->
            Stale
                { s
                    | metricName =
                        if m == "" then
                            Nothing

                        else
                            Just m
                }

        ( StaleMinutes v, Stale s ) ->
            Stale { s | staleMinutes = max 1 (parseInt0 v) }

        ( ChangeDevice id, Change ch ) ->
            Change { ch | deviceId = id, metricName = "" }

        ( ChangeMetric m, Change ch ) ->
            Change { ch | metricName = m }

        ( ChangeDirection d, Change ch ) ->
            Change { ch | direction = d }

        ( ChangeMinDelta v, Change ch ) ->
            Change
                { ch
                    | minDelta =
                        case String.toFloat (String.trim v) of
                            Just f ->
                                if f > 0 then
                                    Just f

                                else
                                    Nothing

                            Nothing ->
                                Nothing
                }

        _ ->
            c


editAction : List Device -> ActionEdit -> Action -> Action
editAction devices edit a =
    let
        fresh kind target pl config =
            { kind = kind, targetDeviceId = target, payload = pl, config = config, onFailure = a.onFailure }
    in
    case edit of
        SetType kind ->
            case kind of
                "tuya_set_state" ->
                    fresh kind (Just "") [ ( "code", E.string "switch_1" ), ( "value", E.bool True ) ] Nothing

                "tcl_set_state" ->
                    let
                        acs =
                            devices |> List.filter (\d -> d.kind == "tcl_ac")
                    in
                    fresh kind
                        (Just
                            (case acs of
                                [ only ] ->
                                    only.id

                                _ ->
                                    ""
                            )
                        )
                        (Ac.toPayload { power = True, temp = Nothing, mode = Nothing, fan = Nothing })
                        Nothing

                "bambu_command" ->
                    fresh kind
                        (Just (devices |> List.filter (\d -> d.kind == "bambu_printer") |> List.head |> Maybe.map .id |> Maybe.withDefault ""))
                        [ ( "command", E.string "pause" ) ]
                        Nothing

                "log_event" ->
                    fresh kind Nothing [ ( "message", E.string "" ) ] Nothing

                "ecoflow_set_quota" ->
                    let
                        preset =
                            List.head T.ecoPresets |> Maybe.withDefault (T.EcoPreset "" 0 "" "" True 0 0 "" [])
                    in
                    fresh kind Nothing [] (Just { deviceId = "", moduleType = preset.moduleType, operateType = preset.operateType, params = presetParams preset })

                "telegram_message" ->
                    fresh kind Nothing [ ( "message", E.string "" ), ( "chatId", E.string "" ) ] Nothing

                _ ->
                    fresh kind Nothing [ ( "url", E.string "" ), ( "method", E.string "POST" ) ] Nothing

        SetTarget id ->
            { a | targetDeviceId = Just id }

        SetTuyaValue v ->
            { a | payload = [ ( "code", E.string "switch_1" ), ( "value", E.bool (v == "true") ) ] }

        SetAcPower v ->
            let
                s =
                    Ac.fromPayload a.payload
            in
            { a
                | payload =
                    Ac.toPayload
                        (if v == "on" then
                            { s | power = True }

                         else
                            { power = False, temp = Nothing, mode = Nothing, fan = Nothing }
                        )
            }

        SetAcMode v ->
            let
                s =
                    Ac.fromPayload a.payload
            in
            { a | payload = Ac.toPayload { s | mode = nothingIfEmpty v } }

        SetAcTemp v ->
            let
                s =
                    Ac.fromPayload a.payload
            in
            { a | payload = Ac.toPayload { s | temp = String.toInt v } }

        SetAcFan v ->
            let
                s =
                    Ac.fromPayload a.payload
            in
            { a | payload = Ac.toPayload { s | fan = nothingIfEmpty v } }

        SetPrinterCommand c ->
            { a | payload = [ ( "command", E.string c ) ] }

        SetLogMessage m ->
            { a | payload = [ ( "message", E.string m ) ] }

        SetEcoDevice id ->
            { a | config = Maybe.map (\c -> { c | deviceId = id }) a.config }

        SetEcoSetting op ->
            let
                preset =
                    T.ecoPresetFor op |> Maybe.withDefault (List.head T.ecoPresets |> Maybe.withDefault (T.EcoPreset "" 0 "" "" True 0 0 "" []))
            in
            { a | config = Maybe.map (\c -> { c | moduleType = preset.moduleType, operateType = preset.operateType, params = presetParams preset }) a.config }

        SetEcoNumber v ->
            { a
                | config =
                    Maybe.map
                        (\c ->
                            case currentPreset c of
                                Just p ->
                                    { c | params = setParam p.paramKey (E.int (parseInt0 v)) c.params }

                                Nothing ->
                                    c
                        )
                        a.config
            }

        SetEcoToggle v ->
            { a
                | config =
                    Maybe.map
                        (\c ->
                            case currentPreset c of
                                Just p ->
                                    { c | params = ( p.paramKey, E.int (parseInt0 v) ) :: p.extraParams }

                                Nothing ->
                                    c
                        )
                        a.config
            }

        SetUrl u ->
            T.setPayload "url" (Just (E.string u)) a

        SetTelegramMessage m ->
            T.setPayload "message" (Just (E.string m)) a

        SetTelegramChat c ->
            T.setPayload "chatId" (Just (E.string c)) a

        SetTelegramPhoto id ->
            T.setPayload "photoDeviceId"
                (if id == "" then
                    Nothing

                 else
                    Just (E.string id)
                )
                a

        RemoveAction ->
            a

        AddFallback ->
            T.withFallbacks (T.fallbacks a ++ [ T.telegramStep ]) a


presetParams : T.EcoPreset -> List ( String, E.Value )
presetParams p =
    ( p.paramKey
    , E.int
        (if p.isNumber then
            p.min

         else
            1
        )
    )
        :: p.extraParams


currentPreset : T.EcoConfig -> Maybe T.EcoPreset
currentPreset c =
    case T.ecoPresetFor c.operateType of
        Just p ->
            Just p

        Nothing ->
            List.head T.ecoPresets


setParam : String -> E.Value -> List ( String, E.Value ) -> List ( String, E.Value )
setParam key v params =
    if List.any (\( k, _ ) -> k == key) params then
        List.map
            (\( k, old ) ->
                if k == key then
                    ( k, v )

                else
                    ( k, old )
            )
            params

    else
        params ++ [ ( key, v ) ]


applyActionEdit : List Device -> Path -> ActionEdit -> Model -> Model
applyActionEdit devices path edit model =
    case ( path, edit ) of
        ( Step i, RemoveAction ) ->
            { model | actions = removeKey i model.actions }

        ( Step i, _ ) ->
            { model | actions = updateKey i (editAction devices edit) model.actions }

        ( StepFallback i j, RemoveAction ) ->
            { model | actions = updateKey i (\a -> T.withFallbacks (removeAt j (T.fallbacks a)) a) model.actions }

        ( StepFallback i j, _ ) ->
            { model | actions = updateKey i (\a -> T.withFallbacks (updateAt j (editAction devices edit) (T.fallbacks a)) a) model.actions }

        ( RuleFallback i, RemoveAction ) ->
            { model | ruleOnFailure = removeKey i model.ruleOnFailure }

        ( RuleFallback i, _ ) ->
            { model | ruleOnFailure = updateKey i (editAction devices edit) model.ruleOnFailure }


nothingIfEmpty : String -> Maybe String
nothingIfEmpty v =
    if v == "" then
        Nothing

    else
        Just v


{-| True when any step (or a step's fallback) drives an air conditioner.
-}
touchesAc : Model -> Bool
touchesAc model =
    let
        isAc a =
            a.kind == "tcl_set_state" || List.any (\f -> f.kind == "tcl_set_state") (T.fallbacks a)
    in
    List.any isAc (vals model.actions) || List.any isAc (vals model.ruleOnFailure)


validate : Model -> Maybe String
validate model =
    let
        isTime c =
            case c of
                Time _ ->
                    True

                _ ->
                    False

        isStale c =
            case c of
                Stale _ ->
                    True

                _ ->
                    False

        metricOf c =
            case c of
                Single s ->
                    s.metricName

                Change ch ->
                    ch.metricName

                _ ->
                    ""

        badDelta c =
            case c of
                Change ch ->
                    case ch.minDelta of
                        Just d ->
                            not (d >= 0)

                        Nothing ->
                            False

                _ ->
                    False
    in
    if String.isEmpty (String.trim model.name) then
        Just "Rule name is required"

    else if List.any (\c -> not (isTime c) && condDevice c == "") (vals model.conditions) then
        Just "All device conditions must have a device selected"

    else if List.any (\c -> not (isTime c) && not (isStale c) && metricOf c == "") (vals model.conditions) then
        Just "All device conditions must have a metric selected"

    else if List.any badDelta (vals model.conditions) then
        Just "Min change must be a non-negative number"

    else
        case T.validateActions (vals model.actions) "Steps" of
            Just e ->
                Just e

            Nothing ->
                T.validateActions (vals model.ruleOnFailure) "If any step fails"


payload : Model -> E.Value
payload model =
    let
        condition =
            case vals model.conditions of
                [ c ] ->
                    c

                cs ->
                    Compound { logic = model.logic, conditions = cs }
    in
    E.object
        ([ ( "name", E.string model.name ) ]
            ++ (if model.description == "" then
                    []

                else
                    [ ( "description", E.string model.description ) ]
               )
            ++ [ ( "condition", T.encodeCond condition )
               , ( "actions", E.list T.encodeAction (vals model.actions) )
               , ( "enabled", E.bool model.enabled )
               , ( "cooldownMs", E.int model.cooldownMs )
               ]
            ++ (if List.isEmpty model.ruleOnFailure then
                    []

                else
                    [ ( "onFailure", E.list T.encodeAction (vals model.ruleOnFailure) ) ]
               )
            ++ [ ( "onFailurePolicy", E.string model.policy )
               , ( "retryAfterMs", E.int model.retryAfterMs )
               ]
        )


update : List Device -> Msg -> Model -> ( Model, Cmd Msg, Outcome )
update devices msg model =
    case msg of
        SetName s ->
            ( { model | name = s }, Cmd.none, Stay )

        SetDescription s ->
            ( { model | description = s }, Cmd.none, Stay )

        ToggleEnabled ->
            ( { model | enabled = not model.enabled }, Cmd.none, Stay )

        SetCooldown v ->
            ( { model | cooldownMs = parseInt0 v }, Cmd.none, Stay )

        SetLogic l ->
            ( { model | logic = l }, Cmd.none, Stay )

        EditCond i RemoveCondition ->
            ( { model | conditions = removeKey i model.conditions }, Cmd.none, Stay )

        EditCond i edit ->
            let
                m1 =
                    { model | conditions = updateKey i (editCond devices model.observed edit) model.conditions }

                ( m2, cmd ) =
                    prefetch ( m1, Cmd.none )
            in
            ( m2, cmd, Stay )

        AddCondition c ->
            let
                ( l, n ) =
                    append c model model.conditions
            in
            ( { model | conditions = l, nextId = n }, Cmd.none, Stay )

        EditAction path edit ->
            let
                edited =
                    applyActionEdit devices path edit model
            in
            ( if touchesAc edited && not (touchesAc model) && edited.cooldownMs < Ac.minCooldownMs then
                -- A compressor must not short-cycle: the first AC step proposes 30 minutes.
                { edited | cooldownMs = Ac.defaultCooldownMs }

              else
                edited
            , Cmd.none
            , Stay
            )

        AddAction ->
            let
                ( l, n ) =
                    append T.emptyAction model model.actions
            in
            ( { model | actions = l, nextId = n }, Cmd.none, Stay )

        AddRuleFallback ->
            let
                ( l, n ) =
                    append T.telegramStep model model.ruleOnFailure
            in
            ( { model | ruleOnFailure = l, nextId = n }, Cmd.none, Stay )

        ToggleFallback i ->
            ( { model
                | openFallbacks =
                    if Set.member i model.openFallbacks then
                        Set.remove i model.openFallbacks

                    else
                        Set.insert i model.openFallbacks
              }
            , Cmd.none
            , Stay
            )

        SetPolicy p ->
            ( { model | policy = p }, Cmd.none, Stay )

        SetRetry v ->
            ( { model | retryAfterMs = parseInt0 v }, Cmd.none, Stay )

        Observed id result ->
            ( { model | observed = Dict.insert id (Result.withDefault [] result) model.observed }, Cmd.none, Stay )

        Save ->
            case validate model of
                Just e ->
                    ( { model | error = e }, Cmd.none, Stay )

                Nothing ->
                    let
                        ( method, url ) =
                            case model.editing of
                                Just r ->
                                    ( "PUT", "/api/rules/" ++ r.id )

                                Nothing ->
                                    ( "POST", "/api/rules" )
                    in
                    ( { model | saving = True, error = "" }
                    , Api.sendJson method url (payload model) (D.succeed ()) Saved
                    , Stay
                    )

        Saved (Ok ()) ->
            ( { model | saving = False }, Cmd.none, Done )

        Saved (Err e) ->
            ( { model | saving = False, error = nonEmpty (Api.errorMessage e) "Failed to save rule" }, Cmd.none, Stay )

        Test ->
            case model.editing of
                Just r ->
                    ( { model | testing = True, testResult = Nothing }
                    , Api.request "POST"
                        ("/api/rules/" ++ r.id ++ "/test")
                        Http.emptyBody
                        (D.map2 Tuple.pair
                            (D.oneOf [ D.field "triggered" D.bool, D.succeed False ])
                            (D.maybe (D.field "note" D.string))
                        )
                        Tested
                    , Stay
                    )

                Nothing ->
                    ( model, Cmd.none, Stay )

        Tested (Ok ( triggered, note )) ->
            ( { model | testing = False, testResult = Just triggered, testNote = note }, Cmd.none, Stay )

        Tested (Err _) ->
            ( { model | testing = False, testResult = Nothing }, Cmd.none, Stay )

        Cancel ->
            ( model, Cmd.none, Cancelled )


nonEmpty : String -> String -> String
nonEmpty s d =
    if s == "" then
        d

    else
        s



-- VIEW


field : String -> List ( String, String ) -> List (Html msg) -> Html msg
field labelText styles children =
    label (class "dm-field" :: css styles)
        (span [ class "dm-field-label" ] [ text labelText ] :: children)


{-| A select whose current value is set through `selected` on its options (so
it is right on the first render too).
-}
selectInput : List (Html.Attribute msg) -> String -> List ( String, String ) -> Html msg
selectInput attrs current options =
    select (class "dm-input" :: value current :: attrs)
        (List.map (\( v, l ) -> option [ value v, A.selected (v == current) ] [ text l ]) options)


rowStyle : List ( String, String )
rowStyle =
    [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "gap", "8px" ), ( "align-items", "flex-end" ), ( "margin-bottom", "8px" ) ]


removeButton : List (Html.Attribute msg) -> msg -> Html msg
removeButton attrs msg =
    button (class "dm-btn dm-btn-sm dm-btn-danger" :: onClick msg :: style "margin-bottom" "0" :: attrs) [ text "X" ]


deviceOptions : List Device -> List ( String, String )
deviceOptions devices =
    List.map (\d -> ( d.id, d.name )) devices


metricLabelKnown : String -> String
metricLabelKnown m =
    M.metrics |> List.filter (\( k, _ ) -> k == m) |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault m


conditionRow : List Device -> Dict String (List String) -> String -> Bool -> Int -> Cond -> Html Msg
conditionRow devices observed timezone removable i c =
    let
        on edit =
            onInput (EditCond i << edit)

        remove attrs =
            if removable then
                [ removeButton attrs (EditCond i RemoveCondition) ]

            else
                []

        device id =
            devices |> List.filter (\d -> d.id == id) |> List.head

        allowedWith id metric =
            let
                base =
                    allowedFor devices observed id
            in
            if metric /= "" && not (List.member metric base) then
                base ++ [ metric ]

            else
                base

        -- The device's own metrics first, then the ones it has reported. Those
        -- arrive a moment later and go at the end, so the list never jumps.
        stableOptions id allowed =
            let
                own =
                    allowedFor devices Dict.empty id
            in
            M.metricOptions (List.filter (\m -> List.member m allowed) own)
                ++ M.metricOptions (List.filter (\m -> not (List.member m own)) allowed)
    in
    case c of
        Single s ->
            let
                allowed =
                    allowedWith s.deviceId s.metricName

                visible =
                    if device s.deviceId == Nothing || List.isEmpty allowed then
                        M.metrics

                    else
                        stableOptions s.deviceId allowed

                metricDisabled =
                    s.deviceId == ""

                metricOpts =
                    if metricDisabled then
                        ( "", "-- Select a device first --" )
                            :: (if s.metricName /= "" then
                                    [ ( s.metricName, metricLabelKnown s.metricName ) ]

                                else
                                    []
                               )

                    else
                        ( "", "-- Select --" ) :: visible
            in
            div (testid "rule-condition-row" :: css rowStyle)
                ([ field "Device"
                    [ ( "flex", "2" ), ( "min-width", "0" ) ]
                    [ selectInput [ testid "rule-condition-device", on CondDevice ] s.deviceId (( "", "-- Select --" ) :: deviceOptions devices) ]
                 , field "Metric"
                    [ ( "flex", "2" ), ( "min-width", "0" ) ]
                    [ selectInput [ testid "rule-condition-metric", A.disabled metricDisabled, on CondMetric ] s.metricName metricOpts ]
                 , field "Op"
                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                    [ selectInput [ testid "rule-condition-operator", on CondOperator ]
                        s.operator
                        [ ( ">", ">" ), ( "<", "<" ), ( ">=", ">=" ), ( "<=", "<=" ), ( "==", "=" ), ( "!=", "!=" ) ]
                    ]
                 , field "Value"
                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                    [ input [ class "dm-input", testid "rule-condition-value", type_ "number", value (String.fromFloat s.value), on CondValue ] [] ]
                 ]
                    ++ remove []
                )

        Time t ->
            div (css rowStyle)
                ([ field "Type" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ input [ class "dm-input", value "Time of Day", A.disabled True ] [] ]
                 , field "After" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ input [ class "dm-input", type_ "time", value t.after, on TimeAfter ] [] ]
                 , field "Before" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ input [ class "dm-input", type_ "time", value t.before, on TimeBefore ] [] ]
                 , span (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ), ( "align-self", "center" ) ]) [ text ("(" ++ timezone ++ ")") ]
                 ]
                    ++ remove []
                )

        Stale s ->
            let
                metrics =
                    if s.deviceId == "" then
                        []

                    else
                        Maybe.withDefault [] (Dict.get s.deviceId observed)
            in
            div (css rowStyle ++ [ testid "stale-condition-row" ])
                ([ field "Type" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ input [ class "dm-input", value "No data from", A.disabled True ] [] ]
                 , field "Device" [ ( "flex", "1.4" ) ] [ selectInput [ testid "stale-device-select", on StaleDevice ] s.deviceId (( "", "Select device…" ) :: deviceOptions devices) ]
                 , field "Metric" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ selectInput [ on StaleMetric ] (Maybe.withDefault "" s.metricName) (( "", "Any metric" ) :: List.map (\m -> ( m, m )) metrics) ]
                 , field "For (min)"
                    [ ( "flex", "0.9" ) ]
                    [ input [ class "dm-input", type_ "number", A.min "1", testid "stale-minutes-input", value (String.fromInt s.staleMinutes), on StaleMinutes ] [] ]
                 ]
                    ++ remove []
                )

        Change ch ->
            let
                allowed =
                    allowedWith ch.deviceId ch.metricName

                options =
                    if List.isEmpty allowed then
                        M.metrics

                    else
                        stableOptions ch.deviceId allowed
            in
            div (css rowStyle ++ [ testid "change-condition-row" ])
                ([ field "Type" [ ( "flex", "1" ), ( "min-width", "0" ) ] [ input [ class "dm-input", value "Value changed", A.disabled True ] [] ]
                 , field "Device" [ ( "flex", "1.4" ) ] [ selectInput [ testid "change-device-select", on ChangeDevice ] ch.deviceId (( "", "Select device…" ) :: deviceOptions devices) ]
                 , field "Metric"
                    [ ( "flex", "1.4" ), ( "min-width", "0" ) ]
                    [ selectInput [ testid "change-metric-select", A.disabled (ch.deviceId == ""), on ChangeMetric ]
                        ch.metricName
                        (if ch.deviceId == "" then
                            [ ( "", "-- Select a device first --" ) ]

                         else
                            ( "", "-- Select --" ) :: options
                        )
                    ]
                 , field "Direction"
                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                    [ selectInput [ testid "change-direction-select", on ChangeDirection ] ch.direction [ ( "any", "Any change" ), ( "up", "Went up" ), ( "down", "Went down" ) ] ]
                 , field "Min change"
                    [ ( "flex", "0.8" ), ( "min-width", "0" ) ]
                    [ input
                        [ class "dm-input"
                        , type_ "number"
                        , A.min "0"
                        , A.step "any"
                        , testid "change-min-delta-input"
                        , value (ch.minDelta |> Maybe.map String.fromFloat |> Maybe.withDefault "")
                        , placeholder "any"
                        , on ChangeMinDelta
                        ]
                        []
                    ]
                 ]
                    ++ remove []
                )

        Compound _ ->
            text ""


actionTypes : List ( String, String )
actionTypes =
    [ ( "tuya_set_state", "Device On/Off (Tuya / SRNE load)" )
    , ( "tcl_set_state", "Air conditioner (on/off, temperature, mode, fan)" )
    , ( "bambu_command", "3D Printer (pause / resume / stop / light)" )
    , ( "log_event", "Log Event" )
    , ( "webhook", "Webhook" )
    , ( "ecoflow_set_quota", "EcoFlow Set Quota" )
    , ( "telegram_message", "Telegram Message" )
    ]


ofType : List String -> List Device -> List Device
ofType kinds =
    List.filter (\d -> List.member d.kind kinds)


actionRow : List Device -> Path -> Bool -> Bool -> Action -> Html Msg
actionRow devices path removable showFallback a =
    let
        depth0 =
            case path of
                Step _ ->
                    True

                _ ->
                    False

        tid =
            if depth0 then
                "rule-action"

            else
                "rule-action-failure"

        on edit =
            onInput (EditAction path << edit)

        target =
            Maybe.withDefault "" a.targetDeviceId

        fb =
            T.fallbacks a

        typeFields =
            case a.kind of
                "tuya_set_state" ->
                    [ field "Target Device (Tuya plug or SRNE load)"
                        [ ( "flex", "2" ), ( "min-width", "0" ) ]
                        [ selectInput [ on SetTarget ] target (( "", "-- Select --" ) :: deviceOptions (ofType [ "tuya_switch", "tuya_plug", "srne_controller" ] devices)) ]
                    , field "Command"
                        [ ( "flex", "1" ), ( "min-width", "0" ) ]
                        [ selectInput [ on SetTuyaValue ]
                            (if T.payloadBool "value" a then
                                "true"

                             else
                                "false"
                            )
                            [ ( "true", "Turn ON" ), ( "false", "Turn OFF" ) ]
                        ]
                    ]

                "tcl_set_state" ->
                    let
                        s =
                            Ac.fromPayload a.payload

                        keep =
                            ( "", "Keep as is" )
                    in
                    [ field "Air conditioner"
                        [ ( "flex", "2" ), ( "min-width", "0" ) ]
                        [ selectInput [ testid (tid ++ "-ac-device"), on SetTarget ] target (( "", "-- Select --" ) :: deviceOptions (ofType [ "tcl_ac" ] devices)) ]
                    , field "Power"
                        [ ( "flex", "1" ), ( "min-width", "0" ) ]
                        [ selectInput [ testid (tid ++ "-ac-power"), on SetAcPower ]
                            (if s.power then
                                "on"

                             else
                                "off"
                            )
                            [ ( "on", "Turn ON" ), ( "off", "Turn OFF" ) ]
                        ]
                    ]
                        ++ (if s.power then
                                [ field "Mode"
                                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                                    [ selectInput [ testid (tid ++ "-ac-mode"), on SetAcMode ] (Maybe.withDefault "" s.mode) (keep :: List.map (\m -> ( m, Ac.modeLabel m )) Ac.modes) ]
                                , field "Temperature"
                                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                                    [ selectInput [ testid (tid ++ "-ac-temp"), on SetAcTemp ]
                                        (s.temp |> Maybe.map String.fromInt |> Maybe.withDefault "")
                                        (keep :: List.map (\n -> ( String.fromInt n, String.fromInt n ++ "°C" )) (List.range Ac.tempMin Ac.tempMax))
                                    ]
                                , field "Fan"
                                    [ ( "flex", "1" ), ( "min-width", "0" ) ]
                                    [ selectInput [ testid (tid ++ "-ac-fan"), on SetAcFan ] (Maybe.withDefault "" s.fan) (keep :: List.map (\f -> ( f, Ac.fanLabel f )) Ac.fans) ]
                                ]

                            else
                                []
                           )

                "bambu_command" ->
                    [ field "Printer"
                        [ ( "flex", "2" ), ( "min-width", "0" ) ]
                        [ selectInput [ testid (tid ++ "-printer"), on SetTarget ] target (( "", "-- Select --" ) :: deviceOptions (ofType [ "bambu_printer" ] devices)) ]
                    , field "Command"
                        [ ( "flex", "1" ), ( "min-width", "0" ) ]
                        [ selectInput [ testid (tid ++ "-printer-command"), on SetPrinterCommand ] (nonEmpty (T.payloadString "command" a) "pause") T.printerCommands ]
                    ]

                "log_event" ->
                    [ field "Message"
                        [ ( "flex", "3" ), ( "min-width", "0" ) ]
                        [ input [ class "dm-input", testid (tid ++ "-log-message"), value (T.payloadString "message" a), on SetLogMessage, placeholder "Rule triggered: ..." ] [] ]
                    ]

                "ecoflow_set_quota" ->
                    case a.config of
                        Just c ->
                            let
                                preset =
                                    currentPreset c |> Maybe.withDefault (T.EcoPreset "" 0 "" "" True 0 0 "" [])

                                param =
                                    c.params |> List.filter (\( k, _ ) -> k == preset.paramKey) |> List.head |> Maybe.map Tuple.second
                            in
                            [ field "EcoFlow Device"
                                [ ( "flex", "2" ), ( "min-width", "0" ) ]
                                [ selectInput [ on SetEcoDevice ] c.deviceId (( "", "-- Select --" ) :: deviceOptions (ofType [ "ecoflow_delta" ] devices)) ]
                            , field "Setting"
                                [ ( "flex", "2" ), ( "min-width", "0" ) ]
                                [ selectInput [ on SetEcoSetting ] c.operateType (List.map (\p -> ( p.operateType, p.label )) T.ecoPresets) ]
                            ]
                                ++ (if preset.isNumber then
                                        [ field ("Value (" ++ preset.unit ++ ")")
                                            [ ( "flex", "1" ), ( "min-width", "0" ) ]
                                            [ input
                                                [ class "dm-input"
                                                , type_ "number"
                                                , A.min (String.fromInt preset.min)
                                                , A.max (String.fromInt preset.max)
                                                , value (param |> Maybe.map T.jsString |> Maybe.withDefault (String.fromInt preset.min))
                                                , on SetEcoNumber
                                                ]
                                                []
                                            ]
                                        ]

                                    else
                                        [ field "State"
                                            [ ( "flex", "1" ), ( "min-width", "0" ) ]
                                            [ selectInput [ on SetEcoToggle ] (param |> Maybe.map T.jsString |> Maybe.withDefault "1") [ ( "1", "On" ), ( "0", "Off" ) ] ]
                                        ]
                                   )

                        Nothing ->
                            []

                "webhook" ->
                    [ field "URL"
                        [ ( "flex", "3" ), ( "min-width", "0" ) ]
                        [ input [ class "dm-input", value (T.payloadString "url" a), on SetUrl, placeholder "https://..." ] [] ]
                    ]

                "telegram_message" ->
                    let
                        cameras =
                            ofType [ "intelbras_camera", "bambu_printer" ] devices
                    in
                    [ field "Message"
                        [ ( "flex", "3" ), ( "min-width", "0" ) ]
                        [ input [ class "dm-input", testid (tid ++ "-telegram-message"), value (T.payloadString "message" a), on SetTelegramMessage, placeholder "Battery is below 20%!" ] [] ]
                    , field "Chat ID (optional)"
                        [ ( "flex", "1" ), ( "min-width", "0" ) ]
                        [ input [ class "dm-input", testid (tid ++ "-telegram-chat-id"), value (T.payloadString "chatId" a), on SetTelegramChat, placeholder "Default from settings" ] [] ]
                    ]
                        ++ (if List.isEmpty cameras then
                                []

                            else
                                [ field "Attach snapshot from"
                                    [ ( "flex", "1.2" ), ( "min-width", "0" ) ]
                                    [ selectInput [ testid (tid ++ "-telegram-photo-device"), on SetTelegramPhoto ]
                                        (T.payloadString "photoDeviceId" a)
                                        (( "", "No photo" ) :: List.map (\d -> ( d.id, "📷 " ++ d.name )) cameras)
                                    ]
                                ]
                           )
                        ++ [ span (testid (tid ++ "-template-hint") :: css [ ( "flex-basis", "100%" ), ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ) ])
                                [ text "Placeholders: {{value}} {{previous}} {{delta}} {{device}} {{metric}}" ]
                           ]

                _ ->
                    []
    in
    div [ style "margin-bottom" "8px" ]
        [ div ([ testid (tid ++ "-row"), A.attribute "data-action-type" a.kind ] ++ css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "gap", "8px" ), ( "align-items", "flex-end" ) ])
            (field "Action Type" [ ( "flex", "2" ), ( "min-width", "0" ) ] [ selectInput [ testid (tid ++ "-type"), on SetType ] a.kind actionTypes ]
                :: typeFields
                ++ (if removable then
                        [ removeButton [ testid (tid ++ "-remove") ] (EditAction path RemoveAction) ]

                    else
                        []
                   )
            )
        , case path of
            Step i ->
                div (css [ ( "margin-left", "12px" ), ( "margin-top", "4px" ), ( "border-left", "2px solid rgba(239,68,68,0.45)" ), ( "padding-left", "10px" ) ])
                    (button [ type_ "button", class "dm-btn dm-btn-sm", testid "rule-action-toggle-fallback", onClick (ToggleFallback i), style "color" "#ef4444" ]
                        [ text
                            ((if showFallback then
                                "▾"

                              else
                                "▸"
                             )
                                ++ " If this step fails… "
                                ++ (if List.isEmpty fb then
                                        "(no fallback — the rule's failure policy applies)"

                                    else
                                        "("
                                            ++ String.fromInt (List.length fb)
                                            ++ " fallback step"
                                            ++ (if List.length fb > 1 then
                                                    "s"

                                                else
                                                    ""
                                               )
                                            ++ ")"
                                   )
                            )
                        ]
                        :: (if showFallback then
                                [ div [ style "margin-top" "6px" ]
                                    (div (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ), ( "margin-bottom", "6px" ) ])
                                        [ text "These steps run only if this step fails. Afterwards the rule follows its failure policy (below)." ]
                                        :: List.indexedMap (\j f -> actionRow devices (StepFallback i j) True False f) fb
                                        ++ [ button [ type_ "button", class "dm-btn dm-btn-sm", testid "rule-action-add-fallback", onClick (EditAction path AddFallback) ] [ text "+ Add fallback step" ] ]
                                    )
                                ]

                            else
                                []
                           )
                    )

            _ ->
                text ""
        ]


view : List Device -> String -> Model -> Html Msg
view devices timezone model =
    let
        removableConds =
            List.length model.conditions > 1
    in
    div [ class "dm-form-card", testid "rule-form" ]
        ([ div [ class "dm-form-title", testid "rule-form-title" ]
            [ text
                (if model.editing /= Nothing then
                    "Edit Rule"

                 else
                    "Create Rule"
                )
            ]
         , if model.error /= "" then
            div [ class "dm-error", testid "rule-form-error" ] [ text model.error ]

           else
            text ""
         , div [ class "dm-form-grid" ]
            [ field "Rule Name" [] [ input [ class "dm-input", testid "rule-name-input", value model.name, onInput SetName, placeholder "e.g. Turn on pump when solar excess" ] [] ]
            , field "Description (optional)" [] [ input [ class "dm-input", testid "rule-description-input", value model.description, onInput SetDescription, placeholder "What does this rule do?" ] [] ]
            ]
         , div [ class "dm-section-label" ]
            (text "Conditions"
                :: (if removableConds then
                        [ select
                            ([ class "dm-input", value model.logic, onInput SetLogic ]
                                ++ css [ ( "display", "inline-block" ), ( "margin-left", "12px" ), ( "padding", "2px 24px 2px 8px" ), ( "font-size", "11px" ), ( "vertical-align", "middle" ) ]
                            )
                            [ option [ value "AND", A.selected (model.logic == "AND") ] [ text "ALL must match (AND)" ]
                            , option [ value "OR", A.selected (model.logic == "OR") ] [ text "ANY can match (OR)" ]
                            ]
                        ]

                    else
                        []
                   )
            )
         ]
            ++ List.map (\( k, c ) -> conditionRow devices model.observed timezone removableConds k c) model.conditions
            ++ [ div (css [ ( "display", "flex" ), ( "gap", "8px" ), ( "margin-top", "4px" ), ( "flex-wrap", "wrap" ) ])
                    [ button [ class "dm-btn dm-btn-sm", onClick (AddCondition T.emptyCondition) ] [ text "+ Add Condition" ]
                    , button [ class "dm-btn dm-btn-sm", onClick (AddCondition (Time { after = "08:00", before = "18:00" })) ] [ text "+ Add Time Condition" ]
                    , button [ class "dm-btn dm-btn-sm", testid "add-stale-condition", onClick (AddCondition T.emptyStale) ] [ text "+ Add No-Data Alert" ]
                    , button [ class "dm-btn dm-btn-sm", testid "add-change-condition", onClick (AddCondition T.emptyChange) ] [ text "+ Add Value-Changed Trigger" ]
                    ]
               , div [ class "dm-section-label" ] [ text "Actions" ]
               ]
            ++ List.map (\( k, a ) -> actionRow devices (Step k) (List.length model.actions > 1) (Set.member k model.openFallbacks) a) model.actions
            ++ [ button [ class "dm-btn dm-btn-sm", onClick AddAction, style "margin-top" "4px" ] [ text "+ Add Action" ]
               , div [ class "dm-section-label", style "color" "#ef4444" ] [ text "If any step fails" ]
               , div (testid "rule-failure-section" :: css [ ( "border", "1px solid rgba(239,68,68,0.35)" ), ( "border-radius", "8px" ), ( "padding", "10px 12px" ), ( "background", "rgba(239,68,68,0.04)" ), ( "margin-bottom", "8px" ) ])
                    ([ div [ class "dm-form-grid" ]
                        [ field "When a step fails"
                            []
                            [ selectInput [ testid "rule-failure-policy", onInput SetPolicy ]
                                model.policy
                                [ ( "stop", "Stop the rule — don't run the remaining steps" ), ( "continue", "Continue with the remaining steps" ) ]
                            ]
                        , field "Retry the rule after"
                            []
                            [ selectInput [ testid "rule-retry-after", onInput SetRetry ] (String.fromInt model.retryAfterMs) (List.map (\( v, l ) -> ( String.fromInt v, l )) T.retryOptions) ]
                        ]
                     , div (css [ ( "font-size", "11px" ), ( "color", "var(--text-secondary)" ), ( "margin", "6px 0 8px" ) ])
                        [ text "Steps below run once, after any step in this rule fails (after that step's own fallbacks). Use them for a \"FAILED to …\" alert so you never get a success message for something that didn't happen." ]
                     ]
                        ++ List.map (\( k, a ) -> actionRow devices (RuleFallback k) True False a) model.ruleOnFailure
                        ++ [ button [ class "dm-btn dm-btn-sm", testid "rule-onfailure-add", onClick AddRuleFallback ] [ text "+ Add step" ]
                           , div (testid "rule-failure-explainer" :: css [ ( "margin-top", "10px" ), ( "font-size", "12px" ), ( "line-height", "1.5" ), ( "color", "var(--text-primary)" ), ( "padding", "8px 10px" ), ( "border-radius", "6px" ), ( "background", "rgba(148,163,184,0.08)" ) ])
                                [ strong [ style "color" "#ef4444" ] [ text "What will happen: " ]
                                , text
                                    (T.describeFailureBehavior model.policy
                                        model.retryAfterMs
                                        (List.length model.ruleOnFailure)
                                        (List.sum (List.map (List.length << T.fallbacks) (vals model.actions)))
                                    )
                                ]
                           ]
                    )
               , div [ class "dm-section-label" ] [ text "Settings" ]
               , div [ class "dm-form-grid" ]
                    [ field "Cooldown" [] [ selectInput [ testid "rule-cooldown", onInput SetCooldown ] (String.fromInt model.cooldownMs) (List.map (\( v, l ) -> ( String.fromInt v, l )) T.cooldownOptions) ] ]
               , acCooldownHint model
               , label [ class "dm-toggle-row" ]
                    [ span [ class "dm-field-label" ] [ text "Enabled" ]
                    , button
                        [ class
                            ("toggle"
                                ++ (if model.enabled then
                                        " on"

                                    else
                                        " "
                                   )
                            )
                        , onClick ToggleEnabled
                        ]
                        []
                    ]
               , case model.testResult of
                    Just triggered ->
                        div
                            (css
                                [ ( "padding", "8px 12px" )
                                , ( "border-radius", "6px" )
                                , ( "font-size", "13px" )
                                , ( "margin-bottom", "12px" )
                                , ( "background", ifElse triggered "rgba(34,197,94,0.1)" "rgba(148,163,184,0.1)" )
                                , ( "border", "1px solid " ++ ifElse triggered "rgba(34,197,94,0.3)" "rgba(148,163,184,0.3)" )
                                , ( "color", ifElse triggered "var(--accent-battery)" "var(--text-secondary)" )
                                ]
                            )
                            (text (ifElse triggered "Rule would trigger with current readings" "Rule would NOT trigger with current readings")
                                :: (case model.testNote of
                                        Just n ->
                                            [ div (testid "rule-test-note" :: css [ ( "margin-top", "4px" ), ( "font-size", "12px" ) ]) [ text n ] ]

                                        Nothing ->
                                            []
                                   )
                            )

                    Nothing ->
                        text ""
               , div [ class "dm-form-actions" ]
                    ((if model.editing /= Nothing then
                        [ button [ class "dm-btn", testid "rule-form-test-btn", onClick Test, A.disabled model.testing, style "margin-right" "auto" ]
                            [ text (ifElse model.testing "Testing..." "Test Rule") ]
                        ]

                      else
                        []
                     )
                        ++ [ button [ class "dm-btn", testid "rule-form-cancel-btn", onClick Cancel ] [ text "Cancel" ]
                           , button [ class "dm-btn dm-btn-primary", testid "rule-form-save-btn", onClick Save, A.disabled model.saving ]
                                [ text
                                    (if model.saving then
                                        "Saving..."

                                     else if model.editing /= Nothing then
                                        "Save Changes"

                                     else
                                        "Create Rule"
                                    )
                                ]
                           ]
                    )
               ]
        )


ifElse : Bool -> a -> a -> a
ifElse c a b =
    if c then
        a

    else
        b


{-| A rule driving an air conditioner: explain the cooldown, warn (with a fix) when it is under 10 minutes.
-}
acCooldownHint : Model -> Html Msg
acCooldownHint model =
    if not (touchesAc model) then
        text ""

    else
        let
            short =
                model.cooldownMs < Ac.minCooldownMs
        in
        div
            (testid "rule-ac-cooldown-hint"
                :: A.attribute "data-short" (ifElse short "true" "false")
                :: css
                    [ ( "font-size", "12px" )
                    , ( "margin-bottom", "12px" )
                    , ( "padding", "8px 10px" )
                    , ( "border-radius", "6px" )
                    , ( "color", ifElse short "#f59e0b" "var(--text-secondary)" )
                    , ( "background", ifElse short "rgba(245,158,11,0.1)" "rgba(148,163,184,0.08)" )
                    , ( "border", "1px solid " ++ ifElse short "rgba(245,158,11,0.35)" "rgba(148,163,184,0.2)" )
                    ]
            )
            (if short then
                [ text "An air conditioner's compressor must not start and stop every few minutes: give this rule a cooldown of at least 10 minutes."
                , button
                    [ type_ "button"
                    , class "dm-btn dm-btn-sm"
                    , testid "rule-ac-cooldown-fix"
                    , style "margin-left" "8px"
                    , onClick (SetCooldown (String.fromInt Ac.defaultCooldownMs))
                    ]
                    [ text "Use 30 minutes" ]
                ]

             else
                [ text "This rule drives an air conditioner: the cooldown keeps its compressor from starting and stopping too often." ]
            )
