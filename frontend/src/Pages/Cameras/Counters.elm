module Pages.Cameras.Counters exposing (Counter, Model, Msg, counterDecoder, init, subscriptions, update, view)

{-| Per-camera "counters" block: current values + a collapsed manager
(add / edit / run now / delete). A counter asks a vision model a question
about the picture on a schedule and publishes the number as a metric.
-}

import Api
import Dict exposing (Dict)
import Html exposing (Html, button, div, input, label, option, p, select, span, strong, text, textarea)
import Html.Attributes as A exposing (class, disabled, placeholder, selected, style, type_, value)
import Html.Events exposing (onCheck, onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Cameras.Helpers as H
import Ports
import Shared exposing (Shared, testid)
import TimeFmt


type alias Counter =
    { id : String
    , deviceId : String
    , name : String
    , metricName : String
    , prompt : String
    , intervalMinutes : Int
    , backend : String
    , minConfidence : String
    , enabled : Bool
    , lastRunAt : Maybe Int
    , lastValue : Maybe Float
    , lastConfidence : Maybe String
    , lastError : Maybe String
    , running : Bool
    }


counterDecoder : D.Decoder Counter
counterDecoder =
    let
        opt f dec def =
            D.oneOf [ D.field f (D.oneOf [ dec, D.null def ]), D.succeed def ]

        andMap =
            D.map2 (|>)
    in
    D.succeed Counter
        |> andMap (D.field "id" D.string)
        |> andMap (opt "deviceId" D.string "")
        |> andMap (opt "name" D.string "")
        |> andMap (opt "metricName" D.string "")
        |> andMap (opt "prompt" D.string "")
        |> andMap (opt "intervalMinutes" D.int 60)
        |> andMap (opt "backend" D.string "ollama")
        |> andMap (opt "minConfidence" D.string "medium")
        |> andMap (opt "enabled" D.bool True)
        |> andMap (opt "lastRunAt" (D.map Just D.int) Nothing)
        |> andMap (opt "lastValue" (D.map Just D.float) Nothing)
        |> andMap (opt "lastConfidence" (D.map Just D.string) Nothing)
        |> andMap (opt "lastError" (D.map Just D.string) Nothing)
        |> andMap (opt "running" D.bool False)


type alias Form =
    { name : String, metricName : String, prompt : String, intervalMinutes : Int, backend : String, minConfidence : String, enabled : Bool }


emptyForm : Form
emptyForm =
    { name = "", metricName = "", prompt = "", intervalMinutes = 60, backend = "ollama", minConfidence = "medium", enabled = True }


type Editing
    = New
    | Edit String


type alias Ui =
    { open : Bool, editing : Maybe Editing, form : Form, metricTouched : Bool, saving : Bool, error : String }


emptyUi : Ui
emptyUi =
    { open = False, editing = Nothing, form = emptyForm, metricTouched = False, saving = False, error = "" }


type alias RunState =
    { running : Bool, text : String, error : Bool }


type alias Model =
    { ui : Dict String Ui, runs : Dict String RunState }


init : Model
init =
    { ui = Dict.empty, runs = Dict.empty }


type Field
    = FName String
    | FMetric String
    | FPrompt String
    | FInterval String
    | FBackend String
    | FMinConf String
    | FEnabled Bool


type Msg
    = Toggle String
    | StartNew String
    | StartEdit Counter
    | SetField String Field
    | Save String
    | Cancel String
    | SaveDone String (Result Http.Error ())
    | Remove Counter
    | Confirmed ( String, Bool )
    | Removed String (Result Http.Error ())
    | RunNow Counter
    | RunDone String (Result Http.Error RunOutcome)


type alias RunOutcome =
    { status : String, value : Float, confidence : String, durationMs : Int, error : Maybe String }


runDecoder : D.Decoder RunOutcome
runDecoder =
    D.map5 RunOutcome
        (D.oneOf [ D.field "status" D.string, D.succeed "error" ])
        (D.oneOf [ D.field "value" D.float, D.succeed 0 ])
        (D.oneOf [ D.field "confidence" D.string, D.succeed "low" ])
        (D.oneOf [ D.field "durationMs" D.int, D.succeed 0 ])
        (D.maybe (D.field "error" D.string))


uiOf : String -> Model -> Ui
uiOf deviceId model =
    Dict.get deviceId model.ui |> Maybe.withDefault emptyUi


setUi : String -> Ui -> Model -> Model
setUi deviceId ui model =
    { model | ui = Dict.insert deviceId ui model.ui }


applyField : Field -> Ui -> Ui
applyField field ui =
    let
        f =
            ui.form
    in
    case field of
        FName v ->
            { ui
                | form =
                    { f
                        | name = v
                        , metricName =
                            if ui.metricTouched then
                                f.metricName

                            else
                                H.slug v
                    }
            }

        FMetric v ->
            { ui | metricTouched = True, form = { f | metricName = v } }

        FPrompt v ->
            { ui | form = { f | prompt = v } }

        FInterval v ->
            { ui | form = { f | intervalMinutes = max 5 (String.toInt v |> Maybe.withDefault 0) } }

        FBackend v ->
            { ui | form = { f | backend = v } }

        FMinConf v ->
            { ui | form = { f | minConfidence = v } }

        FEnabled v ->
            { ui | form = { f | enabled = v } }


{-| The Bool says the counter list changed (the page reloads it).
-}
update : Msg -> Model -> ( Model, Cmd Msg, Bool )
update msg model =
    case msg of
        Toggle deviceId ->
            let
                ui =
                    uiOf deviceId model
            in
            ( setUi deviceId { ui | open = not ui.open } model, Cmd.none, False )

        StartNew deviceId ->
            ( setUi deviceId { emptyUi | open = True, editing = Just New } model, Cmd.none, False )

        StartEdit c ->
            let
                ui =
                    uiOf c.deviceId model
            in
            ( setUi c.deviceId
                { ui
                    | editing = Just (Edit c.id)
                    , metricTouched = True
                    , error = ""
                    , form = { name = c.name, metricName = c.metricName, prompt = c.prompt, intervalMinutes = c.intervalMinutes, backend = c.backend, minConfidence = c.minConfidence, enabled = c.enabled }
                }
                model
            , Cmd.none
            , False
            )

        SetField deviceId field ->
            ( setUi deviceId (applyField field (uiOf deviceId model)) model, Cmd.none, False )

        Cancel deviceId ->
            let
                ui =
                    uiOf deviceId model
            in
            ( setUi deviceId { ui | editing = Nothing, error = "" } model, Cmd.none, False )

        Save deviceId ->
            let
                ui =
                    uiOf deviceId model

                f =
                    ui.form

                name =
                    String.trim f.name

                metric =
                    case String.trim f.metricName of
                        "" ->
                            H.slug f.name

                        m ->
                            m

                prompt =
                    case String.trim f.prompt of
                        "" ->
                            H.defaultEggPrompt

                        p_ ->
                            p_

                fields =
                    [ ( "name", E.string name )
                    , ( "metricName", E.string metric )
                    , ( "prompt", E.string prompt )
                    , ( "intervalMinutes", E.int f.intervalMinutes )
                    , ( "backend", E.string f.backend )
                    , ( "minConfidence", E.string f.minConfidence )
                    , ( "enabled", E.bool f.enabled )
                    ]
            in
            if name == "" then
                ( setUi deviceId { ui | error = "Give the counter a name" } model, Cmd.none, False )

            else if metric == "" then
                ( setUi deviceId { ui | error = "Metric name is required" } model, Cmd.none, False )

            else
                case ui.editing of
                    Just New ->
                        ( setUi deviceId { ui | saving = True, error = "" } model
                        , Api.sendJson "POST" "/api/cameras/counters" (E.object (fields ++ [ ( "deviceId", E.string deviceId ) ])) (D.succeed ()) (SaveDone deviceId)
                        , False
                        )

                    Just (Edit id) ->
                        ( setUi deviceId { ui | saving = True, error = "" } model
                        , Api.sendJson "PUT" ("/api/cameras/counters/" ++ id) (E.object fields) (D.succeed ()) (SaveDone deviceId)
                        , False
                        )

                    Nothing ->
                        ( model, Cmd.none, False )

        SaveDone deviceId (Ok _) ->
            let
                ui =
                    uiOf deviceId model
            in
            ( setUi deviceId { ui | saving = False, editing = Nothing } model, Cmd.none, True )

        SaveDone deviceId (Err e) ->
            let
                ui =
                    uiOf deviceId model
            in
            ( setUi deviceId { ui | saving = False, error = Api.errorMessage e } model, Cmd.none, False )

        Remove c ->
            ( model
            , Ports.confirmDialog ( "counter:" ++ c.deviceId ++ ":" ++ c.id, "Delete counter \"" ++ c.name ++ "\"? Rules using " ++ c.metricName ++ " will stop firing." )
            , False
            )

        Confirmed ( key, True ) ->
            case String.split ":" key of
                [ "counter", deviceId, id ] ->
                    ( model, Api.request "DELETE" ("/api/cameras/counters/" ++ id) Http.emptyBody (D.succeed ()) (Removed deviceId), False )

                _ ->
                    ( model, Cmd.none, False )

        Confirmed _ ->
            ( model, Cmd.none, False )

        Removed _ (Ok _) ->
            ( model, Cmd.none, True )

        Removed deviceId (Err e) ->
            let
                ui =
                    uiOf deviceId model
            in
            ( setUi deviceId { ui | error = Api.errorMessage e } model, Cmd.none, True )

        RunNow c ->
            ( { model | runs = Dict.insert c.id { running = True, text = "Analysing… (about a minute on the local model)", error = False } model.runs }
            , Http.request
                { method = "POST"
                , headers = []
                , url = "/api/cameras/counters/" ++ c.id ++ "/run"
                , body = Http.emptyBody
                , expect =
                    Http.expectStringResponse (RunDone c.id)
                        (\resp ->
                            case resp of
                                Http.GoodStatus_ _ body ->
                                    D.decodeString runDecoder body |> Result.mapError (D.errorToString >> Http.BadBody)

                                Http.BadStatus_ meta body ->
                                    case D.decodeString (D.field "error" D.string) body of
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
                , timeout = Just 600000
                , tracker = Nothing
                }
            , False
            )

        RunDone id (Ok out) ->
            let
                txt =
                    case out.status of
                        "published" ->
                            "Counted " ++ String.fromFloat out.value ++ " (" ++ out.confidence ++ " confidence, " ++ String.fromInt (round (toFloat out.durationMs / 1000)) ++ " s)"

                        "low_confidence" ->
                            "Counted " ++ String.fromFloat out.value ++ " but confidence is low — not published"

                        s ->
                            Maybe.withDefault s out.error
            in
            ( { model | runs = Dict.insert id { running = False, text = txt, error = out.status == "error" || out.status == "busy" } model.runs }, Cmd.none, True )

        RunDone id (Err e) ->
            ( { model | runs = Dict.insert id { running = False, text = Api.errorMessage e, error = True } model.runs }, Cmd.none, True )


subscriptions : Sub Msg
subscriptions =
    Ports.confirmAnswer Confirmed


fieldLabel : String -> List (Html.Attribute Msg) -> Html Msg -> Html Msg
fieldLabel title attrs control =
    label (class "dm-field" :: attrs) [ span [ class "dm-field-label" ] [ text title ], control ]


view : Shared -> String -> List Counter -> Model -> Html Msg
view shared deviceId counters model =
    let
        ui =
            uiOf deviceId model

        live metric =
            Dict.get deviceId shared.readings |> Maybe.andThen (Dict.get metric)

        valueLine c =
            let
                reading =
                    live c.metricName

                v =
                    case reading of
                        Just r ->
                            Just r.value

                        Nothing ->
                            c.lastValue

                at =
                    case reading of
                        Just r ->
                            Just r.timestamp

                        Nothing ->
                            c.lastRunAt

                lowOnly =
                    reading == Nothing && c.lastConfidence == Just "low"
            in
            div [ testid ("camera-counter-value-" ++ deviceId ++ "-" ++ c.metricName), style "display" "flex", style "flex-wrap" "wrap", style "gap" "6px", style "align-items" "baseline", style "font-size" "13px" ]
                ([ span [ style "color" "var(--text-primary)", style "font-weight" "600" ] [ text (c.name ++ ":") ]
                 , span [ style "color" "var(--text-primary)", style "font-size" "15px", style "font-weight" "700" ] [ text (Maybe.map String.fromFloat v |> Maybe.withDefault "—") ]
                 ]
                    ++ (case at of
                            Just ts ->
                                [ span [ style "color" "var(--text-secondary)", style "font-size" "11px" ] [ text ("· updated " ++ TimeFmt.hhmm shared.zone ts) ] ]

                            Nothing ->
                                []
                       )
                    ++ (if lowOnly then
                            [ span [ style "color" "#f59e0b", style "font-size" "11px" ] [ text "(low confidence, not published)" ] ]

                        else
                            []
                       )
                    ++ (if not c.enabled then
                            [ span [ style "color" "var(--text-secondary)", style "font-size" "11px" ] [ text "(paused)" ] ]

                        else
                            []
                       )
                    ++ (case c.lastError of
                            Just e ->
                                [ span [ testid ("camera-counter-error-" ++ c.id), style "color" "#ef4444", style "font-size" "11px" ] [ text ("⚠ " ++ e) ] ]

                            Nothing ->
                                []
                       )
                )

        runOf c =
            Dict.get c.id model.runs

        row c =
            let
                rs =
                    runOf c

                isRunning =
                    Maybe.map .running rs == Just True || c.running
            in
            div [ testid ("counter-row-" ++ c.id), style "background" "var(--bg-primary)", style "border" "1px solid var(--border)", style "border-radius" "8px", style "padding" "8px 10px", style "font-size" "12px" ]
                ([ div [ style "display" "flex", style "justify-content" "space-between", style "gap" "8px", style "flex-wrap" "wrap", style "align-items" "center" ]
                    [ div [ style "color" "var(--text-primary)" ]
                        [ strong [] [ text c.name ]
                        , text " "
                        , span [ style "color" "var(--text-secondary)" ]
                            [ text
                                ("· "
                                    ++ c.metricName
                                    ++ " · every "
                                    ++ String.fromInt c.intervalMinutes
                                    ++ " min · "
                                    ++ (if c.backend == "ollama" then
                                            "local Ollama"

                                        else
                                            "Claude"
                                       )
                                    ++ " · min "
                                    ++ c.minConfidence
                                )
                            ]
                        ]
                    , div [ style "display" "flex", style "gap" "6px" ]
                        [ button [ class "dm-btn dm-btn-sm", testid ("counter-run-" ++ c.id), onClick (RunNow c), disabled isRunning ]
                            [ text
                                (if isRunning then
                                    "Analysing…"

                                 else
                                    "Run now"
                                )
                            ]
                        , button [ class "dm-btn dm-btn-sm", testid ("counter-edit-" ++ c.id), onClick (StartEdit c) ] [ text "Edit" ]
                        , button [ class "dm-btn dm-btn-sm dm-btn-danger", testid ("counter-delete-" ++ c.id), onClick (Remove c) ] [ text "Delete" ]
                        ]
                    ]
                 , div [ style "color" "var(--text-secondary)", style "margin-top" "4px", style "font-style" "italic" ] [ text ("“" ++ c.prompt ++ "”") ]
                 ]
                    ++ (case rs of
                            Just r ->
                                if r.text /= "" then
                                    [ div
                                        [ testid ("counter-run-result-" ++ c.id)
                                        , style "margin-top" "4px"
                                        , style "color"
                                            (if r.error then
                                                "#ef4444"

                                             else
                                                "#22c55e"
                                            )
                                        ]
                                        [ text r.text ]
                                    ]

                                else
                                    []

                            Nothing ->
                                []
                       )
                )

        f =
            ui.form

        formView =
            div [ testid "counter-form", style "background" "var(--bg-primary)", style "border" "1px solid var(--border)", style "border-radius" "8px", style "padding" "10px", style "display" "flex", style "flex-direction" "column", style "gap" "8px" ]
                ([ div [ style "display" "flex", style "gap" "8px", style "flex-wrap" "wrap" ]
                    [ fieldLabel "Name" [ style "flex" "2", style "min-width" "140px" ] (input [ class "dm-input", testid "counter-name", value f.name, placeholder "🥚 Egg count", onInput (SetField deviceId << FName) ] [])
                    , fieldLabel "Metric name (for rules)"
                        [ style "flex" "1.5", style "min-width" "120px" ]
                        (input [ class "dm-input", testid "counter-metric", value f.metricName, placeholder "egg_count", disabled (ui.editing /= Just New), onInput (SetField deviceId << FMetric) ] [])
                    ]
                 , fieldLabel "What to count (the question sent with the picture)" [] (textarea [ class "dm-input", testid "counter-prompt", A.rows 2, value f.prompt, placeholder H.defaultEggPrompt, onInput (SetField deviceId << FPrompt) ] [])
                 , div [ style "display" "flex", style "gap" "8px", style "flex-wrap" "wrap" ]
                    [ fieldLabel "Every (min)" [ style "flex" "1", style "min-width" "90px" ] (input [ class "dm-input", testid "counter-interval", type_ "number", A.min "5", A.max "1440", value (String.fromInt f.intervalMinutes), onInput (SetField deviceId << FInterval) ] [])
                    , fieldLabel "Model"
                        [ style "flex" "1.5", style "min-width" "150px" ]
                        (select [ class "dm-input", testid "counter-backend", onInput (SetField deviceId << FBackend) ]
                            [ option [ value "ollama", selected (f.backend == "ollama") ] [ text "Local Ollama (mac-server)" ]
                            , option [ value "claude", selected (f.backend == "claude") ] [ text "Claude" ]
                            ]
                        )
                    , fieldLabel "Publish when confidence ≥"
                        [ style "flex" "1", style "min-width" "120px" ]
                        (select [ class "dm-input", testid "counter-min-confidence", onInput (SetField deviceId << FMinConf) ]
                            [ option [ value "low", selected (f.minConfidence == "low") ] [ text "low (always)" ]
                            , option [ value "medium", selected (f.minConfidence == "medium") ] [ text "medium" ]
                            , option [ value "high", selected (f.minConfidence == "high") ] [ text "high" ]
                            ]
                        )
                    , fieldLabel "Enabled" [ style "flex" "0.8", style "min-width" "80px", style "align-self" "flex-end" ] (input [ type_ "checkbox", testid "counter-enabled", A.checked f.enabled, onCheck (SetField deviceId << FEnabled) ] [])
                    ]
                 ]
                    ++ (if ui.error /= "" then
                            [ div [ style "color" "#ef4444", style "font-size" "12px" ] [ text ui.error ] ]

                        else
                            []
                       )
                    ++ [ div [ style "display" "flex", style "gap" "8px" ]
                            [ button [ class "dm-btn dm-btn-sm dm-btn-primary", testid "counter-save", onClick (Save deviceId), disabled ui.saving ]
                                [ text
                                    (if ui.saving then
                                        "Saving…"

                                     else
                                        "Save"
                                    )
                                ]
                            , button [ class "dm-btn dm-btn-sm", testid "counter-cancel", onClick (Cancel deviceId) ] [ text "Cancel" ]
                            ]
                       ]
                )
    in
    div [ testid ("camera-counters-" ++ deviceId), style "margin-top" "10px", style "display" "flex", style "flex-direction" "column", style "gap" "6px" ]
        (List.map valueLine counters
            ++ [ div [ style "display" "flex", style "gap" "8px", style "align-items" "center" ]
                    (button [ class "dm-btn dm-btn-sm", testid ("counters-toggle-" ++ deviceId), onClick (Toggle deviceId) ]
                        [ text
                            (if ui.open then
                                "Hide counters"

                             else
                                "Counters (" ++ String.fromInt (List.length counters) ++ ")"
                            )
                        ]
                        :: (if ui.open && ui.editing == Nothing then
                                [ button [ class "dm-btn dm-btn-sm dm-btn-primary", testid ("counter-add-" ++ deviceId), onClick (StartNew deviceId) ] [ text "+ Add counter" ] ]

                            else
                                []
                           )
                    )
               ]
            ++ (if ui.open then
                    [ div [ style "display" "flex", style "flex-direction" "column", style "gap" "8px" ]
                        ((if List.isEmpty counters && ui.editing == Nothing then
                            [ p [ style "margin" "0", style "font-size" "12px", style "color" "var(--text-secondary)" ]
                                [ text "No counters yet. A counter asks a vision model a question about the picture on a schedule (e.g. “how many eggs?”) and publishes the number as a metric for rules." ]
                            ]

                          else
                            []
                         )
                            ++ List.map row counters
                            ++ (if ui.editing /= Nothing then
                                    [ formView ]

                                else
                                    []
                               )
                            ++ (if ui.error /= "" && ui.editing == Nothing then
                                    [ div [ style "color" "#ef4444", style "font-size" "12px" ] [ text ui.error ] ]

                                else
                                    []
                               )
                        )
                    ]

                else
                    []
               )
        )
