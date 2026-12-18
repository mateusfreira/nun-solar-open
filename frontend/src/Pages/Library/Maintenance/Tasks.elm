module Pages.Library.Maintenance.Tasks exposing (Model, Msg, confirmed, init, isConfirm, show, update, view)

{-| The recurring tasks and the history inside the "Maintenance and
warranty" section of a Library item. A task repeats every so many days;
"Feito ✓" records that it was done (the server then counts the next date
from that day) and the record shows in the history. A maintenance can also
be recorded on its own. After every change the section's data is loaded
again, so the dates and the texts always come from the server.
-}

import Api
import Html exposing (Html, button, div, form, h4, input, label, p, span, strong, text)
import Html.Attributes as A exposing (attribute, class, disabled, type_, value)
import Html.Events exposing (onClick, onInput, onSubmit)
import Html.Keyed as Keyed
import Http
import I18n
import Json.Decode as D
import Pages.Library.Maintenance.Helpers as H exposing (DoneForm, ItemView, Log, LogForm, Task, TaskForm, Template)
import Ports
import Shared exposing (Shared, testid)


type alias Model =
    { today : String -- the house's date, from the server
    , tasks : List Task
    , logs : List Log
    , templates : Maybe ( String, List Template ) -- the category they were loaded for
    , done : Maybe ( String, DoneForm ) -- the task whose "done" form is open (one at a time)
    , adding : Maybe TaskForm
    , logging : Maybe LogForm
    , saving : Bool
    , doneError : Maybe String
    , taskError : Maybe String
    , logError : Maybe String
    }


init : Model
init =
    { today = ""
    , tasks = []
    , logs = []
    , templates = Nothing
    , done = Nothing
    , adding = Nothing
    , logging = Nothing
    , saving = False
    , doneError = Nothing
    , taskError = Nothing
    , logError = Nothing
    }


{-| What the server holds now. An open "done" form of a task that is gone is closed.
-}
show : ItemView -> Model -> Model
show v model =
    { model
        | today = v.today
        , tasks = v.tasks
        , logs = v.logs
        , done = model.done |> Maybe.andThen (\( id, f ) -> List.filter (\t -> t.id == id) v.tasks |> List.head |> Maybe.map (\_ -> ( id, f )))
    }


type DoneField
    = DoneDate
    | DoneNotes
    | DoneCost


type TaskField
    = TaskTitle
    | TaskEvery
    | TaskNext


type LogField
    = LogDate
    | LogWhat
    | LogNotes
    | LogCost


type Msg
    = OpenDone String
    | EditDone DoneField String
    | SubmitDone
    | CancelDone
    | DoneSaved (Result Http.Error ())
    | OpenAdd
    | GotTemplates String (Result Http.Error (List Template))
    | PickTemplate Bool Template
    | EditTask TaskField String
    | SubmitTask
    | CancelAdd
    | TaskSaved (Result Http.Error ())
    | OpenLog
    | EditLog LogField String
    | SubmitLog
    | CancelLog
    | LogSaved (Result Http.Error ())
    | AskDelete String String
    | Confirmed String
    | Deleted (Result Http.Error ())


taskKey : String
taskKey =
    "maint-task:"


logKey : String
logKey =
    "maint-log:"


{-| A key of this module's confirmation dialogs (the Library page owns the answer port).
-}
isConfirm : String -> Bool
isConfirm key =
    String.startsWith taskKey key || String.startsWith logKey key


{-| The person said yes to the dialog with this key.
-}
confirmed : String -> Msg
confirmed =
    Confirmed


nothing : D.Decoder ()
nothing =
    D.succeed ()


{-| The `Bool` asks for the section's data to be loaded again.
-}
update : { itemId : String, category : String } -> Msg -> Model -> ( Model, Cmd Msg, Bool )
update { itemId, category } msg model =
    case msg of
        OpenDone taskId ->
            ( { model | done = Just ( taskId, { date = model.today, notes = "", cost = "" } ), doneError = Nothing }, Cmd.none, False )

        EditDone field v ->
            ( { model
                | done =
                    model.done
                        |> Maybe.map
                            (Tuple.mapSecond
                                (\f ->
                                    case field of
                                        DoneDate ->
                                            { f | date = v }

                                        DoneNotes ->
                                            { f | notes = v }

                                        DoneCost ->
                                            { f | cost = v }
                                )
                            )
                , doneError = Nothing
              }
            , Cmd.none
            , False
            )

        SubmitDone ->
            case ( model.done, model.saving ) of
                ( Just ( taskId, f ), False ) ->
                    ( { model | saving = True, doneError = Nothing }
                    , Api.sendJson "POST" ("/api/maintenance/tasks/" ++ taskId ++ "/done") (H.encodeDone f) nothing DoneSaved
                    , False
                    )

                _ ->
                    ( model, Cmd.none, False )

        CancelDone ->
            ( { model | done = Nothing, doneError = Nothing }, Cmd.none, False )

        DoneSaved (Ok _) ->
            ( { model | saving = False, done = Nothing }, Cmd.none, True )

        DoneSaved (Err e) ->
            ( { model | saving = False, doneError = Just (Api.errorMessage e) }, Cmd.none, False )

        OpenAdd ->
            ( { model | adding = Just H.emptyTaskForm, taskError = Nothing }
            , if Maybe.map Tuple.first model.templates == Just category then
                Cmd.none

              else
                Api.getJson ("/api/maintenance/templates?category=" ++ category) H.templatesDecoder (GotTemplates category)
            , False
            )

        GotTemplates forCategory (Ok templates) ->
            ( { model | templates = Just ( forCategory, templates ) }, Cmd.none, False )

        GotTemplates _ (Err _) ->
            -- The suggestions are a convenience: without them the form still works.
            ( model, Cmd.none, False )

        PickTemplate portuguese template ->
            ( { model | adding = Maybe.map (H.applyTemplate portuguese template) model.adding, taskError = Nothing }, Cmd.none, False )

        EditTask field v ->
            ( { model
                | adding =
                    model.adding
                        |> Maybe.map
                            (\f ->
                                case field of
                                    TaskTitle ->
                                        { f | title = v }

                                    TaskEvery ->
                                        { f | every = v }

                                    TaskNext ->
                                        { f | next = v }
                            )
                , taskError = Nothing
              }
            , Cmd.none
            , False
            )

        SubmitTask ->
            case ( model.adding, model.saving ) of
                ( Just f, False ) ->
                    ( { model | saving = True, taskError = Nothing }
                    , Api.sendJson "POST" "/api/maintenance/tasks" (H.encodeTask itemId f) nothing TaskSaved
                    , False
                    )

                _ ->
                    ( model, Cmd.none, False )

        CancelAdd ->
            ( { model | adding = Nothing, taskError = Nothing }, Cmd.none, False )

        TaskSaved (Ok _) ->
            ( { model | saving = False, adding = Nothing }, Cmd.none, True )

        TaskSaved (Err e) ->
            ( { model | saving = False, taskError = Just (Api.errorMessage e) }, Cmd.none, False )

        OpenLog ->
            ( { model | logging = Just { date = model.today, what = "", notes = "", cost = "" }, logError = Nothing }, Cmd.none, False )

        EditLog field v ->
            ( { model
                | logging =
                    model.logging
                        |> Maybe.map
                            (\f ->
                                case field of
                                    LogDate ->
                                        { f | date = v }

                                    LogWhat ->
                                        { f | what = v }

                                    LogNotes ->
                                        { f | notes = v }

                                    LogCost ->
                                        { f | cost = v }
                            )
                , logError = Nothing
              }
            , Cmd.none
            , False
            )

        SubmitLog ->
            case ( model.logging, model.saving ) of
                ( Just f, False ) ->
                    ( { model | saving = True, logError = Nothing }
                    , Api.sendJson "POST" "/api/maintenance/logs" (H.encodeLog itemId f) nothing LogSaved
                    , False
                    )

                _ ->
                    ( model, Cmd.none, False )

        CancelLog ->
            ( { model | logging = Nothing, logError = Nothing }, Cmd.none, False )

        LogSaved (Ok _) ->
            ( { model | saving = False, logging = Nothing }, Cmd.none, True )

        LogSaved (Err e) ->
            ( { model | saving = False, logError = Just (Api.errorMessage e) }, Cmd.none, False )

        AskDelete key question ->
            ( model, Ports.confirmDialog ( key, question ), False )

        Confirmed key ->
            if String.startsWith taskKey key then
                ( model, Api.request "DELETE" ("/api/maintenance/tasks/" ++ String.dropLeft (String.length taskKey) key) Http.emptyBody nothing Deleted, False )

            else if String.startsWith logKey key then
                ( model, Api.request "DELETE" ("/api/maintenance/logs/" ++ String.dropLeft (String.length logKey) key) Http.emptyBody nothing Deleted, False )

            else
                ( model, Cmd.none, False )

        Deleted _ ->
            -- Also after an error (it may be gone already): the list then shows what the server holds.
            ( model, Cmd.none, True )



-- VIEW


{-| The two sub-blocks that go below the purchase form: tasks and history.
-}
view : Shared -> Model -> List (Html Msg)
view shared model =
    [ viewTasks shared model, viewHistory shared model ]


{-| A labelled input of the small forms (the same look as the purchase form).
-}
labelled : String -> (String -> Msg) -> String -> List (Html.Attribute Msg) -> Html Msg
labelled caption toMsg v attrs =
    label [] [ text caption, input (attrs ++ [ class "dm-input", value v, onInput toMsg ]) [] ]


{-| A day field without a caption of its own; `name` is what a screen reader says.
-}
dayField : String -> String -> (String -> Msg) -> String -> String -> Html Msg
dayField name today toMsg v id =
    input [ type_ "date", A.max today, attribute "aria-label" name, testid id, class "dm-input", value v, onInput toMsg ] []


actions : Shared -> Bool -> { save : String, saveId : String, cancel : Msg, cancelId : String } -> Html Msg
actions shared saving a =
    div [ class "maint-form-actions" ]
        [ button [ type_ "submit", class "dm-btn dm-btn-primary", disabled saving, testid a.saveId ] [ text (Shared.t shared a.save) ]
        , button [ type_ "button", class "dm-btn", onClick a.cancel, testid a.cancelId ] [ text (Shared.t shared "maintenance.cancel") ]
        ]


failure : String -> Maybe String -> List (Html Msg)
failure id error =
    case error of
        Just e ->
            [ p [ class "lib-error maint-form-wide", attribute "role" "alert", testid id ] [ text e ] ]

        Nothing ->
            []


viewTasks : Shared -> Model -> Html Msg
viewTasks shared model =
    let
        t =
            Shared.t shared
    in
    div [ class "maint-block" ]
        ([ h4 [] [ text (t "maintenance.tasks.title") ]
         , if List.isEmpty model.tasks then
            p [ class "lib-muted", testid "maint-tasks-empty" ] [ text (t "maintenance.tasks.empty") ]

           else
            Keyed.node "div" [ class "maint-tasks" ] (List.map (\task -> ( task.id, viewTask shared model task )) model.tasks)
         ]
            ++ (case model.adding of
                    Just f ->
                        [ viewAdd shared model f ]

                    Nothing ->
                        [ button [ type_ "button", class "dm-btn maint-add", onClick OpenAdd, testid "maint-task-add" ] [ text (t "maintenance.tasks.add") ] ]
               )
        )


viewTask : Shared -> Model -> Task -> Html Msg
viewTask shared model task =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared
    in
    div
        [ class
            (if task.active then
                "maint-task"

             else
                "maint-task is-inactive"
            )
        , testid ("maint-task-" ++ task.id)
        ]
        ([ div [ class "maint-task-main" ]
            [ strong [] [ text task.title ]
            , div [ class "maint-task-meta" ]
                [ span [ class ("lib-pill " ++ H.duePillClass task.status), testid ("maint-task-due-" ++ task.id), attribute "data-status" task.status ] [ text (H.dueText tv task.dueInDays) ]
                , span [ class "lib-muted" ] [ text (H.everyText tv task.everyDays) ]
                ]
            ]
         , div [ class "maint-task-actions" ]
            [ button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-primary", onClick (OpenDone task.id), testid ("maint-task-done-" ++ task.id) ] [ text (t "maintenance.tasks.done") ]
            , button
                [ type_ "button"
                , class "dm-btn dm-btn-sm dm-btn-danger"
                , onClick (AskDelete (taskKey ++ task.id) (t "maintenance.tasks.deleteConfirm"))
                , testid ("maint-task-delete-" ++ task.id)
                ]
                [ text (t "maintenance.tasks.delete") ]
            ]
         ]
            ++ (case model.done of
                    Just ( id, f ) ->
                        if id == task.id then
                            [ viewDone shared model f ]

                        else
                            []

                    Nothing ->
                        []
               )
        )


viewDone : Shared -> Model -> DoneForm -> Html Msg
viewDone shared model f =
    let
        t =
            Shared.t shared
    in
    form [ class "maint-form maint-inline-form", onSubmit SubmitDone, testid "maint-done-form" ]
        ([ dayField (t "maintenance.tasks.done") model.today (EditDone DoneDate) f.date "maint-done-date"
         , labelled (t "maintenance.done.notes") (EditDone DoneNotes) f.notes [ type_ "text", testid "maint-done-notes" ]
         , labelled (t "maintenance.done.cost") (EditDone DoneCost) f.cost [ type_ "number", A.step "0.01", A.min "0", testid "maint-done-cost" ]
         , actions shared model.saving { save = "maintenance.done.save", saveId = "maint-done-save", cancel = CancelDone, cancelId = "maint-done-cancel" }
         ]
            ++ failure "maint-done-error" model.doneError
        )


viewAdd : Shared -> Model -> TaskForm -> Html Msg
viewAdd shared model f =
    let
        t =
            Shared.t shared

        portuguese =
            shared.i18n.locale == I18n.PtBR

        chip template =
            button [ type_ "button", class "lib-chip", onClick (PickTemplate portuguese template), testid ("maint-template-" ++ template.id) ]
                [ text (H.templateTitle portuguese template) ]

        suggestions =
            case Maybe.map Tuple.second model.templates |> Maybe.withDefault [] of
                [] ->
                    []

                templates ->
                    [ div [ class "maint-suggestions maint-form-wide" ]
                        [ span [ class "lib-muted" ] [ text (t "maintenance.tasks.suggestions") ]
                        , div [ class "lib-chips" ] (List.map chip templates)
                        ]
                    ]
    in
    -- Keyed: the suggestions arrive after the form is shown, and the fields below must stay the same inputs.
    Keyed.node "form"
        [ class "maint-form maint-inline-form", onSubmit SubmitTask, testid "maint-task-form" ]
        (List.map (Tuple.pair "suggestions") suggestions
            ++ [ -- The title gets the whole row: a suggestion's title is long.
                 ( "title"
                 , label [ class "maint-form-wide" ]
                    [ text (t "maintenance.tasks.field.title")
                    , input [ type_ "text", testid "maint-task-title", class "dm-input", value f.title, onInput (EditTask TaskTitle) ] []
                    ]
                 )
               , ( "every", labelled (t "maintenance.tasks.field.every") (EditTask TaskEvery) f.every [ type_ "number", A.step "1", A.min "1", testid "maint-task-every" ] )
               , ( "next", labelled (t "maintenance.tasks.field.next") (EditTask TaskNext) f.next [ type_ "date", testid "maint-task-next" ] )
               , ( "actions", actions shared model.saving { save = "maintenance.tasks.save", saveId = "maint-task-save", cancel = CancelAdd, cancelId = "maint-task-cancel" } )
               ]
            ++ List.map (Tuple.pair "error") (failure "maint-task-error" model.taskError)
        )


viewHistory : Shared -> Model -> Html Msg
viewHistory shared model =
    let
        t =
            Shared.t shared
    in
    div [ class "maint-block" ]
        ([ h4 [] [ text (t "maintenance.history.title") ]
         , if List.isEmpty model.logs then
            p [ class "lib-muted", testid "maint-history-empty" ] [ text (t "maintenance.history.empty") ]

           else
            Keyed.node "div" [ class "maint-logs" ] (List.map (\entry -> ( entry.id, viewLog shared entry )) model.logs)
         ]
            ++ (case model.logging of
                    Just f ->
                        [ viewLogForm shared model f ]

                    Nothing ->
                        [ button [ type_ "button", class "dm-btn maint-add", onClick OpenLog, testid "maint-log-add" ] [ text (t "maintenance.history.add") ] ]
               )
        )


viewLog : Shared -> Log -> Html Msg
viewLog shared log =
    let
        t =
            Shared.t shared
    in
    div [ class "maint-log", testid ("maint-log-" ++ log.id) ]
        ([ span [ class "maint-log-date" ] [ text (H.dayMonthYear log.doneAt) ]
         , div [ class "maint-log-main" ]
            (strong [] [ text log.what ]
                :: (if String.isEmpty log.notes then
                        []

                    else
                        [ span [ class "lib-muted" ] [ text log.notes ] ]
                   )
            )
         ]
            ++ (case log.cost of
                    Just cost ->
                        [ span [ class "maint-log-cost" ] [ text (H.reais cost) ] ]

                    Nothing ->
                        []
               )
            ++ [ button
                    [ type_ "button"
                    , class "dm-btn dm-btn-sm dm-btn-danger"
                    , onClick (AskDelete (logKey ++ log.id) (t "maintenance.history.deleteConfirm"))
                    , testid ("maint-log-delete-" ++ log.id)
                    ]
                    [ text (t "maintenance.history.delete") ]
               ]
        )


viewLogForm : Shared -> Model -> LogForm -> Html Msg
viewLogForm shared model f =
    let
        t =
            Shared.t shared
    in
    form [ class "maint-form maint-inline-form", onSubmit SubmitLog, testid "maint-log-form" ]
        ([ dayField (t "maintenance.history.add") model.today (EditLog LogDate) f.date "maint-log-date"
         , labelled (t "maintenance.history.field.what") (EditLog LogWhat) f.what [ type_ "text", testid "maint-log-what" ]
         , labelled (t "maintenance.done.notes") (EditLog LogNotes) f.notes [ type_ "text", testid "maint-log-notes" ]
         , labelled (t "maintenance.done.cost") (EditLog LogCost) f.cost [ type_ "number", A.step "0.01", A.min "0", testid "maint-log-cost" ]
         , actions shared model.saving { save = "maintenance.done.save", saveId = "maint-log-save", cancel = CancelLog, cancelId = "maint-log-cancel" }
         ]
            ++ failure "maint-log-error" model.logError
        )
