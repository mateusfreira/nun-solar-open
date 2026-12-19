module Pages.Library.Maintenance.Tasks exposing (After, Context, Model, Msg, confirmed, historyBody, init, isConfirm, show, tasksBody, update, view)

{-| The recurring tasks and the history: inside the "Maintenance and
warranty" section of a Library item, and on the Maintenance page for the
whole house (the same cards and forms; see `Context`). A task repeats every
so many days; "Feito ✓" records that it was done (the server then counts
the next date from that day) and the record shows in the history. A
maintenance can also be recorded on its own. A record of an item can get
photos: they are sent one by one after the record is saved, and are kept in
the Library as documents of the item. After every change the data is
loaded again, so the dates and the texts always come from the server.
-}

import Api
import File exposing (File)
import Html exposing (Html, a, button, div, form, h4, input, label, option, p, select, span, strong, text)
import Html.Attributes as A exposing (attribute, class, disabled, href, selected, type_, value)
import Html.Events exposing (on, onClick, onInput, onSubmit)
import Html.Keyed as Keyed
import Http
import I18n
import Json.Decode as D
import Pages.Library.Maintenance.Helpers as H exposing (DoneForm, ItemRef, Log, LogForm, Photo, Task, TaskForm, Template)
import Ports
import Shared exposing (Shared, testid)


{-| Where the tasks and the history are shown. With `item`, in the section
of that Library item: everything is the item's, and a new task gets the
suggestions of its category. Without, on the Maintenance page: every card
and row says whose it is, and the forms ask (an item of `items`, or the
whole house). `storageOk` is whether the Library can keep files now:
without it no record takes photos.
-}
type alias Context =
    { item : Maybe { id : String, category : String }
    , items : List ItemRef
    , storageOk : Bool
    }


{-| What the caller does after a message: load the data again, and the
item's documents too when photos were added to them.
-}
type alias After =
    { reload : Bool, documents : Bool }


{-| The two forms that take photos.
-}
type PhotoForm
    = OfDone
    | OfLog


{-| The photos of a saved record (its log has this id) that are still to be
sent after the one on its way, and whether one before could not be sent.
-}
type alias Sending =
    { logId : String, rest : List File, failed : Bool }


type alias Model =
    { today : String -- the house's date, from the server
    , tasks : List Task
    , logs : List Log
    , filter : String -- the page's history filter (see `H.filterLogs`)
    , templates : Maybe ( String, List Template ) -- the category they were loaded for
    , done : Maybe ( String, DoneForm ) -- the task whose "done" form is open (one at a time)
    , adding : Maybe TaskForm
    , logging : Maybe LogForm
    , saving : Bool
    , doneError : Maybe String
    , taskError : Maybe String
    , logError : Maybe String
    , doneFiles : List File -- the photos chosen in the "done" form
    , logFiles : List File
    , sending : Maybe Sending -- the record is saved and its photos are on their way
    , photoFailed : Maybe PhotoForm -- the last record was saved, but not every photo of it
    }


init : Model
init =
    { today = ""
    , tasks = []
    , logs = []
    , filter = ""
    , templates = Nothing
    , done = Nothing
    , adding = Nothing
    , logging = Nothing
    , saving = False
    , doneError = Nothing
    , taskError = Nothing
    , logError = Nothing
    , doneFiles = []
    , logFiles = []
    , sending = Nothing
    , photoFailed = Nothing
    }


{-| What the server holds now. An open "done" form of a task that is gone is closed.
-}
show : { a | today : String, tasks : List Task, logs : List Log } -> Model -> Model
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
    = TaskItem
    | TaskTitle
    | TaskEvery
    | TaskNext


type LogField
    = LogItem
    | LogDate
    | LogWhat
    | LogNotes
    | LogCost


type Msg
    = OpenDone String
    | EditDone DoneField String
    | SubmitDone
    | CancelDone
    | DoneSaved (Result Http.Error String)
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
    | LogSaved (Result Http.Error String)
    | PickPhotos PhotoForm (List File)
    | PhotoSent PhotoForm (Result Http.Error ())
    | AskDelete String String
    | Confirmed String
    | Deleted (Result Http.Error ())
    | SetFilter String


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


nothingToDo : After
nothingToDo =
    { reload = False, documents = False }


reload : After
reload =
    { reload = True, documents = False }


{-| A form is not opened or closed while the photos of a saved record are still being sent.
-}
waitsForPhotos : Msg -> Bool
waitsForPhotos msg =
    case msg of
        OpenDone _ ->
            True

        CancelDone ->
            True

        OpenLog ->
            True

        CancelLog ->
            True

        _ ->
            False


{-| The record is saved (its log has this id): its photos are sent one
after the other, in the order they were chosen; with none to send, that is all.
-}
saved : PhotoForm -> String -> List File -> Model -> ( Model, Cmd Msg, After )
saved photoForm logId files model =
    case files of
        [] ->
            ( closed photoForm { model | saving = False }, Cmd.none, reload )

        first :: rest ->
            ( { model | sending = Just { logId = logId, rest = rest, failed = False } }, sendPhoto photoForm logId first, nothingToDo )


sendPhoto : PhotoForm -> String -> File -> Cmd Msg
sendPhoto photoForm logId file =
    Api.request "POST" (H.photoUploadUrl logId (File.name file)) (Http.fileBody file) nothing (PhotoSent photoForm)


{-| The form is closed and what was chosen in it forgotten.
-}
closed : PhotoForm -> Model -> Model
closed photoForm model =
    case photoForm of
        OfDone ->
            { model | done = Nothing, doneFiles = [] }

        OfLog ->
            { model | logging = Nothing, logFiles = [] }


update : Context -> Msg -> Model -> ( Model, Cmd Msg, After )
update ctx msg model =
    case ( model.sending, waitsForPhotos msg ) of
        ( Just _, True ) ->
            ( model, Cmd.none, nothingToDo )

        _ ->
            updateReady ctx msg model


updateReady : Context -> Msg -> Model -> ( Model, Cmd Msg, After )
updateReady ctx msg model =
    let
        -- A new task or record is the section's item's; on the page, the whole house's until another is chosen.
        itemId =
            ctx.item |> Maybe.map .id |> Maybe.withDefault ""
    in
    case msg of
        OpenDone taskId ->
            ( { model | done = Just ( taskId, { date = model.today, notes = "", cost = "" } ), doneError = Nothing, doneFiles = [], photoFailed = Nothing }, Cmd.none, nothingToDo )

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
            , nothingToDo
            )

        SubmitDone ->
            case ( model.done, model.saving ) of
                ( Just ( taskId, f ), False ) ->
                    ( { model | saving = True, doneError = Nothing }
                    , Api.sendJson "POST" ("/api/maintenance/tasks/" ++ taskId ++ "/done") (H.encodeDone f) (D.at [ "log", "id" ] D.string) DoneSaved
                    , nothingToDo
                    )

                _ ->
                    ( model, Cmd.none, nothingToDo )

        CancelDone ->
            ( closed OfDone { model | doneError = Nothing }, Cmd.none, nothingToDo )

        DoneSaved (Ok logId) ->
            let
                -- The record is of the task's item, or of the whole house.
                whose =
                    model.done
                        |> Maybe.andThen (\( taskId, _ ) -> List.filter (\task -> task.id == taskId) model.tasks |> List.head)
                        |> Maybe.andThen .itemId
                        |> Maybe.withDefault ""
            in
            saved OfDone
                logId
                (if H.takesPhotos ctx.storageOk whose then
                    model.doneFiles

                 else
                    []
                )
                model

        DoneSaved (Err e) ->
            ( { model | saving = False, doneError = Just (Api.errorMessage e) }, Cmd.none, nothingToDo )

        OpenAdd ->
            let
                empty =
                    H.emptyTaskForm
            in
            ( { model | adding = Just { empty | itemId = itemId }, taskError = Nothing, photoFailed = Nothing }
            , case ctx.item of
                Just { category } ->
                    if Maybe.map Tuple.first model.templates == Just category then
                        Cmd.none

                    else
                        Api.getJson ("/api/maintenance/templates?category=" ++ category) H.templatesDecoder (GotTemplates category)

                Nothing ->
                    Cmd.none
            , nothingToDo
            )

        GotTemplates forCategory (Ok templates) ->
            ( { model | templates = Just ( forCategory, templates ) }, Cmd.none, nothingToDo )

        GotTemplates _ (Err _) ->
            -- The suggestions are a convenience: without them the form still works.
            ( model, Cmd.none, nothingToDo )

        PickTemplate portuguese template ->
            ( { model | adding = Maybe.map (H.applyTemplate portuguese template) model.adding, taskError = Nothing }, Cmd.none, nothingToDo )

        EditTask field v ->
            ( { model
                | adding =
                    model.adding
                        |> Maybe.map
                            (\f ->
                                case field of
                                    TaskItem ->
                                        { f | itemId = v }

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
            , nothingToDo
            )

        SubmitTask ->
            case ( model.adding, model.saving ) of
                ( Just f, False ) ->
                    ( { model | saving = True, taskError = Nothing }
                    , Api.sendJson "POST" "/api/maintenance/tasks" (H.encodeTask f) nothing TaskSaved
                    , nothingToDo
                    )

                _ ->
                    ( model, Cmd.none, nothingToDo )

        CancelAdd ->
            ( { model | adding = Nothing, taskError = Nothing }, Cmd.none, nothingToDo )

        TaskSaved (Ok _) ->
            ( { model | saving = False, adding = Nothing }, Cmd.none, reload )

        TaskSaved (Err e) ->
            ( { model | saving = False, taskError = Just (Api.errorMessage e) }, Cmd.none, nothingToDo )

        OpenLog ->
            ( { model | logging = Just { itemId = itemId, date = model.today, what = "", notes = "", cost = "" }, logError = Nothing, logFiles = [], photoFailed = Nothing }
            , Cmd.none
            , nothingToDo
            )

        EditLog field v ->
            ( { model
                | logging =
                    model.logging
                        |> Maybe.map
                            (\f ->
                                case field of
                                    LogItem ->
                                        { f | itemId = v }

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

                -- A record of the whole house takes no photos: the ones chosen for an item are dropped.
                , logFiles =
                    if field == LogItem && v == "" then
                        []

                    else
                        model.logFiles
              }
            , Cmd.none
            , nothingToDo
            )

        SubmitLog ->
            case ( model.logging, model.saving ) of
                ( Just f, False ) ->
                    ( { model | saving = True, logError = Nothing }
                    , Api.sendJson "POST" "/api/maintenance/logs" (H.encodeLog f) (D.field "id" D.string) LogSaved
                    , nothingToDo
                    )

                _ ->
                    ( model, Cmd.none, nothingToDo )

        CancelLog ->
            ( closed OfLog { model | logError = Nothing }, Cmd.none, nothingToDo )

        LogSaved (Ok logId) ->
            saved OfLog
                logId
                (if H.takesPhotos ctx.storageOk (model.logging |> Maybe.map .itemId |> Maybe.withDefault "") then
                    model.logFiles

                 else
                    []
                )
                model

        LogSaved (Err e) ->
            ( { model | saving = False, logError = Just (Api.errorMessage e) }, Cmd.none, nothingToDo )

        AskDelete key question ->
            ( model, Ports.confirmDialog ( key, question ), nothingToDo )

        Confirmed key ->
            if String.startsWith taskKey key then
                ( model, Api.request "DELETE" ("/api/maintenance/tasks/" ++ String.dropLeft (String.length taskKey) key) Http.emptyBody nothing Deleted, nothingToDo )

            else if String.startsWith logKey key then
                ( model, Api.request "DELETE" ("/api/maintenance/logs/" ++ String.dropLeft (String.length logKey) key) Http.emptyBody nothing Deleted, nothingToDo )

            else
                ( model, Cmd.none, nothingToDo )

        Deleted _ ->
            -- Also after an error (it may be gone already): the list then shows what the server holds.
            ( model, Cmd.none, reload )

        SetFilter v ->
            ( { model | filter = v }, Cmd.none, nothingToDo )

        PickPhotos OfDone files ->
            ( { model | doneFiles = files }, Cmd.none, nothingToDo )

        PickPhotos OfLog files ->
            ( { model | logFiles = files }, Cmd.none, nothingToDo )

        PhotoSent photoForm result ->
            case model.sending of
                Just sending ->
                    let
                        failed =
                            sending.failed || Result.toMaybe result == Nothing
                    in
                    case sending.rest of
                        next :: rest ->
                            ( { model | sending = Just { sending | rest = rest, failed = failed } }, sendPhoto photoForm sending.logId next, nothingToDo )

                        [] ->
                            -- The last one: the record is there whatever happened to its photos, so the form is done.
                            ( closed photoForm
                                { model
                                    | saving = False
                                    , sending = Nothing
                                    , photoFailed =
                                        if failed then
                                            Just photoForm

                                        else
                                            Nothing
                                }
                            , Cmd.none
                            , { reload = True, documents = True }
                            )

                Nothing ->
                    ( model, Cmd.none, nothingToDo )



-- VIEW


{-| The two sub-blocks that go below the purchase form of an item: tasks and history.
-}
view : Shared -> Context -> Model -> List (Html Msg)
view shared ctx model =
    let
        block title body =
            div [ class "maint-block" ] (h4 [] [ text (Shared.t shared title) ] :: body)
    in
    [ block "maintenance.tasks.title" (tasksBody shared ctx model), block "maintenance.history.title" (historyBody shared ctx model) ]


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


{-| The value of a select's "none of them" option. Written as an attribute:
an empty `value` property is not written on a new option, whose value would
then be its text.
-}
noValue : Html.Attribute msg
noValue =
    attribute "value" ""


{-| The select of the page's forms: whose the new task or record is.
-}
itemSelect : Shared -> Context -> String -> (String -> Msg) -> String -> Html Msg
itemSelect shared ctx id toMsg chosen =
    let
        t =
            Shared.t shared
    in
    label []
        [ text (t "maintenance.page.item")
        , select [ class "dm-input", onInput toMsg, testid id ]
            (option [ noValue, selected (chosen == "") ] [ text (t "maintenance.page.house") ]
                :: List.map (\i -> option [ value i.id, selected (chosen == i.id) ] [ text i.name ]) ctx.items
            )
        ]


{-| On the page, whose a card or a row is, before its title.
-}
owner : Shared -> Context -> Maybe String -> List (Html Msg)
owner shared ctx itemName =
    case ctx.item of
        Just _ ->
            []

        Nothing ->
            [ span [ class "maint-owner" ] [ text (H.ownerName (Shared.t shared) itemName) ] ]


{-| The field of the "done" and "record" forms that takes the photos.
-}
photosField : Shared -> PhotoForm -> String -> Html Msg
photosField shared photoForm id =
    label [ class "maint-form-wide" ]
        [ text (Shared.t shared "maintenance.photos.add")
        , input
            [ type_ "file"
            , A.multiple True
            , A.accept "image/png,image/jpeg,image/webp"
            , class "maint-file"
            , testid id
            , on "change" (D.at [ "target", "files" ] (D.list File.decoder) |> D.map (PickPhotos photoForm))
            ]
            []
        ]


{-| The record of a form was saved but not every photo of it: said where
the form was (it is closed: the record is in the history).
-}
photoFailure : Shared -> Model -> PhotoForm -> String -> List (Html Msg)
photoFailure shared model photoForm id =
    if model.photoFailed == Just photoForm then
        failure id (Just (Shared.t shared "maintenance.photos.failed"))

    else
        []


failure : String -> Maybe String -> List (Html Msg)
failure id error =
    case error of
        Just e ->
            [ p [ class "lib-error maint-form-wide", attribute "role" "alert", testid id ] [ text e ] ]

        Nothing ->
            []


{-| The tasks: the cards (or that there are none), then the button that opens the "add" form, or that form.
-}
tasksBody : Shared -> Context -> Model -> List (Html Msg)
tasksBody shared ctx model =
    let
        t =
            Shared.t shared

        ( emptyId, emptyKey ) =
            case ctx.item of
                Just _ ->
                    ( "maint-tasks-empty", "maintenance.tasks.empty" )

                Nothing ->
                    ( "maint-page-tasks-empty", "maintenance.page.tasksEmpty" )
    in
    (if List.isEmpty model.tasks then
        p [ class "lib-muted", testid emptyId ] [ text (t emptyKey) ]

     else
        Keyed.node "div" [ class "maint-tasks" ] (List.map (\task -> ( task.id, viewTask shared ctx model task )) model.tasks)
    )
        :: photoFailure shared model OfDone "maint-done-error"
        ++ [ case model.adding of
                Just f ->
                    viewAdd shared ctx model f

                Nothing ->
                    button [ type_ "button", class "dm-btn maint-add", onClick OpenAdd, testid "maint-task-add" ] [ text (t "maintenance.tasks.add") ]
           ]


viewTask : Shared -> Context -> Model -> Task -> Html Msg
viewTask shared ctx model task =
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
            (owner shared ctx task.itemName
                ++ [ strong [] [ text task.title ]
                   , div [ class "maint-task-meta" ]
                        [ span [ class ("lib-pill " ++ H.duePillClass task.status), testid ("maint-task-due-" ++ task.id), attribute "data-status" task.status ] [ text (H.dueText tv task.dueInDays) ]
                        , span [ class "lib-muted" ] [ text (H.everyText tv task.everyDays) ]
                        ]
                   ]
            )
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
                            [ viewDone shared ctx model task f ]

                        else
                            []

                    Nothing ->
                        []
               )
        )


viewDone : Shared -> Context -> Model -> Task -> DoneForm -> Html Msg
viewDone shared ctx model task f =
    let
        t =
            Shared.t shared

        photos =
            if H.takesPhotos ctx.storageOk (Maybe.withDefault "" task.itemId) then
                [ photosField shared OfDone "maint-done-photos" ]

            else
                []
    in
    form [ class "maint-form maint-inline-form", onSubmit SubmitDone, testid "maint-done-form" ]
        ([ dayField (t "maintenance.tasks.done") model.today (EditDone DoneDate) f.date "maint-done-date"
         , labelled (t "maintenance.done.notes") (EditDone DoneNotes) f.notes [ type_ "text", testid "maint-done-notes" ]
         , labelled (t "maintenance.done.cost") (EditDone DoneCost) f.cost [ type_ "number", A.step "0.01", A.min "0", testid "maint-done-cost" ]
         ]
            ++ photos
            ++ actions shared model.saving { save = "maintenance.done.save", saveId = "maint-done-save", cancel = CancelDone, cancelId = "maint-done-cancel" }
            :: failure "maint-done-error" model.doneError
        )


viewAdd : Shared -> Context -> Model -> TaskForm -> Html Msg
viewAdd shared ctx model f =
    let
        t =
            Shared.t shared

        portuguese =
            shared.i18n.locale == I18n.PtBR

        chip template =
            button [ type_ "button", class "lib-chip", onClick (PickTemplate portuguese template), testid ("maint-template-" ++ template.id) ]
                [ text (H.templateTitle portuguese template) ]

        -- Suggestions are by the item's category: the page, where the item is still to be chosen, has none.
        suggestions =
            case ( ctx.item, Maybe.map Tuple.second model.templates |> Maybe.withDefault [] ) of
                ( Just _, first :: rest ) ->
                    [ div [ class "maint-suggestions maint-form-wide" ]
                        [ span [ class "lib-muted" ] [ text (t "maintenance.tasks.suggestions") ]
                        , div [ class "lib-chips" ] (List.map chip (first :: rest))
                        ]
                    ]

                _ ->
                    []

        whose =
            case ctx.item of
                Just _ ->
                    []

                Nothing ->
                    [ ( "item", itemSelect shared ctx "maint-task-item" (EditTask TaskItem) f.itemId ) ]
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
               ]
            ++ whose
            ++ [ ( "every", labelled (t "maintenance.tasks.field.every") (EditTask TaskEvery) f.every [ type_ "number", A.step "1", A.min "1", testid "maint-task-every" ] )
               , ( "next", labelled (t "maintenance.tasks.field.next") (EditTask TaskNext) f.next [ type_ "date", testid "maint-task-next" ] )
               , ( "actions", actions shared model.saving { save = "maintenance.tasks.save", saveId = "maint-task-save", cancel = CancelAdd, cancelId = "maint-task-cancel" } )
               ]
            ++ List.map (Tuple.pair "error") (failure "maint-task-error" model.taskError)
        )


{-| The history: on the page the filter first; then the rows (or that there
are none), then the button that opens the "record" form, or that form.
-}
historyBody : Shared -> Context -> Model -> List (Html Msg)
historyBody shared ctx model =
    let
        t =
            Shared.t shared

        ( filter, logs ) =
            case ctx.item of
                Just _ ->
                    ( [], model.logs )

                Nothing ->
                    ( [ select [ class "dm-input maint-filter", onInput SetFilter, attribute "aria-label" (t "maintenance.page.item"), testid "maint-history-filter" ]
                            (option [ noValue, selected (model.filter == "") ] [ text (t "maintenance.page.allItems") ]
                                :: option [ value "house", selected (model.filter == "house") ] [ text (t "maintenance.page.house") ]
                                :: List.map (\i -> option [ value i.id, selected (model.filter == i.id) ] [ text i.name ]) ctx.items
                            )
                      ]
                    , H.filterLogs model.filter model.logs
                    )
    in
    filter
        ++ [ if List.isEmpty logs then
                p [ class "lib-muted", testid "maint-history-empty" ] [ text (t "maintenance.history.empty") ]

             else
                Keyed.node "div" [ class "maint-logs" ] (List.map (\entry -> ( entry.id, viewLog shared ctx entry )) logs)
           ]
        ++ photoFailure shared model OfLog "maint-log-error"
        ++ [ case model.logging of
                Just f ->
                    viewLogForm shared ctx model f

                Nothing ->
                    button [ type_ "button", class "dm-btn maint-add", onClick OpenLog, testid "maint-log-add" ] [ text (t "maintenance.history.add") ]
           ]


viewLog : Shared -> Context -> Log -> Html Msg
viewLog shared ctx log =
    let
        t =
            Shared.t shared
    in
    div [ class "maint-log", testid ("maint-log-" ++ log.id) ]
        ([ span [ class "maint-log-date" ] [ text (H.dayMonthYear log.doneAt) ]
         , div [ class "maint-log-main" ]
            (owner shared ctx log.itemName
                ++ strong [] [ text log.what ]
                :: (if String.isEmpty log.notes then
                        []

                    else
                        [ span [ class "lib-muted" ] [ text log.notes ] ]
                   )
                ++ (if List.isEmpty log.photos then
                        []

                    else
                        [ div [ class "maint-log-photos" ] (List.map viewPhoto log.photos) ]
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


{-| A photo of a record: its file name, which opens the Library's download of the document.
-}
viewPhoto : Photo -> Html Msg
viewPhoto photo =
    a [ class "maint-photo", href (H.photoFileUrl photo.documentId), A.download photo.title, testid ("maint-log-photo-" ++ photo.documentId) ] [ text photo.title ]


viewLogForm : Shared -> Context -> Model -> LogForm -> Html Msg
viewLogForm shared ctx model f =
    let
        t =
            Shared.t shared

        whose =
            case ctx.item of
                Just _ ->
                    []

                Nothing ->
                    [ itemSelect shared ctx "maint-log-item" (EditLog LogItem) f.itemId ]

        photos =
            if H.takesPhotos ctx.storageOk f.itemId then
                [ photosField shared OfLog "maint-log-photos" ]

            else
                []
    in
    form [ class "maint-form maint-inline-form", onSubmit SubmitLog, testid "maint-log-form" ]
        (whose
            ++ [ dayField (t "maintenance.history.add") model.today (EditLog LogDate) f.date "maint-log-date"
               , labelled (t "maintenance.history.field.what") (EditLog LogWhat) f.what [ type_ "text", testid "maint-log-what" ]
               , labelled (t "maintenance.done.notes") (EditLog LogNotes) f.notes [ type_ "text", testid "maint-log-notes" ]
               , labelled (t "maintenance.done.cost") (EditLog LogCost) f.cost [ type_ "number", A.step "0.01", A.min "0", testid "maint-log-cost" ]
               ]
            ++ photos
            ++ actions shared model.saving { save = "maintenance.done.save", saveId = "maint-log-save", cancel = CancelLog, cancelId = "maint-log-cancel" }
            :: failure "maint-log-error" model.logError
        )
