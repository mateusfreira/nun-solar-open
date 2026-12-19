module Pages.Maintenance exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| The Maintenance page: the whole house at once. Three numbers (overdue
tasks, tasks of the next 30 days, warranties that end within 90 days), the
overdue and upcoming tasks of every item and of the house itself, the
warranty of every item that has one, and the latest history with a filter.
The task cards, the "done" form and the forms that add a task or a record
are the ones of the Library item's section (`Pages.Library.Maintenance.Tasks`).
A record of an item can get photos when the Library can keep files, which
the page asks the Library once. After every change the page is loaded again
from the server.
-}

import Api
import Html exposing (Html, a, div, h2, h3, p, section, span, strong, text)
import Html.Attributes exposing (attribute, class, href, style)
import Http
import Json.Decode as D
import Pages.Library.Maintenance as Section
import Pages.Library.Maintenance.Helpers as H exposing (Overview, WarrantyRow)
import Pages.Library.Maintenance.Tasks as Tasks
import Ports
import Shared exposing (Effect, Event, Shared, testid)
import Url


type alias Model =
    { overview : Maybe Overview
    , error : Maybe String
    , tasks : Tasks.Model
    , storageOk : Bool -- the Library can keep files (not known yet: it cannot)
    }


type Msg
    = Got (Result Http.Error Overview)
    | GotStorage (Result Http.Error Bool)
    | TasksMsg Tasks.Msg
    | Confirmed ( String, Bool )


load : Cmd Msg
load =
    Api.getJson "/api/maintenance/overview" H.overviewDecoder Got


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { overview = Nothing, error = Nothing, tasks = Tasks.init, storageOk = False }
    , Cmd.batch [ load, Api.getJson "/api/library/status" (D.field "ok" D.bool) GotStorage ]
    )


{-| The page is the whole house's: the cards say whose they are and the forms ask.
-}
context : Model -> Tasks.Context
context model =
    { item = Nothing, items = model.overview |> Maybe.map .items |> Maybe.withDefault [], storageOk = model.storageOk }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    case msg of
        Got (Ok overview) ->
            ( { model | overview = Just overview, error = Nothing, tasks = Tasks.show overview model.tasks }, Cmd.none, [] )

        Got (Err e) ->
            ( { model | error = Just (Api.errorMessage e) }, Cmd.none, [] )

        GotStorage result ->
            ( { model | storageOk = Result.withDefault False result }, Cmd.none, [] )

        TasksMsg m ->
            let
                ( tasks, cmd, after ) =
                    Tasks.update (context model) m model.tasks
            in
            ( { model | tasks = tasks }
            , Cmd.batch
                [ Cmd.map TasksMsg cmd
                , if after.reload then
                    load

                  else
                    Cmd.none
                ]
            , []
            )

        Confirmed ( key, True ) ->
            if Tasks.isConfirm key then
                update shared (TasksMsg (Tasks.confirmed key)) model

            else
                ( model, Cmd.none, [] )

        Confirmed _ ->
            ( model, Cmd.none, [] )


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Ports.confirmAnswer Confirmed


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.t shared
    in
    div [ class "lib-root maint-page", testid "maint-page" ]
        (h2 [] [ text (t "maintenance.page.title") ]
            :: (case ( model.overview, model.error ) of
                    ( Just overview, _ ) ->
                        [ viewNumbers shared overview
                        , block "maint-page-tasks" (t "maintenance.page.tasks") (List.map (Html.map TasksMsg) (Tasks.tasksBody shared (context model) model.tasks))
                        , block "maint-page-warranties" (t "maintenance.page.warranties") (viewWarranties shared overview.warranties)
                        , block "maint-page-history" (t "maintenance.history.title") (List.map (Html.map TasksMsg) (Tasks.historyBody shared (context model) model.tasks))
                        ]

                    ( Nothing, Just e ) ->
                        [ p [ class "lib-error", attribute "role" "alert", testid "maint-page-error" ] [ text e ] ]

                    ( Nothing, Nothing ) ->
                        [ p [ class "lib-muted" ] [ text (t "library.loading") ] ]
               )
        )


block : String -> String -> List (Html msg) -> Html msg
block id title body =
    section [ class "maint-section", testid id ] (h3 [] [ text title ] :: body)


{-| The three numbers; the first two warn only when there is something to do.
-}
viewNumbers : Shared -> Overview -> Html msg
viewNumbers shared overview =
    let
        t =
            Shared.t shared

        number id n words tone =
            div
                [ class
                    (if n > 0 then
                        "maint-number " ++ tone

                     else
                        "maint-number"
                    )
                ]
                [ strong [ testid id ] [ text (String.fromInt n) ], span [] [ text words ] ]
    in
    div [ class "maint-numbers" ]
        [ number "maint-overdue-count" overview.overdue (H.overdueLabel t overview.overdue) "is-bad"
        , number "maint-next30-count" overview.next30 (t "maintenance.page.next30") ""
        , number "maint-warranty-count" overview.warrantiesEnding (H.warrantiesLabel t overview.warrantiesEnding) "is-warn"
        ]


viewWarranties : Shared -> List WarrantyRow -> List (Html msg)
viewWarranties shared warranties =
    if List.isEmpty warranties then
        [ p [ class "lib-muted", testid "maint-page-warranties-empty" ] [ text (Shared.t shared "maintenance.page.warrantiesEmpty") ] ]

    else
        [ div [ class "maint-warranties" ] (List.map (viewWarranty shared) warranties) ]


{-| One item's warranty: its name (a link to the item in the Library), the
same line as in the item's section, and a bar filled to the share still left.
-}
viewWarranty : Shared -> WarrantyRow -> Html msg
viewWarranty shared w =
    let
        tone =
            case w.status of
                "ending" ->
                    " is-warn"

                "expired" ->
                    " is-bad"

                _ ->
                    ""
    in
    div [ class ("maint-warranty-row" ++ tone), testid ("maint-warranty-" ++ w.itemId), attribute "data-status" w.status ]
        (div [ class "maint-warranty" ]
            (a [ class "maint-item-link", href ("/library?item=" ++ Url.percentEncode w.itemId) ] [ text w.itemName ]
                :: Section.warrantyLine shared [] { until = w.until, daysLeft = Just w.daysLeft, status = w.status, source = w.source }
            )
            :: (case w.pct of
                    Just pct ->
                        [ div [ class "maint-bar", testid ("maint-warranty-bar-" ++ w.itemId), attribute "data-pct" (String.fromInt pct) ]
                            [ div [ class "maint-bar-fill", style "width" (String.fromInt pct ++ "%") ] [] ]
                        ]

                    Nothing ->
                        []
               )
        )
