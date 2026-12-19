module Pages.Library.Maintenance exposing (Model, Msg, confirmed, fromJs, init, isConfirm, isMessage, load, refresh, update, view, warrantyLine)

{-| "Maintenance and warranty" section of a Library item: when and where it
was bought, and until when the warranty lasts. The fields can be typed, or
read from a receipt / warranty photo: the file goes to the server through
js/islands/maintenance.js, a model reads it (the local one first) and fills
the form for the person to check. Store, price and warranty can also come
from a model of the off-grid planner's catalog. Nothing is saved before Save.
Below the form come the item's recurring tasks and its history (`Tasks`).
-}

import Api
import Html exposing (Html, button, div, form, h3, input, label, p, section, span, strong, text)
import Html.Attributes as A exposing (attribute, class, disabled, type_, value)
import Html.Events exposing (on, onClick, onInput, onSubmit)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Library.Maintenance.Helpers as H exposing (CatalogModel, Field(..), Form, ItemView, Warranty)
import Pages.Library.Maintenance.Tasks as Tasks
import Ports
import Shared exposing (Shared, testid)


type Receipt
    = NoReceipt
    | Reading
    | ReadBy String
    | Failed


type alias Model =
    { loaded : Bool
    , warranty : Warranty
    , source : String
    , form : Form
    , saving : Bool
    , saved : Bool
    , error : Maybe String
    , receipt : Receipt
    , catalogOpen : Bool
    , catalogApplied : Maybe String -- the name of the catalog model just chosen
    , tasks : Tasks.Model
    }


init : Model
init =
    { loaded = False
    , warranty = { until = Nothing, daysLeft = Nothing, status = "none" }
    , source = "typed"
    , form = H.emptyForm
    , saving = False
    , saved = False
    , error = Nothing
    , receipt = NoReceipt
    , catalogOpen = False
    , catalogApplied = Nothing
    , tasks = Tasks.init
    }


load : String -> Cmd Msg
load itemId =
    Api.getJson ("/api/maintenance/items/" ++ itemId) H.itemViewDecoder (Got itemId)


type Msg
    = Got String (Result Http.Error ItemView)
    | Edit Field String
    | Submit
    | Saved String (Result Http.Error ItemView)
    | Chose D.Value D.Value
    | ToggleCatalog
    | PickCatalog String
    | FromJs D.Value
    | TasksMsg Tasks.Msg
    | Reloaded String (Result Http.Error ItemView)


{-| A message of js/islands/maintenance.js (the Library page owns the port subscription).
-}
isMessage : D.Value -> Bool
isMessage v =
    D.decodeValue (D.field "kind" D.string) v |> Result.map (String.startsWith "maintenance.") |> Result.withDefault False


fromJs : D.Value -> Msg
fromJs =
    FromJs


{-| A key of one of the section's confirmation dialogs (the Library page owns the answer port).
-}
isConfirm : String -> Bool
isConfirm =
    Tasks.isConfirm


{-| The person said yes to the dialog with this key.
-}
confirmed : String -> Msg
confirmed key =
    TasksMsg (Tasks.confirmed key)


{-| What the server holds: the warranty line, the form, the tasks and the history.
-}
show : ItemView -> Model -> Model
show v model =
    { model
        | loaded = True
        , warranty = v.warranty
        , source = v.ownership |> Maybe.map .warrantySource |> Maybe.withDefault "typed"
        , form = H.formOf v.ownership
        , saving = False
        , error = Nothing
        , tasks = Tasks.show v model.tasks
    }


{-| The `Bool` says the item's documents changed (the receipt was kept as
one, or photos were added to a record).
-}
update : { itemId : String, category : String, storageOk : Bool } -> Msg -> Model -> ( Model, Cmd Msg, Bool )
update { itemId, category, storageOk } msg model =
    case msg of
        Got forItem result ->
            if forItem /= itemId then
                ( model, Cmd.none, False )

            else
                case result of
                    Ok v ->
                        ( show v model, Cmd.none, False )

                    Err e ->
                        ( { model | error = Just (Api.errorMessage e) }, Cmd.none, False )

        Edit field v ->
            ( { model | form = H.setField field v model.form, saved = False, error = Nothing, catalogApplied = Nothing }, Cmd.none, False )

        Submit ->
            if model.saving then
                ( model, Cmd.none, False )

            else
                ( { model | saving = True, saved = False, error = Nothing }
                , Api.sendJson "PUT" ("/api/maintenance/items/" ++ itemId ++ "/ownership") (H.encodeForm model.form) H.itemViewDecoder (Saved itemId)
                , False
                )

        Saved forItem result ->
            if forItem /= itemId then
                ( model, Cmd.none, False )

            else
                case result of
                    Ok v ->
                        ( show v { model | saved = True }, Cmd.none, False )

                    Err e ->
                        ( { model | saving = False, error = Just (Api.errorMessage e) }, Cmd.none, False )

        Chose files target ->
            ( { model | receipt = Reading }
            , Ports.js
                (E.object
                    [ ( "kind", E.string "maintenance.receipt" )
                    , ( "itemId", E.string itemId )
                    , ( "files", files )
                    , ( "input", target )
                    , ( "keep", E.bool storageOk )
                    ]
                )
            , False
            )

        ToggleCatalog ->
            ( { model | catalogOpen = not model.catalogOpen }, Cmd.none, False )

        PickCatalog id ->
            case List.filter (\m -> m.id == id) (H.catalogModels category) |> List.head of
                Just m ->
                    ( { model | form = H.applyCatalog m model.form, catalogOpen = False, catalogApplied = Just m.name, saved = False, error = Nothing }, Cmd.none, False )

                Nothing ->
                    ( model, Cmd.none, False )

        FromJs v ->
            let
                str key =
                    D.decodeValue (D.field key D.string) v |> Result.withDefault ""

                f =
                    model.form
            in
            if str "itemId" /= itemId then
                ( model, Cmd.none, False )

            else
                case str "kind" of
                    "maintenance.receiptRead" ->
                        case D.decodeValue (D.field "fields" H.foundDecoder) v of
                            Ok found ->
                                ( { model | form = H.applyReceipt found f, receipt = ReadBy (str "provider"), saved = False, error = Nothing, catalogApplied = Nothing }, Cmd.none, False )

                            Err _ ->
                                ( { model | receipt = Failed }, Cmd.none, False )

                    "maintenance.receiptFailed" ->
                        ( { model | receipt = Failed }, Cmd.none, False )

                    "maintenance.receiptKept" ->
                        ( { model | form = { f | receiptDocumentId = Just (str "documentId") } }, Cmd.none, True )

                    _ ->
                        ( model, Cmd.none, False )

        TasksMsg m ->
            let
                ( tasks, cmd, after ) =
                    Tasks.update (tasksContext itemId category storageOk) m model.tasks
            in
            ( { model | tasks = tasks }
            , Cmd.batch
                [ Cmd.map TasksMsg cmd
                , if after.reload then
                    refresh itemId

                  else
                    Cmd.none
                ]
            , after.documents
            )

        Reloaded forItem (Ok v) ->
            -- After a task or the history changed: only they are refreshed, what is typed in the purchase form stays.
            if forItem == itemId then
                ( { model | tasks = Tasks.show v model.tasks }, Cmd.none, False )

            else
                ( model, Cmd.none, False )

        Reloaded _ (Err _) ->
            ( model, Cmd.none, False )


{-| The tasks and the history again (a document that was a photo of a
record may be gone). What is typed in the purchase form stays.
-}
refresh : String -> Cmd Msg
refresh itemId =
    Api.getJson ("/api/maintenance/items/" ++ itemId) H.itemViewDecoder (Reloaded itemId)


{-| The tasks and the history below are the item's own.
-}
tasksContext : String -> String -> Bool -> Tasks.Context
tasksContext itemId category storageOk =
    { item = Just { id = itemId, category = category }, items = [], storageOk = storageOk }


{-| `storageOk`: whether the Library can keep files now (photos need it).
-}
view : Shared -> { a | id : String, category : String } -> Bool -> Model -> Html Msg
view shared item storageOk model =
    let
        t =
            Shared.t shared
    in
    section [ class "maint-section", testid "maint-section" ]
        (h3 [] [ text (t "maintenance.section.title") ]
            :: (if model.loaded then
                    [ viewWarranty shared item.id model, viewReceipt shared (H.catalogModels item.category) model, viewForm shared model ]
                        ++ List.map (Html.map TasksMsg) (Tasks.view shared (tasksContext item.id item.category storageOk) model.tasks)

                else
                    case model.error of
                        Just e ->
                            [ p [ class "lib-error", attribute "role" "alert", testid "maint-ownership-error" ] [ text e ] ]

                        Nothing ->
                            [ p [ class "lib-muted" ] [ text (t "library.loading") ] ]
               )
        )


viewWarranty : Shared -> String -> Model -> Html Msg
viewWarranty shared itemId model =
    let
        t =
            Shared.t shared

        w =
            model.warranty
    in
    div [ class "maint-warranty" ]
        (case w.until of
            Nothing ->
                [ strong [ testid ("maint-warranty-" ++ itemId) ] [ text (t "maintenance.warranty.none") ] ]

            Just until ->
                warrantyLine shared [ testid ("maint-warranty-" ++ itemId) ] { until = until, daysLeft = w.daysLeft, status = w.status, source = model.source }
        )


{-| "Warranty until 03/2027", the status pill and where the end date came
from: the same in the section and in the Maintenance page's list. `attrs` go
on the date text.
-}
warrantyLine : Shared -> List (Html.Attribute msg) -> { until : String, daysLeft : Maybe Int, status : String, source : String } -> List (Html msg)
warrantyLine shared attrs w =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared
    in
    [ strong attrs [ text (tv "maintenance.warranty.until" [ ( "date", H.monthYear w.until ) ]) ]
    , case w.daysLeft of
        Just days ->
            span [ class ("lib-pill " ++ H.pillClass w.status), testid "maint-warranty-status", attribute "data-status" w.status ] [ text (H.pillText tv days) ]

        Nothing ->
            text ""
    , span [ class "lib-muted", testid "maint-warranty-source" ]
        [ text (tv "maintenance.warranty.sourceLabel" [ ( "source", t ("maintenance.warranty.source." ++ w.source) ) ]) ]
    ]


{-| The two ways to fill the form without typing: read a receipt, or choose
the model in the planner's catalog (for the categories it has).
-}
viewReceipt : Shared -> List CatalogModel -> Model -> Html Msg
viewReceipt shared catalog model =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        reading =
            model.receipt == Reading

        option m =
            button [ type_ "button", class "maint-catalog-option", onClick (PickCatalog m.id), testid ("maint-catalog-option-" ++ m.id) ]
                [ strong [] [ text m.name ]
                , span [] [ text (m.store ++ " · " ++ H.reais m.price) ]
                , span [ class "lib-muted" ] [ text (H.catalogWarrantyText tv m.warrantyYears) ]
                ]
    in
    div [ class "maint-receipt" ]
        ([ p [ class "lib-muted" ] [ text (t "maintenance.receipt.hint") ]
         , label
            [ class
                (if reading then
                    "dm-btn is-disabled"

                 else
                    "dm-btn"
                )
            ]
            [ text (t "maintenance.receipt.choose")
            , input
                [ type_ "file"
                , A.accept ".pdf,.png,.jpg,.jpeg,.webp"
                , A.hidden True
                , disabled reading
                , testid "maint-receipt-input"
                , on "change" (D.map2 Chose (D.at [ "target", "files" ] D.value) (D.field "target" D.value))
                ]
                []
            ]
         ]
            ++ (if List.isEmpty catalog then
                    []

                else
                    [ button
                        [ type_ "button"
                        , class "dm-btn"
                        , onClick ToggleCatalog
                        , attribute "aria-expanded"
                            (if model.catalogOpen then
                                "true"

                             else
                                "false"
                            )
                        , testid "maint-catalog-pick"
                        ]
                        [ text (t "maintenance.catalog.pick") ]
                    ]
               )
            ++ (case model.receipt of
                    NoReceipt ->
                        []

                    Reading ->
                        [ p [ class "maint-receipt-status is-busy", testid "maint-receipt-status" ] [ text (t "maintenance.receipt.reading") ] ]

                    ReadBy provider ->
                        [ p [ class "maint-receipt-status", testid "maint-receipt-status", attribute "data-provider" provider ] [ text (t ("maintenance.receipt.readBy." ++ provider)) ] ]

                    Failed ->
                        [ p [ class "lib-error", attribute "role" "alert", testid "maint-receipt-error" ] [ text (t "maintenance.receipt.failed") ] ]
               )
            ++ (if model.catalogOpen && not (List.isEmpty catalog) then
                    [ div [ class "maint-catalog-list", testid "maint-catalog-list" ] (List.map option catalog) ]

                else
                    []
               )
            ++ (case model.catalogApplied of
                    Just name ->
                        [ p [ class "maint-receipt-status", testid "maint-catalog-applied" ] [ text (tv "maintenance.catalog.applied" [ ( "name", name ) ]) ] ]

                    Nothing ->
                        []
               )
        )


viewForm : Shared -> Model -> Html Msg
viewForm shared model =
    let
        t =
            Shared.t shared

        f =
            model.form

        field key fld v attrs =
            label [] [ text (t key), input (attrs ++ [ class "dm-input", value v, onInput (Edit fld) ]) [] ]
    in
    form [ class "maint-form maint-ownership-form", onSubmit Submit, testid "maint-ownership-form" ]
        ([ field "maintenance.ownership.purchasedAt" PurchasedAt f.purchasedAt [ type_ "date", testid "maint-field-purchased-at" ]
         , field "maintenance.ownership.store" Store f.store [ type_ "text", testid "maint-field-store" ]
         , field "maintenance.ownership.price" Price f.price [ type_ "number", A.step "0.01", A.min "0", testid "maint-field-price" ]
         , field "maintenance.ownership.warrantyMonths" WarrantyMonths f.warrantyMonths [ type_ "number", A.step "1", A.min "0", testid "maint-field-warranty-months" ]
         , field "maintenance.ownership.warrantyUntil" WarrantyUntil f.warrantyUntil [ type_ "date", testid "maint-field-warranty-until" ]
         , div [ class "maint-form-actions" ]
            (button [ type_ "submit", class "dm-btn dm-btn-primary", disabled model.saving, testid "maint-ownership-save" ] [ text (t "maintenance.ownership.save") ]
                :: (if model.saved then
                        [ span [ class "maint-saved", testid "maint-ownership-saved" ] [ text (t "maintenance.ownership.saved") ] ]

                    else
                        []
                   )
            )
         ]
            ++ (case model.error of
                    Just e ->
                        [ p [ class "lib-error maint-form-wide", attribute "role" "alert", testid "maint-ownership-error" ] [ text e ] ]

                    Nothing ->
                        []
               )
        )
