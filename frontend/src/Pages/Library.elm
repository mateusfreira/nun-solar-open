module Pages.Library exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Offgrid Library: the off-grid equipment with its manuals. Manuals are
stored by the server (object storage or local disk); their text is indexed so
they can be searched, and "Ask" sends only the matching excerpts to Claude or
the local model. File uploads (with progress) and the rename prompt go through
js/islands/library.js.
-}

import Api
import Html exposing (Html, a, b, button, details, div, form, h2, h3, h4, header, input, label, li, mark, node, ol, option, p, section, select, span, strong, summary, table, tbody, td, text, textarea, th, thead, tr, ul)
import Html.Attributes as A exposing (attribute, class, disabled, href, id, placeholder, selected, title, type_, value)
import Html.Events exposing (on, onClick, onInput, onSubmit, preventDefaultOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Library.Helpers as H exposing (SnippetPart(..))
import Pages.Library.Maintenance as Maintenance
import Ports
import Shared exposing (Effect(..), Event, Shared, testid)
import Time
import Url



-- TYPES


type alias Device =
    { name : String }


type alias Doc =
    { id : String
    , title : String
    , kind : String
    , filename : String
    , mimeType : String
    , sizeBytes : Int
    , pages : Maybe Int
    , textStatus : String
    , textError : Maybe String
    , codesStatus : String
    , codeCount : Int
    , codesError : Maybe String
    }


type alias Code =
    { id : Int
    , docId : String
    , itemId : String
    , page : Int
    , kind : String
    , code : String
    , meaning : String
    , cause : String
    , action : String
    , docTitle : String
    , itemName : String
    }


type alias Item =
    { id : String
    , name : String
    , category : String
    , brand : String
    , model : String
    , serial : String
    , notes : String
    , docCount : Int
    , device : Maybe Device
    , documents : List Doc
    , codes : List Code
    }


type alias Suggestion =
    { deviceId : String, name : String, category : String, brand : String }


type alias Ollama =
    { url : String, model : String, reachable : Bool, modelPresent : Bool }


type alias Llm =
    { defaultProvider : String, ollama : Ollama }


type alias Status =
    { storage : Maybe String, ok : Bool, llm : Maybe Llm }


type alias Source =
    { docId : String, page : Int, snippet : String, docTitle : String, itemName : String }


type alias AskResult =
    { answer : Maybe String
    , sources : List Source
    , codes : List Code
    , notFound : Bool
    , needsClaude : Bool
    , provider : Maybe String
    , elapsedMs : Int
    , searchedAs : Maybe ( String, String )
    }


type alias ItemForm =
    { name : String, category : String, brand : String, model : String, serial : String, notes : String, saving : Bool, error : Maybe String }


type Busy
    = Idle
    | Asking
    | Searching


type alias Ask =
    { question : String
    , scope : String
    , busy : Busy
    , answer : Maybe String
    , answeredBy : Maybe ( String, Int )
    , searchedAs : Maybe ( String, String )
    , sources : Maybe (List Source)
    , codes : List Code
    , message : Maybe String
    , choice : Maybe String
    , elapsed : Int
    }


type alias Detail =
    { item : Maybe Item
    , editing : Bool
    , form : ItemForm
    , error : Maybe String
    , uploads : List ( String, Float )
    , kind : String
    , dragOver : Bool
    }


type alias Model =
    { items : Maybe (List Item)
    , suggestions : List Suggestion
    , status : Maybe Status
    , openId : Maybe String
    , adding : Bool
    , addForm : ItemForm
    , error : Maybe String
    , ask : Ask
    , detail : Detail
    , maintenance : Maintenance.Model
    }


emptyForm : ItemForm
emptyForm =
    { name = "", category = "other", brand = "", model = "", serial = "", notes = "", saving = False, error = Nothing }


formOf : Item -> ItemForm
formOf i =
    { emptyForm | name = i.name, category = i.category, brand = i.brand, model = i.model, serial = i.serial, notes = i.notes }


emptyDetail : Detail
emptyDetail =
    { item = Nothing, editing = False, form = emptyForm, error = Nothing, uploads = [], kind = "manual", dragOver = False }


engineKey : String
engineKey =
    "nunsolar-library-engine"



-- DECODERS


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


opt : String -> D.Decoder a -> a -> D.Decoder a
opt f dec def =
    D.oneOf [ D.field f (D.oneOf [ dec, D.null def ]), D.succeed def ]


docDecoder : D.Decoder Doc
docDecoder =
    D.succeed Doc
        |> andMap (D.field "id" D.string)
        |> andMap (opt "title" D.string "")
        |> andMap (opt "kind" D.string "other")
        |> andMap (opt "filename" D.string "")
        |> andMap (opt "mimeType" D.string "")
        |> andMap (opt "sizeBytes" D.int 0)
        |> andMap (opt "pages" (D.map Just D.int) Nothing)
        |> andMap (opt "textStatus" D.string "pending")
        |> andMap (opt "textError" (D.map Just D.string) Nothing)
        |> andMap (opt "codesStatus" D.string "none")
        |> andMap (opt "codeCount" D.int 0)
        |> andMap (opt "codesError" (D.map Just D.string) Nothing)


codeDecoder : D.Decoder Code
codeDecoder =
    D.succeed Code
        |> andMap (opt "id" D.int 0)
        |> andMap (opt "docId" D.string "")
        |> andMap (opt "itemId" D.string "")
        |> andMap (opt "page" D.int 0)
        |> andMap (opt "kind" D.string "other")
        |> andMap (opt "code" D.string "")
        |> andMap (opt "meaning" D.string "")
        |> andMap (opt "cause" D.string "")
        |> andMap (opt "action" D.string "")
        |> andMap (opt "docTitle" D.string "")
        |> andMap (opt "itemName" D.string "")


itemDecoder : D.Decoder Item
itemDecoder =
    D.succeed Item
        |> andMap (D.field "id" D.string)
        |> andMap (opt "name" D.string "")
        |> andMap (opt "category" D.string "other")
        |> andMap (opt "brand" D.string "")
        |> andMap (opt "model" D.string "")
        |> andMap (opt "serial" D.string "")
        |> andMap (opt "notes" D.string "")
        |> andMap (opt "docCount" D.int 0)
        |> andMap (opt "device" (D.map (Just << Device) (D.field "name" D.string)) Nothing)
        |> andMap (opt "documents" (D.list docDecoder) [])
        |> andMap (opt "codes" (D.list codeDecoder) [])


suggestionDecoder : D.Decoder Suggestion
suggestionDecoder =
    D.map4 Suggestion
        (D.field "deviceId" D.string)
        (opt "name" D.string "")
        (opt "category" D.string "other")
        (opt "brand" D.string "")


statusDecoder : D.Decoder Status
statusDecoder =
    D.map3 Status
        (opt "storage" (D.map Just D.string) Nothing)
        (opt "ok" D.bool False)
        (opt "llm"
            (D.map Just
                (D.map2 Llm
                    (opt "defaultProvider" D.string "claude")
                    (D.field "ollama"
                        (D.map4 Ollama
                            (opt "url" D.string "")
                            (opt "model" D.string "")
                            (opt "reachable" D.bool False)
                            (opt "modelPresent" D.bool False)
                        )
                    )
                )
            )
            Nothing
        )


sourceDecoder : D.Decoder Source
sourceDecoder =
    D.map5 Source
        (opt "docId" D.string "")
        (opt "page" D.int 0)
        (opt "snippet" D.string "")
        (opt "docTitle" D.string "")
        (opt "itemName" D.string "")


askDecoder : D.Decoder AskResult
askDecoder =
    D.succeed AskResult
        |> andMap (opt "answer" (D.map Just D.string) Nothing)
        |> andMap (opt "sources" (D.list sourceDecoder) [])
        |> andMap (opt "codes" (D.list codeDecoder) [])
        |> andMap (opt "notFound" D.bool False)
        |> andMap (opt "needsClaude" D.bool False)
        |> andMap (opt "provider" (D.map Just D.string) Nothing)
        |> andMap (opt "elapsedMs" D.int 0)
        |> andMap (opt "searchedAs" (D.map Just (D.map2 Tuple.pair (D.field "language" D.string) (D.field "query" D.string))) Nothing)



-- INIT


init : Shared -> ( Model, Cmd Msg )
init shared =
    let
        openId =
            shared.url.query
                |> Maybe.andThen (\q -> q |> String.split "&" |> List.filterMap itemParam |> List.head)

        choice =
            Shared.storageGet engineKey shared
                |> Maybe.andThen
                    (\v ->
                        if v == "claude" || v == "ollama" then
                            Just v

                        else
                            Nothing
                    )
    in
    ( { items = Nothing
      , suggestions = []
      , status = Nothing
      , openId = openId
      , adding = False
      , addForm = emptyForm
      , error = Nothing
      , ask =
            { question = ""
            , scope = ""
            , busy = Idle
            , answer = Nothing
            , answeredBy = Nothing
            , searchedAs = Nothing
            , sources = Nothing
            , codes = []
            , message = Nothing
            , choice = choice
            , elapsed = 0
            }
      , detail = emptyDetail
      , maintenance = Maintenance.init
      }
    , Cmd.batch
        ([ reload, loadStatus ]
            ++ (case openId of
                    Just i ->
                        [ openItem i ]

                    Nothing ->
                        []
               )
        )
    )


itemParam : String -> Maybe String
itemParam kv =
    case String.split "=" kv of
        [ "item", v ] ->
            Url.percentDecode v

        _ ->
            Nothing


reload : Cmd Msg
reload =
    Cmd.batch
        [ Api.getJson "/api/library/items" (D.list itemDecoder) GotItems
        , Api.getJson "/api/library/suggestions" (D.list suggestionDecoder) GotSuggestions
        ]


loadStatus : Cmd Msg
loadStatus =
    Api.getJson "/api/library/status" statusDecoder GotStatus


loadItem : String -> Cmd Msg
loadItem itemId =
    Api.getJson ("/api/library/items/" ++ itemId) itemDecoder GotItem


{-| The item and its "Maintenance and warranty" section, which loads its own data.
-}
openItem : String -> Cmd Msg
openItem itemId =
    Cmd.batch [ loadItem itemId, Cmd.map MaintenanceMsg (Maintenance.load itemId) ]



-- UPDATE


type FormField
    = FName
    | FCategory
    | FBrand
    | FModel
    | FSerial
    | FNotes


type Msg
    = GotItems (Result Http.Error (List Item))
    | GotSuggestions (Result Http.Error (List Suggestion))
    | GotStatus (Result Http.Error Status)
    | AddSuggestion Suggestion
    | Created (Result Http.Error Item)
    | Open String
    | Back
    | StartAdd
    | CancelAdd
    | AddField FormField String
    | SubmitAdd
    | SetQuestion String
    | SetScope String
    | Pick String
    | Run Busy
    | AskDone (Result Http.Error AskResult)
    | SearchDone (Result Http.Error (List Source))
    | Tick
    | GotItem (Result Http.Error Item)
    | Poll
    | ToggleEdit
    | EditField FormField String
    | SubmitEdit
    | Saved (Result Http.Error Item)
    | DeleteItem
    | ItemDeleted (Result Http.Error ())
    | DeleteDoc Doc
    | RenameDoc Doc
    | Reindex Doc
    | Done (Result Http.Error ())
    | SetKind String
    | DragOver Bool
    | Files D.Value D.Value
    | Confirmed ( String, Bool )
    | FromJs D.Value
    | MaintenanceMsg Maintenance.Msg


setField : FormField -> String -> ItemForm -> ItemForm
setField f v form =
    case f of
        FName ->
            { form | name = v }

        FCategory ->
            { form | category = v }

        FBrand ->
            { form | brand = v }

        FModel ->
            { form | model = v }

        FSerial ->
            { form | serial = v }

        FNotes ->
            { form | notes = v }


formBody : ItemForm -> E.Value
formBody f =
    E.object
        [ ( "name", E.string f.name )
        , ( "category", E.string f.category )
        , ( "brand", E.string f.brand )
        , ( "model", E.string f.model )
        , ( "serial", E.string f.serial )
        , ( "notes", E.string f.notes )
        ]


ollamaDown : Model -> Bool
ollamaDown model =
    case model.status |> Maybe.andThen .llm of
        Just l ->
            not (l.ollama.reachable && l.ollama.modelPresent)

        Nothing ->
            False


engines : Model -> ( String, String )
engines model =
    H.effectiveEngine model.ask.choice (model.status |> Maybe.andThen .llm |> Maybe.map .defaultProvider) (ollamaDown model)


noBody : D.Decoder ()
noBody =
    D.succeed ()


reloadOpen : Model -> Cmd Msg
reloadOpen model =
    Maybe.map loadItem model.openId |> Maybe.withDefault Cmd.none


clearItemParam : Shared -> List Effect
clearItemParam shared =
    if shared.url.query /= Nothing then
        [ ReplaceUrl shared.url.path ]

    else
        []


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg model =
    let
        ask =
            model.ask

        detail =
            model.detail

        withAsk x =
            { model | ask = x }

        withDetail d =
            { model | detail = d }
    in
    case msg of
        GotItems (Ok items) ->
            ( { model | items = Just items }, Cmd.none, [] )

        GotItems (Err e) ->
            ( { model | error = Just (Api.errorMessage e) }, Cmd.none, [] )

        GotSuggestions r ->
            ( { model | suggestions = Result.withDefault [] r }, Cmd.none, [] )

        GotStatus r ->
            ( { model | status = Result.toMaybe r }, Cmd.none, [] )

        AddSuggestion s ->
            ( model
            , Api.sendJson "POST" "/api/library/items" (E.object [ ( "name", E.string s.name ), ( "category", E.string s.category ), ( "brand", E.string s.brand ), ( "deviceId", E.string s.deviceId ) ]) itemDecoder Created
            , []
            )

        Created (Ok item) ->
            ( { model | adding = False, addForm = emptyForm, openId = Just item.id, detail = emptyDetail, maintenance = Maintenance.init }, Cmd.batch [ reload, openItem item.id ], [] )

        Created (Err e) ->
            let
                f =
                    model.addForm
            in
            if model.adding then
                ( { model | addForm = { f | saving = False, error = Just (Api.errorMessage e) } }, Cmd.none, [] )

            else
                ( { model | error = Just (Api.errorMessage e) }, Cmd.none, [] )

        Open itemId ->
            ( { model | openId = Just itemId, detail = emptyDetail, maintenance = Maintenance.init }, openItem itemId, [] )

        Back ->
            ( { model | openId = Nothing, detail = emptyDetail }, reload, clearItemParam shared )

        StartAdd ->
            ( { model | adding = True, addForm = emptyForm }, Cmd.none, [] )

        CancelAdd ->
            ( { model | adding = False }, Cmd.none, [] )

        AddField f v ->
            ( { model | addForm = setField f v model.addForm }, Cmd.none, [] )

        SubmitAdd ->
            let
                f =
                    model.addForm
            in
            ( { model | addForm = { f | saving = True, error = Nothing } }, Api.sendJson "POST" "/api/library/items" (formBody f) itemDecoder Created, [] )

        SetQuestion q ->
            ( withAsk { ask | question = q }, Cmd.none, [] )

        SetScope s ->
            ( withAsk { ask | scope = s }, Cmd.none, [] )

        Pick p ->
            ( withAsk { ask | choice = Just p }, Cmd.none, [ StorageSet engineKey (Just p) ] )

        Run mode ->
            let
                q =
                    String.trim ask.question

                cleared =
                    { ask | busy = mode, answer = Nothing, answeredBy = Nothing, searchedAs = Nothing, sources = Nothing, codes = [], message = Nothing, elapsed = 0 }

                scopeQs =
                    if ask.scope == "" then
                        ""

                    else
                        "&itemId=" ++ Url.percentEncode ask.scope
            in
            if q == "" || ask.busy /= Idle then
                ( model, Cmd.none, [] )

            else if mode == Searching then
                ( withAsk cleared, Api.getJson ("/api/library/search?q=" ++ Url.percentEncode q ++ scopeQs) (D.list sourceDecoder) SearchDone, [] )

            else
                ( withAsk cleared
                , H.longRequest "POST"
                    "/api/library/ask"
                    (Http.jsonBody
                        (E.object
                            (( "question", E.string q )
                                :: (if ask.scope == "" then
                                        []

                                    else
                                        [ ( "itemId", E.string ask.scope ) ]
                                   )
                                ++ [ ( "provider", E.string (Tuple.second (engines model)) ) ]
                            )
                        )
                    )
                    askDecoder
                    AskDone
                , []
                )

        SearchDone (Ok hits) ->
            ( withAsk
                { ask
                    | busy = Idle
                    , sources = Just hits
                    , message =
                        if List.isEmpty hits then
                            Just (Shared.t shared "library.ask.nothing")

                        else
                            Nothing
                }
            , Cmd.none
            , []
            )

        SearchDone (Err e) ->
            ( withAsk { ask | busy = Idle, message = Just (Api.errorMessage e) }, Cmd.none, [] )

        AskDone (Ok res) ->
            ( withAsk
                { ask
                    | busy = Idle
                    , message =
                        if res.notFound then
                            Just (Shared.t shared "library.ask.nothing")

                        else if res.needsClaude then
                            Just (Shared.t shared "library.ask.needsClaude")

                        else
                            Nothing
                    , answer = res.answer
                    , answeredBy =
                        case ( res.answer, res.provider ) of
                            ( Just _, Just p ) ->
                                Just ( p, res.elapsedMs )

                            _ ->
                                Nothing
                    , searchedAs = res.searchedAs
                    , codes = res.codes
                    , sources = Just res.sources
                }
            , Cmd.none
            , []
            )

        AskDone (Err e) ->
            ( withAsk { ask | busy = Idle, message = Just (Api.errorMessage e) }
            , if Tuple.second (engines model) == "ollama" then
                loadStatus

              else
                Cmd.none
            , []
            )

        Tick ->
            ( withAsk { ask | elapsed = ask.elapsed + 1 }, Cmd.none, [] )

        GotItem (Ok item) ->
            ( withDetail { detail | item = Just item }, Cmd.none, [] )

        GotItem (Err e) ->
            ( withDetail { detail | error = Just (Api.errorMessage e) }, Cmd.none, [] )

        Poll ->
            ( model, reloadOpen model, [] )

        ToggleEdit ->
            ( withDetail { detail | editing = not detail.editing, form = Maybe.map formOf detail.item |> Maybe.withDefault emptyForm }, Cmd.none, [] )

        EditField f v ->
            ( withDetail { detail | form = setField f v detail.form }, Cmd.none, [] )

        SubmitEdit ->
            case detail.item of
                Just item ->
                    let
                        f =
                            detail.form
                    in
                    ( withDetail { detail | form = { f | saving = True, error = Nothing } }
                    , Api.sendJson "PUT" ("/api/library/items/" ++ item.id) (formBody f) itemDecoder Saved
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        Saved (Ok _) ->
            ( withDetail { detail | editing = False }, reloadOpen model, [] )

        Saved (Err e) ->
            let
                f =
                    detail.form
            in
            ( withDetail { detail | form = { f | saving = False, error = Just (Api.errorMessage e) } }, Cmd.none, [] )

        DeleteItem ->
            case detail.item of
                Just item ->
                    ( model
                    , Ports.confirmDialog ( "library-item", Shared.tv shared "library.confirmDeleteItem" [ ( "name", item.name ), ( "n", String.fromInt (List.length item.documents) ) ] )
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        ItemDeleted _ ->
            ( { model | openId = Nothing, detail = emptyDetail }, reload, clearItemParam shared )

        DeleteDoc doc ->
            ( model, Ports.confirmDialog ( "library-doc:" ++ doc.id, Shared.tv shared "library.confirmDeleteDoc" [ ( "name", doc.title ) ] ), [] )

        Confirmed ( key, True ) ->
            if key == "library-item" then
                case detail.item of
                    Just item ->
                        ( model, Api.request "DELETE" ("/api/library/items/" ++ item.id) Http.emptyBody noBody ItemDeleted, [] )

                    Nothing ->
                        ( model, Cmd.none, [] )

            else if String.startsWith "library-doc:" key then
                ( model, Api.request "DELETE" ("/api/library/documents/" ++ String.dropLeft 12 key) Http.emptyBody noBody Done, [] )

            else if Maintenance.isConfirm key then
                updateMaintenance (Maintenance.confirmed key) model

            else
                ( model, Cmd.none, [] )

        Confirmed _ ->
            ( model, Cmd.none, [] )

        RenameDoc doc ->
            ( model, Ports.js (E.object [ ( "kind", E.string "library.prompt" ), ( "id", E.string doc.id ), ( "text", E.string (Shared.t shared "library.renamePrompt") ), ( "value", E.string doc.title ) ]), [] )

        Reindex doc ->
            ( model, Api.request "POST" ("/api/library/documents/" ++ doc.id ++ "/reindex") Http.emptyBody noBody Done, [] )

        Done _ ->
            -- A document can be a photo of a maintenance record: the history shows its name.
            ( model, Cmd.batch [ reloadOpen model, model.openId |> Maybe.map (Maintenance.refresh >> Cmd.map MaintenanceMsg) |> Maybe.withDefault Cmd.none ], [] )

        SetKind k ->
            ( withDetail { detail | kind = k }, Cmd.none, [] )

        DragOver over ->
            ( withDetail { detail | dragOver = over }, Cmd.none, [] )

        Files files target ->
            case model.openId of
                Just itemId ->
                    ( withDetail { detail | dragOver = False, error = Nothing }
                    , Ports.js (E.object [ ( "kind", E.string "library.upload" ), ( "itemId", E.string itemId ), ( "docKind", E.string detail.kind ), ( "files", files ), ( "input", target ) ])
                    , []
                    )

                Nothing ->
                    ( model, Cmd.none, [] )

        FromJs v ->
            if Maintenance.isMessage v then
                updateMaintenance (Maintenance.fromJs v) model

            else
                fromJs v model

        MaintenanceMsg m ->
            updateMaintenance m model


updateMaintenance : Maintenance.Msg -> Model -> ( Model, Cmd Msg, List Effect )
updateMaintenance msg model =
    case model.openId of
        Just itemId ->
            let
                storageOk =
                    model.status |> Maybe.map .ok |> Maybe.withDefault False

                category =
                    model.detail.item |> Maybe.map .category |> Maybe.withDefault ""

                ( maintenance, cmd, docsChanged ) =
                    Maintenance.update { itemId = itemId, category = category, storageOk = storageOk } msg model.maintenance
            in
            ( { model | maintenance = maintenance }
            , Cmd.batch
                [ Cmd.map MaintenanceMsg cmd
                , if docsChanged then
                    loadItem itemId

                  else
                    Cmd.none
                ]
            , []
            )

        Nothing ->
            ( model, Cmd.none, [] )


fromJs : D.Value -> Model -> ( Model, Cmd Msg, List Effect )
fromJs v model =
    let
        detail =
            model.detail

        str f =
            D.decodeValue (D.field f D.string) v |> Result.withDefault ""

        name =
            str "name"
    in
    case str "kind" of
        "library.uploadStart" ->
            ( { model | detail = { detail | uploads = detail.uploads ++ [ ( name, 0 ) ] } }, Cmd.none, [] )

        "library.uploadProgress" ->
            let
                pr =
                    D.decodeValue (D.field "progress" D.float) v |> Result.withDefault 0

                set ( n, p ) =
                    if n == name then
                        ( n, pr )

                    else
                        ( n, p )
            in
            ( { model | detail = { detail | uploads = List.map set detail.uploads } }, Cmd.none, [] )

        "library.uploadDone" ->
            let
                e =
                    str "error"
            in
            ( { model
                | detail =
                    { detail
                        | uploads = List.filter (\( n, _ ) -> n /= name) detail.uploads
                        , error =
                            if e == "" then
                                detail.error

                            else
                                Just (name ++ ": " ++ e)
                    }
              }
            , Cmd.none
            , []
            )

        "library.uploadsFinished" ->
            ( model, reloadOpen model, [] )

        "library.promptAnswer" ->
            let
                answer =
                    String.trim (str "value")

                current =
                    detail.item |> Maybe.map .documents |> Maybe.withDefault [] |> List.filter (\d -> d.id == str "id") |> List.head
            in
            case current of
                Just doc ->
                    if answer == "" || answer == doc.title then
                        ( model, Cmd.none, [] )

                    else
                        ( model, Api.sendJson "PUT" ("/api/library/documents/" ++ doc.id) (E.object [ ( "title", E.string answer ) ]) noBody Done, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        _ ->
            ( model, Cmd.none, [] )


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    let
        pending =
            model.openId
                /= Nothing
                && (model.detail.item
                        |> Maybe.map (.documents >> List.any (\d -> d.textStatus == "pending" || d.codesStatus == "pending"))
                        |> Maybe.withDefault False
                   )
    in
    Sub.batch
        [ Ports.fromJs FromJs
        , Ports.confirmAnswer Confirmed
        , if model.ask.busy == Asking then
            Time.every 1000 (\_ -> Tick)

          else
            Sub.none
        , if pending then
            Time.every 2000 (\_ -> Poll)

          else
            Sub.none
        ]



-- VIEW


view : Shared -> Model -> Html Msg
view shared model =
    case model.openId of
        Just _ ->
            div [ class "lib-root", testid "library-page" ] (viewDetail shared model)

        Nothing ->
            viewCatalog shared model


pillClass : Bool -> String -> String -> String
pillClass cond yes no =
    "lib-pill "
        ++ (if cond then
                yes

            else
                no
           )


viewCatalog : Shared -> Model -> Html Msg
viewCatalog shared model =
    let
        t =
            Shared.t shared

        items =
            Maybe.withDefault [] model.items

        grouped =
            H.categories
                |> List.map (\c -> ( c, List.filter (\i -> i.category == c) items ))
                |> List.filter (\( _, is ) -> not (List.isEmpty is))
    in
    div [ class "lib-root", testid "library-page" ]
        ([ header [ class "lib-header" ]
            [ div []
                [ h2 [] [ text ("📚 " ++ t "library.title") ]
                , p [ class "lib-muted" ] [ text (t "library.subtitle") ]
                ]
            , case model.status of
                Just st ->
                    span [ class (pillClass st.ok "is-ok" "is-warn"), testid "library-storage", title (Maybe.withDefault "" st.storage) ]
                        [ text
                            (if st.ok then
                                t "library.storageOk"

                             else if st.storage /= Nothing then
                                t "library.storageDown"

                             else
                                t "library.storageMissing"
                            )
                        ]

                Nothing ->
                    text ""
            ]
         , viewAsk shared model items
         ]
            ++ (case model.error of
                    Just e ->
                        [ p [ class "lib-error", attribute "role" "alert" ] [ text e ] ]

                    Nothing ->
                        []
               )
            ++ (if List.isEmpty model.suggestions then
                    []

                else
                    [ section [ class "lib-suggest", testid "library-suggestions" ]
                        [ h3 [] [ text (t "library.suggestTitle") ]
                        , div [ class "lib-chips" ]
                            (List.map
                                (\s ->
                                    button [ type_ "button", class "lib-chip", onClick (AddSuggestion s), testid ("library-suggest-" ++ s.deviceId) ]
                                        [ text (H.categoryIcon s.category ++ " " ++ s.name ++ " "), b [] [ text ("+ " ++ t "library.addToLibrary") ] ]
                                )
                                model.suggestions
                            )
                        ]
                    ]
               )
            ++ [ section [ class "lib-catalog" ]
                    ([ div [ class "lib-section-head" ]
                        [ h3 [] [ text (t "library.equipment") ]
                        , if model.adding then
                            text ""

                          else
                            button [ type_ "button", class "dm-btn dm-btn-primary", onClick StartAdd, testid "library-add" ] [ text ("+ " ++ t "library.addEquipment") ]
                        ]
                     ]
                        ++ (if model.adding then
                                [ viewItemForm shared model.addForm AddField SubmitAdd CancelAdd ]

                            else
                                []
                           )
                        ++ (case model.items of
                                Nothing ->
                                    [ p [ class "lib-muted" ] [ text (t "library.loading") ] ]

                                Just [] ->
                                    if model.adding then
                                        []

                                    else
                                        [ p [ class "lib-muted", testid "library-empty" ] [ text (t "library.empty") ] ]

                                Just _ ->
                                    []
                           )
                        ++ List.map
                            (\( c, is ) ->
                                div [ class "lib-group" ]
                                    [ h4 [] [ text (H.categoryIcon c ++ " " ++ t ("library.category." ++ c)) ]
                                    , div [ class "lib-grid" ] (List.map (viewCard shared) is)
                                    ]
                            )
                            grouped
                    )
               ]
        )


viewCard : Shared -> Item -> Html Msg
viewCard shared i =
    let
        sub =
            [ i.brand, i.model ] |> List.filter ((/=) "") |> String.join " · "
    in
    button [ type_ "button", class "lib-card", onClick (Open i.id), testid ("library-item-" ++ i.id) ]
        [ strong [] [ text i.name ]
        , span [ class "lib-muted" ]
            [ text
                (if sub == "" then
                    "—"

                 else
                    sub
                )
            ]
        , span [ class "lib-card-foot" ]
            [ span [] [ text (Shared.tv shared "library.docCount" [ ( "n", String.fromInt i.docCount ) ]) ]
            , case i.device of
                Just _ ->
                    span [ class "lib-pill is-ok" ] [ text (Shared.t shared "library.monitored") ]

                Nothing ->
                    text ""
            ]
        ]


fileUrl : String -> Maybe Int -> String
fileUrl docId page =
    "/api/library/documents/"
        ++ docId
        ++ "/file"
        ++ (case page of
                Just n ->
                    "#page=" ++ String.fromInt n

                Nothing ->
                    ""
           )


viewAsk : Shared -> Model -> List Item -> Html Msg
viewAsk shared model items =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        ask =
            model.ask

        llm =
            model.status |> Maybe.andThen .llm

        down =
            ollamaDown model

        ( wanted, engine ) =
            engines model

        engineLabel p =
            if p == "ollama" then
                t "library.ask.engineLocal"

            else
                t "library.ask.engineClaude"

        localStatusText l =
            if not l.ollama.reachable then
                t "library.ask.localOffline"

            else if not l.ollama.modelPresent then
                tv "library.ask.localNoModel" [ ( "model", l.ollama.model ) ]

            else
                t "library.ask.localOnline"

        localTip =
            case llm of
                Nothing ->
                    ""

                Just l ->
                    if down then
                        tv "library.ask.localDownTip" [ ( "url", l.ollama.url ) ]

                    else
                        tv "library.ask.localHint" [ ( "url", l.ollama.url ), ( "model", l.ollama.model ) ]

        askLabel =
            if ask.busy /= Asking then
                t "library.ask.ask"

            else if engine /= "ollama" then
                t "library.ask.thinking"

            else if ask.elapsed < 3 then
                t "library.ask.thinkingLocal"

            else
                tv "library.ask.thinkingLocalElapsed" [ ( "s", String.fromInt ask.elapsed ) ]

        blocked =
            ask.busy /= Idle || String.trim ask.question == ""

        seg p tid extra =
            button
                ([ type_ "button"
                 , attribute "role" "radio"
                 , attribute "aria-checked"
                    (if engine == p then
                        "true"

                     else
                        "false"
                    )
                 , class
                    (if engine == p then
                        "is-active"

                     else
                        ""
                    )
                 , testid tid
                 , onClick (Pick p)
                 ]
                    ++ extra
                )
                [ text (engineLabel p) ]
    in
    section [ class "lib-ask", testid "library-ask" ]
        ([ form [ onSubmit (Run Asking) ]
            ([ label [ A.for "lib-question" ] [ text (t "library.ask.label") ]
             , div [ class "lib-ask-row" ]
                [ input [ id "lib-question", class "dm-input", value ask.question, onInput SetQuestion, placeholder (t "library.ask.placeholder"), testid "library-question" ] []
                , select [ class "dm-input lib-ask-scope", onInput SetScope, attribute "aria-label" (t "library.ask.scope"), testid "library-scope" ]
                    (option [ value "", selected (ask.scope == "") ] [ text (t "library.ask.allEquipment") ]
                        :: List.map (\i -> option [ value i.id, selected (ask.scope == i.id) ] [ text i.name ]) items
                    )
                ]
             , div [ class "lib-engine-row" ]
                [ span [ class "lib-muted" ] [ text (t "library.ask.engine") ]
                , div [ class "lib-seg", attribute "role" "radiogroup", attribute "aria-label" (t "library.ask.engine"), testid "library-engine" ]
                    [ seg "claude" "library-engine-claude" []
                    , seg "ollama" "library-engine-ollama" [ disabled down, title localTip ]
                    ]
                , case llm of
                    Just l ->
                        span [ class (pillClass down "is-warn" "is-ok"), testid "library-local-status", title localTip ] [ text (localStatusText l) ]

                    Nothing ->
                        text ""
                ]
             ]
                ++ (case llm of
                        Just l ->
                            if wanted == "ollama" && down then
                                [ p [ class "lib-muted", testid "library-engine-note" ] [ text (tv "library.ask.localDown" [ ( "url", l.ollama.url ) ]) ] ]

                            else
                                []

                        Nothing ->
                            []
                   )
                ++ [ div [ class "lib-ask-actions" ]
                        [ button [ type_ "submit", class "dm-btn dm-btn-primary", disabled blocked, testid "library-ask-btn" ] [ text askLabel ]
                        , button [ type_ "button", class "dm-btn", disabled blocked, onClick (Run Searching), testid "library-search-btn" ]
                            [ text
                                (if ask.busy == Searching then
                                    t "library.ask.searching"

                                 else
                                    t "library.ask.search"
                                )
                            ]
                        , span [ class "lib-muted lib-ask-note" ]
                            [ text
                                (t
                                    (if engine == "ollama" then
                                        "library.ask.noteLocal"

                                     else
                                        "library.ask.noteClaude"
                                    )
                                )
                            ]
                        ]
                   ]
            )
         ]
            ++ (case ask.message of
                    Just m ->
                        [ p [ class "lib-muted", testid "library-ask-message" ] [ text m ] ]

                    Nothing ->
                        []
               )
            ++ (if List.isEmpty ask.codes then
                    []

                else
                    [ p [ class "lib-code-label" ] [ text (t "library.ask.codeMatch") ]
                    , div [ class "lib-code-cards", testid "library-code-cards" ] (List.map (viewCodeCard shared) ask.codes)
                    ]
               )
            ++ (case ask.answer of
                    Just ans ->
                        div [ class "lib-answer", testid "library-answer", attribute "data-provider" (ask.answeredBy |> Maybe.map Tuple.first |> Maybe.withDefault "") ] [ text ans ]
                            :: (case ask.answeredBy of
                                    Just ( p_, ms ) ->
                                        [ p [ class "lib-muted lib-answer-engine", testid "library-answer-engine" ]
                                            [ text (tv "library.ask.answeredBy" [ ( "engine", engineLabel p_ ), ( "s", String.fromInt (round (toFloat ms / 1000)) ) ]) ]
                                        ]

                                    Nothing ->
                                        []
                               )

                    Nothing ->
                        []
               )
            ++ (case ask.searchedAs of
                    Just ( lang, query ) ->
                        [ p [ class "lib-muted lib-answer-engine", testid "library-searched-as", attribute "data-language" lang ]
                            [ text
                                (tv
                                    (if lang == "en" then
                                        "library.ask.searchedAsEn"

                                     else
                                        "library.ask.searchedAsPt"
                                    )
                                    [ ( "query", query ) ]
                                )
                            ]
                        ]

                    Nothing ->
                        []
               )
            ++ (case ask.sources of
                    Just ((_ :: _) as srcs) ->
                        [ ol [ class "lib-sources", testid "library-sources" ]
                            (List.indexedMap
                                (\i s ->
                                    li [ testid "library-source" ]
                                        [ a [ href (fileUrl s.docId (Just s.page)), A.target "_blank", A.rel "noreferrer" ]
                                            [ b [] [ text ("[" ++ String.fromInt (i + 1) ++ "]") ]
                                            , text (" " ++ s.itemName ++ " · " ++ s.docTitle ++ " · " ++ tv "library.page" [ ( "n", String.fromInt s.page ) ])
                                            ]
                                        , p [] (viewSnippet s.snippet)
                                        ]
                                )
                                srcs
                            )
                        ]

                    _ ->
                        []
               )
        )


viewSnippet : String -> List (Html msg)
viewSnippet s =
    H.snippetParts s
        |> List.map
            (\part ->
                case part of
                    Plain x ->
                        span [] [ text x ]

                    Marked x ->
                        mark [] [ text x ]
            )


viewCodeCard : Shared -> Code -> Html Msg
viewCodeCard shared c =
    let
        t =
            Shared.t shared
    in
    div [ class "lib-code-card", testid "library-code-card" ]
        ([ div [ class "lib-code-card-head" ]
            [ span [ class "lib-code", testid "library-code-card-code" ] [ text c.code ]
            , span [ class "lib-pill is-warn" ] [ text (t ("library.codes.kind." ++ c.kind)) ]
            , a [ href (fileUrl c.docId (Just c.page)), A.target "_blank", A.rel "noreferrer" ]
                [ text (([ c.itemName, c.docTitle ] |> List.filter ((/=) "") |> String.join " · ") ++ " · " ++ Shared.tv shared "library.page" [ ( "n", String.fromInt c.page ) ]) ]
            ]
         , p [ testid "library-code-card-meaning" ] [ text c.meaning ]
         ]
            ++ (if c.cause /= "" then
                    [ p [] [ b [] [ text (t "library.codes.cause" ++ ":") ], text (" " ++ c.cause) ] ]

                else
                    []
               )
            ++ (if c.action /= "" then
                    [ p [] [ b [] [ text (t "library.codes.action" ++ ":") ], text (" " ++ c.action) ] ]

                else
                    []
               )
        )


viewItemForm : Shared -> ItemForm -> (FormField -> String -> Msg) -> Msg -> Msg -> Html Msg
viewItemForm shared f toMsg submit cancel =
    let
        t =
            Shared.t shared

        field key fld v extra =
            label [] [ text (t key), input ([ class "dm-input", value v, onInput (toMsg fld) ] ++ extra) [] ]
    in
    form [ class "lib-form", onSubmit submit, testid "library-item-form" ]
        ([ field "library.field.name" FName f.name [ A.required True, testid "library-field-name" ]
         , label []
            [ text (t "library.field.category")
            , select [ class "dm-input", onInput (toMsg FCategory), testid "library-field-category" ]
                (List.map (\c -> option [ value c, selected (f.category == c) ] [ text (t ("library.category." ++ c)) ]) H.categories)
            ]
         , field "library.field.brand" FBrand f.brand [ testid "library-field-brand" ]
         , field "library.field.model" FModel f.model [ testid "library-field-model" ]
         , field "library.field.serial" FSerial f.serial []
         , label [ class "lib-form-wide" ] [ text (t "library.field.notes"), textarea [ class "dm-input", A.rows 2, value f.notes, onInput (toMsg FNotes) ] [] ]
         ]
            ++ (case f.error of
                    Just e ->
                        [ p [ class "lib-error lib-form-wide", attribute "role" "alert" ] [ text e ] ]

                    Nothing ->
                        []
               )
            ++ [ div [ class "lib-form-actions lib-form-wide" ]
                    [ button [ type_ "submit", class "dm-btn dm-btn-primary", disabled f.saving, testid "library-save" ] [ text (t "library.save") ]
                    , button [ type_ "button", class "dm-btn", onClick cancel ] [ text (t "library.cancel") ]
                    ]
               ]
        )


viewStatusPills : Shared -> Doc -> List (Html Msg)
viewStatusPills shared d =
    let
        t =
            Shared.t shared

        cls =
            case d.textStatus of
                "ok" ->
                    "is-ok"

                "pending" ->
                    "is-busy"

                "no_text" ->
                    "is-warn"

                _ ->
                    "is-bad"
    in
    span [ class ("lib-pill " ++ cls), title (Maybe.withDefault "" d.textError), testid ("library-doc-status-" ++ d.id) ] [ text (t ("library.status." ++ d.textStatus)) ]
        :: (if d.codesStatus == "pending" then
                [ span [ class "lib-pill is-busy", testid ("library-doc-codes-" ++ d.id) ] [ text (t "library.codes.reading") ] ]

            else if d.codeCount > 0 then
                [ span [ class (pillClass (d.codesStatus == "skipped") "is-warn" "is-ok"), title (Maybe.withDefault "" d.codesError), testid ("library-doc-codes-" ++ d.id) ]
                    [ text (Shared.tv shared "library.codes.count" [ ( "n", String.fromInt d.codeCount ) ]) ]
                ]

            else
                []
           )
        ++ (if d.codesStatus == "failed" then
                [ span [ class "lib-pill is-bad", title (Maybe.withDefault "" d.codesError), testid ("library-doc-codes-" ++ d.id) ] [ text (t "library.codes.failed") ] ]

            else
                []
           )


viewDetail : Shared -> Model -> List (Html Msg)
viewDetail shared model =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        detail =
            model.detail

        back =
            button [ type_ "button", class "dm-btn dm-btn-sm", onClick Back, testid "library-back" ] [ text ("← " ++ t "library.back") ]

        storageOk =
            model.status |> Maybe.map .ok |> Maybe.withDefault False

        filesDecoder path =
            D.map2 Files (D.at path D.value) (D.field "target" D.value)
    in
    case detail.item of
        Nothing ->
            [ back
            , case detail.error of
                Just e ->
                    p [ class "lib-error" ] [ text e ]

                Nothing ->
                    p [ class "lib-muted" ] [ text (t "library.loading") ]
            ]

        Just item ->
            let
                brandModel =
                    [ item.brand, item.model ] |> List.filter ((/=) "")
            in
            [ div [ testid "library-detail" ]
                ([ back
                 , header [ class "lib-header" ]
                    [ div []
                        ([ h2 [ testid "library-detail-name" ] [ text (H.categoryIcon item.category ++ " " ++ item.name) ]
                         , p [ class "lib-muted" ]
                            [ text
                                (t ("library.category." ++ item.category)
                                    ++ (if List.isEmpty brandModel then
                                            ""

                                        else
                                            " · " ++ String.join " " brandModel
                                       )
                                    ++ (if item.serial /= "" then
                                            " · S/N " ++ item.serial

                                        else
                                            ""
                                       )
                                )
                            ]
                         ]
                            ++ (case item.device of
                                    Just d ->
                                        [ p [ class "lib-muted" ] [ text (tv "library.linkedDevice" [ ( "name", d.name ) ]) ] ]

                                    Nothing ->
                                        []
                               )
                        )
                    , div [ class "lib-header-actions" ]
                        [ button [ type_ "button", class "dm-btn dm-btn-sm", onClick ToggleEdit, testid "library-edit" ] [ text (t "library.edit") ]
                        , button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-danger", onClick DeleteItem, testid "library-delete-item" ] [ text (t "library.delete") ]
                        ]
                    ]
                 ]
                    ++ (if item.notes /= "" && not detail.editing then
                            [ p [ class "lib-notes" ] [ text item.notes ] ]

                        else
                            []
                       )
                    ++ (if detail.editing then
                            [ viewItemForm shared detail.form EditField SubmitEdit ToggleEdit ]

                        else
                            []
                       )
                    ++ [ section [ class "lib-docs" ]
                            ([ h3 [] [ text (t "library.documents") ] ]
                                ++ (if List.isEmpty item.documents then
                                        [ p [ class "lib-muted", testid "library-no-docs" ] [ text (t "library.noDocs") ] ]

                                    else
                                        []
                                   )
                                ++ [ ul [ class "lib-doc-list" ] (List.map (viewDoc shared) item.documents)
                                   , if storageOk then
                                        div
                                            [ class
                                                (if detail.dragOver then
                                                    "lib-drop is-over"

                                                 else
                                                    "lib-drop "
                                                )
                                            , preventDefaultOn "dragover" (D.succeed ( DragOver True, True ))
                                            , on "dragleave" (D.succeed (DragOver False))
                                            , preventDefaultOn "drop" (D.map (\m -> ( m, True )) (filesDecoder [ "dataTransfer", "files" ]))
                                            , testid "library-drop"
                                            ]
                                            ([ p [] [ text (t "library.dropHint") ]
                                             , div [ class "lib-drop-row" ]
                                                [ select [ class "dm-input", onInput SetKind, attribute "aria-label" (t "library.kindLabel"), testid "library-upload-kind" ]
                                                    (List.map (\k -> option [ value k, selected (detail.kind == k) ] [ text (t ("library.kind." ++ k)) ]) H.docKinds)
                                                , label [ class "dm-btn dm-btn-primary" ]
                                                    [ text (t "library.chooseFile")
                                                    , input
                                                        [ type_ "file"
                                                        , A.accept ".pdf,.png,.jpg,.jpeg,.webp"
                                                        , A.multiple True
                                                        , A.hidden True
                                                        , testid "library-file-input"
                                                        , on "change" (filesDecoder [ "target", "files" ])
                                                        ]
                                                        []
                                                    ]
                                                ]
                                             ]
                                                ++ List.map
                                                    (\( n, pr ) ->
                                                        div [ class "lib-progress", testid "library-upload-progress" ]
                                                            [ span [] [ text n ], node "progress" [ value (String.fromFloat pr), A.max "1" ] [] ]
                                                    )
                                                    detail.uploads
                                            )

                                     else
                                        p [ class "lib-error" ] [ text (t "library.storageMissingUpload") ]
                                   ]
                                ++ (case detail.error of
                                        Just e ->
                                            [ p [ class "lib-error", attribute "role" "alert", testid "library-upload-error" ] [ text e ] ]

                                        Nothing ->
                                            []
                                   )
                            )
                       , Html.map MaintenanceMsg (Maintenance.view shared item storageOk model.maintenance)
                       , viewCodes shared item
                       ]
                )
            ]


viewDoc : Shared -> Doc -> Html Msg
viewDoc shared d =
    let
        t =
            Shared.t shared

        pagesText =
            case d.pages of
                Just n ->
                    if n > 0 then
                        " · " ++ Shared.tv shared "library.pages" [ ( "n", String.fromInt n ) ]

                    else
                        ""

                Nothing ->
                    ""
    in
    li [ class "lib-doc", testid ("library-doc-" ++ d.id) ]
        (div [ class "lib-doc-main" ]
            [ a [ href (fileUrl d.id Nothing), A.target "_blank", A.rel "noreferrer", testid "library-doc-open" ] [ strong [] [ text d.title ] ]
            , span [ class "lib-muted" ] [ text (t ("library.kind." ++ d.kind) ++ " · " ++ H.formatSize d.sizeBytes ++ pagesText) ]
            ]
            :: viewStatusPills shared d
            ++ [ div [ class "lib-doc-actions" ]
                    ([ a [ class "dm-btn dm-btn-sm", href ("/api/library/documents/" ++ d.id ++ "/file?download=1"), A.download d.filename, testid "library-doc-download" ] [ text (t "library.download") ]
                     , button [ type_ "button", class "dm-btn dm-btn-sm", onClick (RenameDoc d) ] [ text (t "library.rename") ]
                     ]
                        ++ (if d.mimeType == "application/pdf" then
                                [ button [ type_ "button", class "dm-btn dm-btn-sm", onClick (Reindex d), disabled (d.textStatus == "pending" || d.codesStatus == "pending"), testid "library-doc-reindex" ] [ text (t "library.reindex") ] ]

                            else
                                []
                           )
                        ++ [ button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-danger", onClick (DeleteDoc d), testid "library-doc-delete" ] [ text (t "library.delete") ] ]
                    )
               ]
        )


viewCodes : Shared -> Item -> Html Msg
viewCodes shared item =
    let
        t =
            Shared.t shared

        tv =
            Shared.tv shared

        reading =
            List.any (\d -> d.codesStatus == "pending") item.documents

        docs =
            List.filter (\d -> List.any (\c -> c.docId == d.id) item.codes) item.documents
    in
    if List.isEmpty item.codes && not reading then
        text ""

    else
        details [ class "lib-codes", attribute "open" "", testid "library-codes" ]
            (summary []
                [ text
                    (t "library.codes.title"
                        ++ " · "
                        ++ tv "library.codes.count" [ ( "n", String.fromInt (List.length item.codes) ) ]
                        ++ (if reading then
                                " · " ++ t "library.codes.reading"

                            else
                                ""
                           )
                    )
                ]
                :: List.map
                    (\d ->
                        div []
                            [ p [ class "lib-codes-doc" ] [ text d.title ]
                            , table [ class "lib-codes-table", testid ("library-codes-" ++ d.id) ]
                                [ node "colgroup" [] [ node "col" [ class "c-code" ] [], node "col" [ class "c-kind" ] [], node "col" [] [], node "col" [] [] ]
                                , thead [] [ tr [] [ th [] [ text (t "library.codes.code") ], th [] [ text (t "library.codes.kind") ], th [] [ text (t "library.codes.meaning") ], th [] [ text (t "library.codes.action") ] ] ]
                                , tbody []
                                    (item.codes
                                        |> List.filter (\c -> c.docId == d.id)
                                        |> List.map
                                            (\c ->
                                                tr [ testid "library-code-row" ]
                                                    [ td [ class "lib-code" ] [ text c.code ]
                                                    , td [] [ text (t ("library.codes.kind." ++ c.kind) ++ " "), a [ href (fileUrl c.docId (Just c.page)), A.target "_blank", A.rel "noreferrer" ] [ text (tv "library.page" [ ( "n", String.fromInt c.page ) ]) ] ]
                                                    , td []
                                                        [ text
                                                            (c.meaning
                                                                ++ (if c.cause /= "" then
                                                                        " — " ++ c.cause

                                                                    else
                                                                        ""
                                                                   )
                                                            )
                                                        ]
                                                    , td [] [ text c.action ]
                                                    ]
                                            )
                                    )
                                ]
                            ]
                    )
                    docs
            )
