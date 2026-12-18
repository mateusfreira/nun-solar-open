module Pages.Library.Maintenance.Helpers exposing
    ( CatalogModel
    , DoneForm
    , Field(..)
    , Form
    , Found
    , ItemView
    , Log
    , LogForm
    , Ownership
    , Task
    , TaskForm
    , Template
    , Warranty
    , applyCatalog
    , applyReceipt
    , applyTemplate
    , catalogModels
    , catalogMonths
    , catalogWarrantyText
    , dayMonthYear
    , duePillClass
    , dueText
    , emptyForm
    , emptyTaskForm
    , encodeDone
    , encodeLog
    , encodeTask
    , everyText
    , encodeForm
    , formOf
    , foundDecoder
    , itemViewDecoder
    , monthYear
    , pillClass
    , pillText
    , reais
    , setField
    , templateTitle
    , templatesDecoder
    )

{-| Pure helpers of the "Maintenance and warranty" section of a Library item
(unit-tested): the shapes of /api/maintenance, the purchase form, the
warranty texts, the models of the planner's catalog, and the texts and
bodies of the recurring tasks and of the history.
-}

import Json.Decode as D
import Json.Encode as E
import Pages.OffGrid.Catalog as Catalog


{-| Purchase and warranty saved for an item.
-}
type alias Ownership =
    { purchasedAt : Maybe String
    , store : String
    , price : Maybe Float
    , warrantyMonths : Maybe Int
    , warrantyUntil : Maybe String
    , warrantySource : String
    , catalogId : Maybe String
    , receiptDocumentId : Maybe String
    }


{-| Worked out by the server from the end date and today at the house.
-}
type alias Warranty =
    { until : Maybe String, daysLeft : Maybe Int, status : String }


{-| A recurring task of the item. `dueInDays` (negative = overdue) and
`status` ("overdue" | "today" | "upcoming") are worked out by the server.
-}
type alias Task =
    { id : String
    , title : String
    , everyDays : Int
    , nextDueAt : String
    , active : Bool
    , dueInDays : Int
    , status : String
    }


{-| One maintenance that happened: from a task, or on its own.
-}
type alias Log =
    { id : String, doneAt : String, what : String, notes : String, cost : Maybe Float }


{-| A suggested task for a Library category.
-}
type alias Template =
    { id : String, everyDays : Int, titleEn : String, titlePt : String }


{-| `today` is the house's current date (`YYYY-MM-DD`).
-}
type alias ItemView =
    { ownership : Maybe Ownership, warranty : Warranty, today : String, tasks : List Task, logs : List Log }


{-| What a model read from a receipt; `Nothing` is what the file does not say.
-}
type alias Found =
    { purchasedAt : Maybe String
    , store : Maybe String
    , price : Maybe Float
    , warrantyMonths : Maybe Int
    , warrantyUntil : Maybe String
    }


{-| The form as typed. `warrantySource`, `catalogId` and `receiptDocumentId` have no input: they follow what the person does.
-}
type alias Form =
    { purchasedAt : String
    , store : String
    , price : String
    , warrantyMonths : String
    , warrantyUntil : String
    , warrantySource : String
    , catalogId : Maybe String
    , receiptDocumentId : Maybe String
    }


type Field
    = PurchasedAt
    | Store
    | Price
    | WarrantyMonths
    | WarrantyUntil


nullable : String -> D.Decoder a -> D.Decoder (Maybe a)
nullable f dec =
    D.oneOf [ D.field f (D.nullable dec), D.succeed Nothing ]


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


ownershipDecoder : D.Decoder Ownership
ownershipDecoder =
    D.succeed Ownership
        |> andMap (nullable "purchasedAt" D.string)
        |> andMap (D.map (Maybe.withDefault "") (nullable "store" D.string))
        |> andMap (nullable "price" D.float)
        |> andMap (nullable "warrantyMonths" D.int)
        |> andMap (nullable "warrantyUntil" D.string)
        |> andMap (D.map (Maybe.withDefault "typed") (nullable "warrantySource" D.string))
        |> andMap (nullable "catalogId" D.string)
        |> andMap (nullable "receiptDocumentId" D.string)


{-| The answer of GET /api/maintenance/items/{id} and of the PUT.
-}
itemViewDecoder : D.Decoder ItemView
itemViewDecoder =
    D.map5 ItemView
        (nullable "ownership" ownershipDecoder)
        (D.field "warranty"
            (D.map3 Warranty
                (nullable "until" D.string)
                (nullable "daysLeft" D.int)
                (D.map (Maybe.withDefault "none") (nullable "status" D.string))
            )
        )
        (D.map (Maybe.withDefault "") (nullable "today" D.string))
        (D.map (Maybe.withDefault []) (nullable "tasks" (D.list taskDecoder)))
        (D.map (Maybe.withDefault []) (nullable "logs" (D.list logDecoder)))


taskDecoder : D.Decoder Task
taskDecoder =
    D.map7 Task
        (D.field "id" D.string)
        (D.field "title" D.string)
        (D.field "everyDays" D.int)
        (D.field "nextDueAt" D.string)
        (D.map (Maybe.withDefault True) (nullable "active" D.bool))
        (D.field "dueInDays" D.int)
        (D.field "status" D.string)


logDecoder : D.Decoder Log
logDecoder =
    D.map5 Log
        (D.field "id" D.string)
        (D.field "doneAt" D.string)
        (D.field "what" D.string)
        (D.map (Maybe.withDefault "") (nullable "notes" D.string))
        (nullable "cost" D.float)


{-| The answer of GET /api/maintenance/templates.
-}
templatesDecoder : D.Decoder (List Template)
templatesDecoder =
    D.list
        (D.map4 Template
            (D.field "id" D.string)
            (D.field "everyDays" D.int)
            (D.field "titleEn" D.string)
            (D.field "titlePt" D.string)
        )


{-| `fields` of the receipt answer.
-}
foundDecoder : D.Decoder Found
foundDecoder =
    D.map5 Found
        (nullable "purchasedAt" D.string)
        (nullable "store" D.string)
        (nullable "price" D.float)
        (nullable "warrantyMonths" D.int)
        (nullable "warrantyUntil" D.string)


emptyForm : Form
emptyForm =
    { purchasedAt = ""
    , store = ""
    , price = ""
    , warrantyMonths = ""
    , warrantyUntil = ""
    , warrantySource = "typed"
    , catalogId = Nothing
    , receiptDocumentId = Nothing
    }


{-| The form filled from what is saved (empty when nothing is). The price is a plain number.
-}
formOf : Maybe Ownership -> Form
formOf ownership =
    case ownership of
        Nothing ->
            emptyForm

        Just o ->
            { purchasedAt = Maybe.withDefault "" o.purchasedAt
            , store = o.store
            , price = o.price |> Maybe.map String.fromFloat |> Maybe.withDefault ""
            , warrantyMonths = o.warrantyMonths |> Maybe.map String.fromInt |> Maybe.withDefault ""
            , warrantyUntil = Maybe.withDefault "" o.warrantyUntil
            , warrantySource = o.warrantySource
            , catalogId = o.catalogId
            , receiptDocumentId = o.receiptDocumentId
            }


{-| Typing in a field. The warranty is given in months or as an end date:
typing one clears the other, and the warranty becomes a typed one (no longer
the catalog's or the receipt's).
-}
setField : Field -> String -> Form -> Form
setField field v f =
    case field of
        PurchasedAt ->
            { f | purchasedAt = v }

        Store ->
            { f | store = v }

        Price ->
            { f | price = v }

        WarrantyMonths ->
            { f | warrantyMonths = v, warrantyUntil = "", warrantySource = "typed", catalogId = Nothing }

        WarrantyUntil ->
            { f | warrantyUntil = v, warrantyMonths = "", warrantySource = "typed", catalogId = Nothing }


{-| A receipt was read: every field it found goes into the form, what it did
not find stays as it was, and the warranty now comes from the receipt.
-}
applyReceipt : Found -> Form -> Form
applyReceipt found f =
    { f
        | purchasedAt = Maybe.withDefault f.purchasedAt found.purchasedAt
        , store = Maybe.withDefault f.store found.store
        , price = found.price |> Maybe.map String.fromFloat |> Maybe.withDefault f.price
        , warrantyMonths = found.warrantyMonths |> Maybe.map String.fromInt |> Maybe.withDefault f.warrantyMonths
        , warrantyUntil = Maybe.withDefault f.warrantyUntil found.warrantyUntil
        , warrantySource = "receipt"
        , catalogId = Nothing
    }


{-| A model of the off-grid planner's catalog (Pages.OffGrid.Catalog), with
what the purchase form can take from it. The price is the listing's (PIX for
the panels), looked up on `Catalog.pricesDate`.
-}
type alias CatalogModel =
    { id : String, name : String, store : String, price : Float, warrantyYears : Float }


slim : { a | id : String, name : String, store : String, price : Float, warrantyYears : Float } -> CatalogModel
slim m =
    { id = m.id, name = m.name, store = m.store, price = m.price, warrantyYears = m.warrantyYears }


{-| The catalog models to choose from for a Library category, in the
catalog's order. Only panels, inverters, batteries and power stations have
any (station packs and offers are not offered).
-}
catalogModels : String -> List CatalogModel
catalogModels category =
    case category of
        "panel" ->
            List.map slim Catalog.panels

        "inverter" ->
            List.map slim Catalog.inverters

        "battery" ->
            List.map slim Catalog.batteries

        "power_station" ->
            List.map slim Catalog.powerStations

        _ ->
            []


{-| The catalog gives the warranty in years (90 days = 0.25); the form takes months.
-}
catalogMonths : Float -> Int
catalogMonths warrantyYears =
    round (warrantyYears * 12)


{-| "12 years warranty", "1 year warranty", "6 months warranty", "1 month
warranty", or that the listing states none (0). Takes the translator.
-}
catalogWarrantyText : (String -> List ( String, String ) -> String) -> Float -> String
catalogWarrantyText tv warrantyYears =
    let
        months =
            catalogMonths warrantyYears
    in
    if months <= 0 then
        tv "maintenance.catalog.warranty.unknown" []

    else if months == 12 then
        tv "maintenance.catalog.warranty.year1" []

    else if modBy 12 months == 0 then
        tv "maintenance.catalog.warranty.years" [ ( "n", String.fromInt (months // 12) ) ]

    else if months == 1 then
        tv "maintenance.catalog.warranty.month1" []

    else
        tv "maintenance.catalog.warranty.months" [ ( "n", String.fromInt months ) ]


{-| A catalog model was chosen: its store and price go into the form, and
its warranty in months when the listing states one (the end date is then
worked out by the server); a model without a stated warranty leaves both
warranty fields as they were. The purchase date is never touched.
-}
applyCatalog : CatalogModel -> Form -> Form
applyCatalog m f =
    let
        months =
            catalogMonths m.warrantyYears

        filled =
            { f | store = m.store, price = String.fromFloat m.price, warrantySource = "catalog", catalogId = Just m.id }
    in
    if months > 0 then
        { filled | warrantyMonths = String.fromInt months, warrantyUntil = "" }

    else
        filled


{-| Brazilian reais, the same in both languages: `R$ 4.890,00`, `R$ 687,27`.
-}
reais : Float -> String
reais amount =
    let
        cents =
            round (abs amount * 100)

        thousands n =
            if n < 1000 then
                String.fromInt n

            else
                thousands (n // 1000) ++ "." ++ String.padLeft 3 '0' (String.fromInt (modBy 1000 n))

        sign =
            if amount < 0 && cents > 0 then
                "-"

            else
                ""
    in
    "R$ " ++ sign ++ thousands (cents // 100) ++ "," ++ String.padLeft 2 '0' (String.fromInt (modBy 100 cents))


{-| The PUT body. An empty field is null (see `numberOrNull` for a number that cannot be read).
-}
encodeForm : Form -> E.Value
encodeForm f =
    let
        maybe =
            Maybe.map E.string >> Maybe.withDefault E.null
    in
    E.object
        [ ( "purchasedAt", textOrNull f.purchasedAt )
        , ( "store", E.string f.store )
        , ( "price", numberOrNull (String.toFloat >> Maybe.map E.float) f.price )
        , ( "warrantyMonths", numberOrNull wholeNumber f.warrantyMonths )
        , ( "warrantyUntil", textOrNull f.warrantyUntil )
        , ( "warrantySource", E.string f.warrantySource )
        , ( "catalogId", maybe f.catalogId )
        , ( "receiptDocumentId", maybe f.receiptDocumentId )
        ]


{-| `2027-03-10` → `03/2027`.
-}
monthYear : String -> String
monthYear date =
    case String.split "-" date of
        [ year, month, _ ] ->
            month ++ "/" ++ year

        _ ->
            date


{-| The words of the status pill: "200 days left", "1 day left", "ends
today", "expired 1 day ago", "expired 5 days ago". Takes the translator
(`Shared.tv shared`).
-}
pillText : (String -> List ( String, String ) -> String) -> Int -> String
pillText tv daysLeft =
    if daysLeft > 1 then
        tv "maintenance.warranty.daysLeft" [ ( "n", String.fromInt daysLeft ) ]

    else if daysLeft == 1 then
        tv "maintenance.warranty.dayLeft1" []

    else if daysLeft == 0 then
        tv "maintenance.warranty.endsToday" []

    else if daysLeft == -1 then
        tv "maintenance.warranty.expired1" []

    else
        tv "maintenance.warranty.expired" [ ( "n", String.fromInt (abs daysLeft) ) ]


{-| The Library pill class of a warranty status.
-}
pillClass : String -> String
pillClass status =
    case status of
        "active" ->
            "is-ok"

        "ending" ->
            "is-warn"

        _ ->
            "is-bad"


-- TASKS AND HISTORY


{-| When a task is due: "5 days overdue", "1 day overdue", "due today", "in
1 day", "in 12 days". Takes the translator.
-}
dueText : (String -> List ( String, String ) -> String) -> Int -> String
dueText tv dueInDays =
    if dueInDays < -1 then
        tv "maintenance.tasks.overdue" [ ( "n", String.fromInt (abs dueInDays) ) ]

    else if dueInDays == -1 then
        tv "maintenance.tasks.overdue1" []

    else if dueInDays == 0 then
        tv "maintenance.tasks.dueToday" []

    else if dueInDays == 1 then
        tv "maintenance.tasks.dueIn1" []

    else
        tv "maintenance.tasks.dueIn" [ ( "n", String.fromInt dueInDays ) ]


{-| "every 90 days", "every day".
-}
everyText : (String -> List ( String, String ) -> String) -> Int -> String
everyText tv everyDays =
    if everyDays == 1 then
        tv "maintenance.tasks.every1" []

    else
        tv "maintenance.tasks.every" [ ( "n", String.fromInt everyDays ) ]


{-| The Library pill class of a task's status.
-}
duePillClass : String -> String
duePillClass status =
    case status of
        "overdue" ->
            "is-bad"

        "today" ->
            "is-warn"

        _ ->
            "is-ok"


{-| `2026-03-10` → `10/03/2026`.
-}
dayMonthYear : String -> String
dayMonthYear date =
    case String.split "-" date of
        [ year, month, day ] ->
            day ++ "/" ++ month ++ "/" ++ year

        _ ->
            date


{-| The title of a suggestion in the screen's language (Portuguese or English).
-}
templateTitle : Bool -> Template -> String
templateTitle portuguese template =
    if portuguese then
        template.titlePt

    else
        template.titleEn


{-| The "add task" form as typed. `templateId` has no input: it is the suggestion that was pressed.
-}
type alias TaskForm =
    { title : String, every : String, next : String, templateId : Maybe String }


emptyTaskForm : TaskForm
emptyTaskForm =
    { title = "", every = "", next = "", templateId = Nothing }


{-| A suggestion was pressed: it fills the title and the days, and is
remembered (editing the title afterwards keeps it). The next date is not touched.
-}
applyTemplate : Bool -> Template -> TaskForm -> TaskForm
applyTemplate portuguese template f =
    { f | title = templateTitle portuguese template, every = String.fromInt template.everyDays, templateId = Just template.id }


{-| The "done" form of a task: the day, and optional notes and cost.
-}
type alias DoneForm =
    { date : String, notes : String, cost : String }


{-| The form of a maintenance recorded on its own.
-}
type alias LogForm =
    { date : String, what : String, notes : String, cost : String }


textOrNull : String -> E.Value
textOrNull s =
    if String.trim s == "" then
        E.null

    else
        E.string (String.trim s)


{-| An empty field is null. A number that cannot be read goes as it was
typed, so the server answers with its own message.
-}
numberOrNull : (String -> Maybe E.Value) -> String -> E.Value
numberOrNull parse s =
    if String.trim s == "" then
        E.null

    else
        parse (String.trim s) |> Maybe.withDefault (E.string s)


wholeNumber : String -> Maybe E.Value
wholeNumber s =
    case String.toInt s of
        Just n ->
            Just (E.int n)

        Nothing ->
            Maybe.map E.float (String.toFloat s)


{-| The body of POST /api/maintenance/tasks for the item. An empty next
date is null: the server then counts the days from today.
-}
encodeTask : String -> TaskForm -> E.Value
encodeTask itemId f =
    E.object
        [ ( "itemId", E.string itemId )
        , ( "title", E.string f.title )
        , ( "everyDays", numberOrNull wholeNumber f.every )
        , ( "nextDueAt", textOrNull f.next )
        , ( "templateId", f.templateId |> Maybe.map E.string |> Maybe.withDefault E.null )
        ]


{-| The body of POST /api/maintenance/tasks/{id}/done. An emptied date is null: the server uses today.
-}
encodeDone : DoneForm -> E.Value
encodeDone f =
    E.object
        [ ( "doneAt", textOrNull f.date )
        , ( "notes", E.string f.notes )
        , ( "cost", numberOrNull (String.toFloat >> Maybe.map E.float) f.cost )
        ]


{-| The body of POST /api/maintenance/logs for the item.
-}
encodeLog : String -> LogForm -> E.Value
encodeLog itemId f =
    E.object
        [ ( "itemId", E.string itemId )
        , ( "doneAt", textOrNull f.date )
        , ( "what", E.string f.what )
        , ( "notes", E.string f.notes )
        , ( "cost", numberOrNull (String.toFloat >> Maybe.map E.float) f.cost )
        ]
