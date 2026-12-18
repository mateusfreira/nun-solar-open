module Pages.Library.Maintenance.Helpers exposing
    ( CatalogModel
    , Field(..)
    , Form
    , Found
    , ItemView
    , Ownership
    , Warranty
    , applyCatalog
    , applyReceipt
    , catalogModels
    , catalogMonths
    , catalogWarrantyText
    , emptyForm
    , encodeForm
    , formOf
    , foundDecoder
    , itemViewDecoder
    , monthYear
    , pillClass
    , pillText
    , reais
    , setField
    )

{-| Pure helpers of the "Maintenance and warranty" section of a Library item
(unit-tested): the shapes of /api/maintenance, the purchase form, the
warranty texts and the models of the planner's catalog.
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


type alias ItemView =
    { ownership : Maybe Ownership, warranty : Warranty }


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
    D.map2 ItemView
        (nullable "ownership" ownershipDecoder)
        (D.field "warranty"
            (D.map3 Warranty
                (nullable "until" D.string)
                (nullable "daysLeft" D.int)
                (D.map (Maybe.withDefault "none") (nullable "status" D.string))
            )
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


{-| The PUT body. An empty field is null. A number that cannot be read goes
as it was typed, so the server answers with its own message.
-}
encodeForm : Form -> E.Value
encodeForm f =
    let
        textOrNull s =
            if String.trim s == "" then
                E.null

            else
                E.string (String.trim s)

        numberOrNull parse s =
            if String.trim s == "" then
                E.null

            else
                parse (String.trim s) |> Maybe.withDefault (E.string s)

        whole s =
            case String.toInt s of
                Just n ->
                    Just (E.int n)

                Nothing ->
                    Maybe.map E.float (String.toFloat s)

        maybe =
            Maybe.map E.string >> Maybe.withDefault E.null
    in
    E.object
        [ ( "purchasedAt", textOrNull f.purchasedAt )
        , ( "store", E.string f.store )
        , ( "price", numberOrNull (String.toFloat >> Maybe.map E.float) f.price )
        , ( "warrantyMonths", numberOrNull whole f.warrantyMonths )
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
