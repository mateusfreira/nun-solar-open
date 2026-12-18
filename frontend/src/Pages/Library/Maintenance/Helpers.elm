module Pages.Library.Maintenance.Helpers exposing
    ( Field(..)
    , Form
    , Found
    , ItemView
    , Ownership
    , Warranty
    , applyReceipt
    , emptyForm
    , encodeForm
    , formOf
    , foundDecoder
    , itemViewDecoder
    , monthYear
    , pillClass
    , pillText
    , setField
    )

{-| Pure helpers of the "Maintenance and warranty" section of a Library item
(unit-tested): the shapes of /api/maintenance, the purchase form and the
warranty texts.
-}

import Json.Decode as D
import Json.Encode as E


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
typing one clears the other, and the warranty becomes a typed one.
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
            { f | warrantyMonths = v, warrantyUntil = "", warrantySource = "typed" }

        WarrantyUntil ->
            { f | warrantyUntil = v, warrantyMonths = "", warrantySource = "typed" }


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
    }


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
