module LibraryMaintenanceTest exposing (suite)

import Dict
import Expect
import I18n exposing (Locale(..))
import Json.Decode as D
import Json.Encode as E
import Pages.Library.Maintenance.Helpers as H exposing (Field(..))
import Test exposing (Test, describe, test)


{-| The texts of the pill, as in locales/en.json and locales/pt-BR.json.
-}
texts : Locale -> I18n.I18n
texts locale =
    { locale = locale
    , en =
        Dict.fromList
            [ ( "maintenance.warranty.daysLeft", "{n} days left" )
            , ( "maintenance.warranty.dayLeft1", "1 day left" )
            , ( "maintenance.warranty.endsToday", "ends today" )
            , ( "maintenance.warranty.expired", "expired {n} days ago" )
            , ( "maintenance.warranty.expired1", "expired 1 day ago" )
            ]
    , pt =
        Dict.fromList
            [ ( "maintenance.warranty.daysLeft", "faltam {n} dias" )
            , ( "maintenance.warranty.dayLeft1", "falta 1 dia" )
            , ( "maintenance.warranty.endsToday", "acaba hoje" )
            , ( "maintenance.warranty.expired", "venceu há {n} dias" )
            , ( "maintenance.warranty.expired1", "venceu há 1 dia" )
            ]
    }


saved : H.Ownership
saved =
    { purchasedAt = Just "2025-03-10"
    , store = "Loja Solar Exemplo"
    , price = Just 4890
    , warrantyMonths = Just 24
    , warrantyUntil = Just "2027-03-10"
    , warrantySource = "receipt"
    , catalogId = Nothing
    , receiptDocumentId = Just "doc1"
    }


nothingFound : H.Found
nothingFound =
    { purchasedAt = Nothing, store = Nothing, price = Nothing, warrantyMonths = Nothing, warrantyUntil = Nothing }


suite : Test
suite =
    describe "Library maintenance helpers"
        [ test "the warranty end shows as month/year" <|
            \_ ->
                [ H.monthYear "2027-03-10", H.monthYear "2026-12-01", H.monthYear "soon" ]
                    |> Expect.equal [ "03/2027", "12/2026", "soon" ]
        , test "pill wording in English: plural, singular, today and expired" <|
            \_ ->
                List.map (H.pillText (I18n.tv (texts En))) [ 200, 1, 0, -1, -5 ]
                    |> Expect.equal [ "200 days left", "1 day left", "ends today", "expired 1 day ago", "expired 5 days ago" ]
        , test "pill wording in Portuguese" <|
            \_ ->
                List.map (H.pillText (I18n.tv (texts PtBR))) [ 200, 1, 0, -1, -5 ]
                    |> Expect.equal [ "faltam 200 dias", "falta 1 dia", "acaba hoje", "venceu há 1 dia", "venceu há 5 dias" ]
        , test "pill colour: active is ok, ending warns, expired is bad" <|
            \_ -> List.map H.pillClass [ "active", "ending", "expired" ] |> Expect.equal [ "is-ok", "is-warn", "is-bad" ]
        , test "the form is filled from what is saved, the price as a plain number" <|
            \_ ->
                H.formOf (Just { saved | price = Just 4890.5 })
                    |> Expect.equal
                        { purchasedAt = "2025-03-10"
                        , store = "Loja Solar Exemplo"
                        , price = "4890.5"
                        , warrantyMonths = "24"
                        , warrantyUntil = "2027-03-10"
                        , warrantySource = "receipt"
                        , catalogId = Nothing
                        , receiptDocumentId = Just "doc1"
                        }
        , test "nothing saved gives an empty form with a typed warranty" <|
            \_ -> H.formOf Nothing |> Expect.equal H.emptyForm
        , test "typing the months clears the end date, and the warranty becomes typed" <|
            \_ ->
                H.setField WarrantyMonths "12" (H.formOf (Just saved))
                    |> (\f -> ( f.warrantyMonths, f.warrantyUntil, f.warrantySource ))
                    |> Expect.equal ( "12", "", "typed" )
        , test "typing the end date clears the months, and the warranty becomes typed" <|
            \_ ->
                H.setField WarrantyUntil "2028-01-01" (H.formOf (Just saved))
                    |> (\f -> ( f.warrantyMonths, f.warrantyUntil, f.warrantySource ))
                    |> Expect.equal ( "", "2028-01-01", "typed" )
        , test "typing the store or the price keeps the warranty and its source" <|
            \_ ->
                H.formOf (Just saved)
                    |> H.setField Store "Outra loja"
                    |> H.setField Price "10"
                    |> H.setField PurchasedAt "2025-04-01"
                    |> (\f -> ( ( f.store, f.price, f.purchasedAt ), ( f.warrantyMonths, f.warrantyUntil, f.warrantySource ) ))
                    |> Expect.equal ( ( "Outra loja", "10", "2025-04-01" ), ( "24", "2027-03-10", "receipt" ) )
        , test "a receipt fills what it found, leaves the rest, and becomes the source" <|
            \_ ->
                H.applyReceipt { nothingFound | store = Just "Loja da Nota", price = Just 5947 } (H.formOf (Just { saved | warrantySource = "typed" }))
                    |> (\f -> ( ( f.purchasedAt, f.store, f.price ), ( f.warrantyMonths, f.warrantyUntil, f.warrantySource ), f.receiptDocumentId ))
                    |> Expect.equal ( ( "2025-03-10", "Loja da Nota", "5947" ), ( "24", "2027-03-10", "receipt" ), Just "doc1" )
        , test "the PUT body: empty fields are null, numbers are numbers" <|
            \_ ->
                H.encodeForm { emptyTyped | purchasedAt = "2025-03-10", store = "Loja", price = "4890.50", warrantyMonths = "24", receiptDocumentId = Just "doc1" }
                    |> E.encode 0
                    |> Expect.equal "{\"purchasedAt\":\"2025-03-10\",\"store\":\"Loja\",\"price\":4890.5,\"warrantyMonths\":24,\"warrantyUntil\":null,\"warrantySource\":\"typed\",\"catalogId\":null,\"receiptDocumentId\":\"doc1\"}"
        , test "an empty form sends nulls" <|
            \_ ->
                H.encodeForm H.emptyForm
                    |> E.encode 0
                    |> Expect.equal "{\"purchasedAt\":null,\"store\":\"\",\"price\":null,\"warrantyMonths\":null,\"warrantyUntil\":null,\"warrantySource\":\"typed\",\"catalogId\":null,\"receiptDocumentId\":null}"
        , test "the server's answer is read, with nothing saved too" <|
            \_ ->
                [ "{\"itemId\":\"it1\",\"ownership\":{\"purchasedAt\":\"2025-03-10\",\"store\":\"Loja Solar Exemplo\",\"price\":4890.0,\"warrantyMonths\":24,\"warrantyUntil\":\"2027-03-10\",\"warrantySource\":\"receipt\",\"catalogId\":null,\"receiptDocumentId\":\"doc1\",\"updatedAt\":1766000000000},\"warranty\":{\"until\":\"2027-03-10\",\"daysLeft\":447,\"status\":\"active\"},\"tasks\":[],\"logs\":[]}"
                , "{\"itemId\":\"it1\",\"ownership\":null,\"warranty\":{\"until\":null,\"daysLeft\":null,\"status\":\"none\"},\"tasks\":[],\"logs\":[]}"
                ]
                    |> List.map (D.decodeString H.itemViewDecoder >> Result.toMaybe)
                    |> Expect.equal
                        [ Just { ownership = Just saved, warranty = { until = Just "2027-03-10", daysLeft = Just 447, status = "active" } }
                        , Just { ownership = Nothing, warranty = { until = Nothing, daysLeft = Nothing, status = "none" } }
                        ]
        , test "the receipt answer is read: null is what the file does not say" <|
            \_ ->
                D.decodeString H.foundDecoder "{\"purchasedAt\":\"2025-03-10\",\"store\":\"Loja Solar Exemplo\",\"price\":4890.0,\"warrantyMonths\":24,\"warrantyUntil\":null}"
                    |> Expect.equal (Ok { purchasedAt = Just "2025-03-10", store = Just "Loja Solar Exemplo", price = Just 4890, warrantyMonths = Just 24, warrantyUntil = Nothing })
        ]


emptyTyped : H.Form
emptyTyped =
    H.emptyForm
