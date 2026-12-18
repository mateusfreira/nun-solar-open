module LibraryMaintenanceTest exposing (suite)

import Dict
import Expect
import I18n exposing (Locale(..))
import Json.Decode as D
import Json.Encode as E
import Pages.Library.Maintenance.Helpers as H exposing (Field(..))
import Pages.OffGrid.Catalog as Catalog
import Test exposing (Test, describe, test)


{-| The texts of the pill and of the catalog's warranty, as in locales/en.json and locales/pt-BR.json.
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
            , ( "maintenance.catalog.warranty.years", "{n} years warranty" )
            , ( "maintenance.catalog.warranty.year1", "1 year warranty" )
            , ( "maintenance.catalog.warranty.months", "{n} months warranty" )
            , ( "maintenance.catalog.warranty.month1", "1 month warranty" )
            , ( "maintenance.catalog.warranty.unknown", "No warranty stated in the listing" )
            ]
    , pt =
        Dict.fromList
            [ ( "maintenance.warranty.daysLeft", "faltam {n} dias" )
            , ( "maintenance.warranty.dayLeft1", "falta 1 dia" )
            , ( "maintenance.warranty.endsToday", "acaba hoje" )
            , ( "maintenance.warranty.expired", "venceu há {n} dias" )
            , ( "maintenance.warranty.expired1", "venceu há 1 dia" )
            , ( "maintenance.catalog.warranty.years", "Garantia de {n} anos" )
            , ( "maintenance.catalog.warranty.year1", "Garantia de 1 ano" )
            , ( "maintenance.catalog.warranty.months", "Garantia de {n} meses" )
            , ( "maintenance.catalog.warranty.month1", "Garantia de 1 mês" )
            , ( "maintenance.catalog.warranty.unknown", "Garantia não informada no anúncio" )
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


{-| A catalog model, as the picker offers it.
-}
catalogModel : Float -> H.CatalogModel
catalogModel warrantyYears =
    { id = "felicity-8048", name = "Felicity IVEM8048 8 kW", store = "Mercado Livre", price = 5049.99, warrantyYears = warrantyYears }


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
        , test "typing the months or the end date forgets the catalog model" <|
            \_ ->
                [ H.setField WarrantyMonths "12", H.setField WarrantyUntil "2028-01-01" ]
                    |> List.map (\edit -> H.applyCatalog (catalogModel 2) (H.formOf (Just saved)) |> edit |> (\f -> ( f.warrantySource, f.catalogId )))
                    |> Expect.equal [ ( "typed", Nothing ), ( "typed", Nothing ) ]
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
        , test "a receipt read after a catalog model forgets the catalog model" <|
            \_ ->
                H.applyCatalog (catalogModel 2) H.emptyForm
                    |> H.applyReceipt { nothingFound | store = Just "Loja da Nota" }
                    |> (\f -> ( f.store, f.warrantySource, f.catalogId ))
                    |> Expect.equal ( "Loja da Nota", "receipt", Nothing )
        , test "the catalog's warranty in Portuguese: years, one year, months, one month, not stated" <|
            \_ ->
                List.map (H.catalogWarrantyText (I18n.tv (texts PtBR))) [ 12, 1, 0.5, 0.25, 1 / 12, 0 ]
                    |> Expect.equal [ "Garantia de 12 anos", "Garantia de 1 ano", "Garantia de 6 meses", "Garantia de 3 meses", "Garantia de 1 mês", "Garantia não informada no anúncio" ]
        , test "the catalog's warranty in English" <|
            \_ ->
                List.map (H.catalogWarrantyText (I18n.tv (texts En))) [ 12, 1, 0.5, 0.25, 1 / 12, 0, 1.5 ]
                    |> Expect.equal [ "12 years warranty", "1 year warranty", "6 months warranty", "3 months warranty", "1 month warranty", "No warranty stated in the listing", "18 months warranty" ]
        , test "a price in reais: dot for thousands, comma and two decimals, the same in both languages" <|
            \_ ->
                List.map H.reais [ 4890, 687.27, 19990, 0.5, 0, 1234567.891, 999.999 ]
                    |> Expect.equal [ "R$ 4.890,00", "R$ 687,27", "R$ 19.990,00", "R$ 0,50", "R$ 0,00", "R$ 1.234.567,89", "R$ 1.000,00" ]
        , test "an inverter is offered the catalog's inverters, in order" <|
            \_ ->
                H.catalogModels "inverter"
                    |> List.map (\m -> ( m.id, m.name, ( m.store, m.price, m.warrantyYears ) ))
                    |> Expect.equal (List.map (\m -> ( m.id, m.name, ( m.store, m.price, m.warrantyYears ) )) Catalog.inverters)
        , test "panels, batteries and power stations are offered their own lists; a breaker and the rest none" <|
            \_ ->
                List.map (H.catalogModels >> List.map .id) [ "panel", "battery", "power_station", "breaker", "charge_controller", "ac", "other", "" ]
                    |> Expect.equal [ List.map .id Catalog.panels, List.map .id Catalog.batteries, List.map .id Catalog.powerStations, [], [], [], [], [] ]
        , test "a catalog model with 2 years fills store, price and 24 months, clears the end date, and becomes the source" <|
            \_ ->
                H.applyCatalog (catalogModel 2) (H.formOf (Just { saved | warrantyMonths = Nothing, warrantyUntil = Just "2030-01-01" }))
                    |> Expect.equal
                        { purchasedAt = "2025-03-10"
                        , store = "Mercado Livre"
                        , price = "5049.99"
                        , warrantyMonths = "24"
                        , warrantyUntil = ""
                        , warrantySource = "catalog"
                        , catalogId = Just "felicity-8048"
                        , receiptDocumentId = Just "doc1"
                        }
        , test "a catalog model with no stated warranty leaves the warranty fields alone" <|
            \_ ->
                [ H.formOf (Just saved), H.formOf (Just { saved | warrantyMonths = Nothing, warrantyUntil = Just "2030-01-01" }), H.emptyForm ]
                    |> List.map (H.applyCatalog (catalogModel 0) >> (\f -> ( ( f.store, f.price ), ( f.warrantyMonths, f.warrantyUntil ), ( f.warrantySource, f.catalogId ) )))
                    |> Expect.equal
                        [ ( ( "Mercado Livre", "5049.99" ), ( "24", "2027-03-10" ), ( "catalog", Just "felicity-8048" ) )
                        , ( ( "Mercado Livre", "5049.99" ), ( "", "2030-01-01" ), ( "catalog", Just "felicity-8048" ) )
                        , ( ( "Mercado Livre", "5049.99" ), ( "", "" ), ( "catalog", Just "felicity-8048" ) )
                        ]
        , test "the chosen catalog model is sent with the rest" <|
            \_ ->
                H.applyCatalog (catalogModel 2) { emptyTyped | purchasedAt = "2025-03-10" }
                    |> H.encodeForm
                    |> E.encode 0
                    |> Expect.equal "{\"purchasedAt\":\"2025-03-10\",\"store\":\"Mercado Livre\",\"price\":5049.99,\"warrantyMonths\":24,\"warrantyUntil\":null,\"warrantySource\":\"catalog\",\"catalogId\":\"felicity-8048\",\"receiptDocumentId\":null}"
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
