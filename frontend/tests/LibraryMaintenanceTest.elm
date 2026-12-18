module LibraryMaintenanceTest exposing (suite)

import Dict
import Expect
import I18n exposing (Locale(..))
import Json.Decode as D
import Json.Encode as E
import Pages.Library.Maintenance.Helpers as H exposing (Field(..))
import Pages.OffGrid.Catalog as Catalog
import Test exposing (Test, describe, test)


{-| The texts of the pill, of the catalog's warranty and of the tasks, as in locales/en.json and locales/pt-BR.json.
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
            , ( "maintenance.tasks.every", "every {n} days" )
            , ( "maintenance.tasks.every1", "every day" )
            , ( "maintenance.tasks.overdue", "{n} days overdue" )
            , ( "maintenance.tasks.overdue1", "1 day overdue" )
            , ( "maintenance.tasks.dueToday", "due today" )
            , ( "maintenance.tasks.dueIn", "in {n} days" )
            , ( "maintenance.tasks.dueIn1", "in 1 day" )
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
            , ( "maintenance.tasks.every", "a cada {n} dias" )
            , ( "maintenance.tasks.every1", "todo dia" )
            , ( "maintenance.tasks.overdue", "venceu há {n} dias" )
            , ( "maintenance.tasks.overdue1", "venceu há 1 dia" )
            , ( "maintenance.tasks.dueToday", "vence hoje" )
            , ( "maintenance.tasks.dueIn", "em {n} dias" )
            , ( "maintenance.tasks.dueIn1", "em 1 dia" )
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


panelClean : H.Template
panelClean =
    { id = "panel-clean"
    , everyDays = 90
    , titleEn = "Clean the panels (water and a soft cloth, early morning or late afternoon)"
    , titlePt = "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)"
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
                [ "{\"itemId\":\"it1\",\"today\":\"2025-12-18\",\"ownership\":{\"purchasedAt\":\"2025-03-10\",\"store\":\"Loja Solar Exemplo\",\"price\":4890.0,\"warrantyMonths\":24,\"warrantyUntil\":\"2027-03-10\",\"warrantySource\":\"receipt\",\"catalogId\":null,\"receiptDocumentId\":\"doc1\",\"updatedAt\":1766000000000},\"warranty\":{\"until\":\"2027-03-10\",\"daysLeft\":447,\"status\":\"active\"},\"tasks\":[],\"logs\":[]}"
                , "{\"itemId\":\"it1\",\"ownership\":null,\"warranty\":{\"until\":null,\"daysLeft\":null,\"status\":\"none\"},\"tasks\":[],\"logs\":[]}"
                ]
                    |> List.map (D.decodeString H.itemViewDecoder >> Result.toMaybe)
                    |> Expect.equal
                        [ Just { ownership = Just saved, warranty = { until = Just "2027-03-10", daysLeft = Just 447, status = "active" }, today = "2025-12-18", tasks = [], logs = [] }
                        , Just { ownership = Nothing, warranty = { until = Nothing, daysLeft = Nothing, status = "none" }, today = "", tasks = [], logs = [] }
                        ]
        , test "the tasks and the history of the server's answer are read, in its order" <|
            \_ ->
                "{\"itemId\":\"it1\",\"today\":\"2026-03-10\",\"ownership\":null,\"warranty\":{\"until\":null,\"daysLeft\":null,\"status\":\"none\"},\"tasks\":[{\"id\":\"t1\",\"itemId\":\"it1\",\"title\":\"Limpar os painéis\",\"everyDays\":90,\"lastDoneAt\":null,\"nextDueAt\":\"2026-03-05\",\"templateId\":\"panel-clean\",\"notes\":\"\",\"active\":true,\"createdAt\":1766000000000,\"dueInDays\":-5,\"status\":\"overdue\"},{\"id\":\"t2\",\"itemId\":\"it1\",\"title\":\"Reapertar\",\"everyDays\":180,\"lastDoneAt\":\"2026-01-01\",\"nextDueAt\":\"2026-06-30\",\"templateId\":null,\"notes\":\"\",\"active\":false,\"createdAt\":1766000000001,\"dueInDays\":112,\"status\":\"upcoming\"}],\"logs\":[{\"id\":\"l1\",\"itemId\":\"it1\",\"taskId\":\"t1\",\"doneAt\":\"2026-03-10\",\"what\":\"Limpar os painéis\",\"notes\":\"\",\"cost\":120.0,\"createdAt\":1766000000000},{\"id\":\"l2\",\"itemId\":\"it1\",\"taskId\":null,\"doneAt\":\"2026-02-01\",\"what\":\"Troca do disjuntor\",\"notes\":\"40 A\",\"cost\":null,\"createdAt\":1766000000002}]}"
                    |> D.decodeString H.itemViewDecoder
                    |> Result.map (\v -> ( v.today, v.tasks, v.logs ))
                    |> Expect.equal
                        (Ok
                            ( "2026-03-10"
                            , [ { id = "t1", title = "Limpar os painéis", everyDays = 90, nextDueAt = "2026-03-05", active = True, dueInDays = -5, status = "overdue" }
                              , { id = "t2", title = "Reapertar", everyDays = 180, nextDueAt = "2026-06-30", active = False, dueInDays = 112, status = "upcoming" }
                              ]
                            , [ { id = "l1", doneAt = "2026-03-10", what = "Limpar os painéis", notes = "", cost = Just 120 }
                              , { id = "l2", doneAt = "2026-02-01", what = "Troca do disjuntor", notes = "40 A", cost = Nothing }
                              ]
                            )
                        )
        , test "when a task is due, in Portuguese: overdue, overdue by a day, today, in a day, in days" <|
            \_ ->
                List.map (H.dueText (I18n.tv (texts PtBR))) [ -5, -1, 0, 1, 12 ]
                    |> Expect.equal [ "venceu há 5 dias", "venceu há 1 dia", "vence hoje", "em 1 dia", "em 12 dias" ]
        , test "when a task is due, in English" <|
            \_ ->
                List.map (H.dueText (I18n.tv (texts En))) [ -5, -1, 0, 1, 12 ]
                    |> Expect.equal [ "5 days overdue", "1 day overdue", "due today", "in 1 day", "in 12 days" ]
        , test "how often a task repeats: every 90 days, every day" <|
            \_ ->
                [ H.everyText (I18n.tv (texts PtBR)) 90, H.everyText (I18n.tv (texts PtBR)) 1, H.everyText (I18n.tv (texts En)) 90, H.everyText (I18n.tv (texts En)) 1 ]
                    |> Expect.equal [ "a cada 90 dias", "todo dia", "every 90 days", "every day" ]
        , test "task colour: overdue is bad, today warns, upcoming is ok" <|
            \_ -> List.map H.duePillClass [ "overdue", "today", "upcoming" ] |> Expect.equal [ "is-bad", "is-warn", "is-ok" ]
        , test "a history row: the day as day/month/year and the cost in reais" <|
            \_ ->
                ( [ H.dayMonthYear "2026-03-10", H.dayMonthYear "2025-12-01", H.dayMonthYear "ontem" ], H.reais 120 )
                    |> Expect.equal ( [ "10/03/2026", "01/12/2025", "ontem" ], "R$ 120,00" )
        , test "a suggestion fills the title in the screen's language and the days, and is remembered when the title is edited" <|
            \_ ->
                [ H.applyTemplate True panelClean { emptyTask | next = "2026-04-01" }
                , H.applyTemplate False panelClean H.emptyTaskForm
                , H.applyTemplate True panelClean H.emptyTaskForm |> (\f -> { f | title = "Lavar os painéis" })
                ]
                    |> Expect.equal
                        [ { title = "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)", every = "90", next = "2026-04-01", templateId = Just "panel-clean" }
                        , { title = "Clean the panels (water and a soft cloth, early morning or late afternoon)", every = "90", next = "", templateId = Just "panel-clean" }
                        , { title = "Lavar os painéis", every = "90", next = "", templateId = Just "panel-clean" }
                        ]
        , test "a new task is sent for the item; an empty next date is null" <|
            \_ ->
                [ H.encodeTask "it1" (H.applyTemplate True { panelClean | titlePt = "Limpar os painéis" } H.emptyTaskForm)
                , H.encodeTask "it1" { title = "Trocar o filtro", every = "30", next = "2026-04-01", templateId = Nothing }
                , H.encodeTask "it1" { title = "", every = "", next = "", templateId = Nothing }
                , H.encodeTask "it1" { title = "x", every = "muitos", next = "", templateId = Nothing }
                ]
                    |> List.map (E.encode 0)
                    |> Expect.equal
                        [ "{\"itemId\":\"it1\",\"title\":\"Limpar os painéis\",\"everyDays\":90,\"nextDueAt\":null,\"templateId\":\"panel-clean\"}"
                        , "{\"itemId\":\"it1\",\"title\":\"Trocar o filtro\",\"everyDays\":30,\"nextDueAt\":\"2026-04-01\",\"templateId\":null}"
                        , "{\"itemId\":\"it1\",\"title\":\"\",\"everyDays\":null,\"nextDueAt\":null,\"templateId\":null}"
                        , "{\"itemId\":\"it1\",\"title\":\"x\",\"everyDays\":\"muitos\",\"nextDueAt\":null,\"templateId\":null}"
                        ]
        , test "done and a maintenance on its own are sent with the day, the notes and the cost as a number or null" <|
            \_ ->
                [ H.encodeDone { date = "2026-03-10", notes = "com água", cost = "120" }
                , H.encodeDone { date = "", notes = "", cost = "" }
                , H.encodeLog "it1" { date = "2026-03-10", what = "Troca do disjuntor", notes = "40 A", cost = "85.5" }
                , H.encodeLog "it1" { date = "2026-03-10", what = "", notes = "", cost = "" }
                ]
                    |> List.map (E.encode 0)
                    |> Expect.equal
                        [ "{\"doneAt\":\"2026-03-10\",\"notes\":\"com água\",\"cost\":120}"
                        , "{\"doneAt\":null,\"notes\":\"\",\"cost\":null}"
                        , "{\"itemId\":\"it1\",\"doneAt\":\"2026-03-10\",\"what\":\"Troca do disjuntor\",\"notes\":\"40 A\",\"cost\":85.5}"
                        , "{\"itemId\":\"it1\",\"doneAt\":\"2026-03-10\",\"what\":\"\",\"notes\":\"\",\"cost\":null}"
                        ]
        , test "the suggestions of a category are read" <|
            \_ ->
                D.decodeString H.templatesDecoder "[{\"id\":\"panel-clean\",\"categories\":[\"panel\"],\"everyDays\":90,\"titleEn\":\"Clean the panels (water and a soft cloth, early morning or late afternoon)\",\"titlePt\":\"Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)\"}]"
                    |> Expect.equal (Ok [ panelClean ])
        , test "the receipt answer is read: null is what the file does not say" <|
            \_ ->
                D.decodeString H.foundDecoder "{\"purchasedAt\":\"2025-03-10\",\"store\":\"Loja Solar Exemplo\",\"price\":4890.0,\"warrantyMonths\":24,\"warrantyUntil\":null}"
                    |> Expect.equal (Ok { purchasedAt = Just "2025-03-10", store = Just "Loja Solar Exemplo", price = Just 4890, warrantyMonths = Just 24, warrantyUntil = Nothing })
        ]


emptyTyped : H.Form
emptyTyped =
    H.emptyForm


emptyTask : H.TaskForm
emptyTask =
    H.emptyTaskForm
