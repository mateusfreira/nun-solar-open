module OffGridSimTest exposing (suite)

import Expect
import Pages.OffGrid.Catalog as Catalog
import Pages.OffGrid.Sim as Sim
import Test exposing (Test, describe, test)


cfg : Sim.Config
cfg =
    { lossPct = 0, dayShare = 0.5, tariff = 1, gridMinKwh = 0, keepGrid = True, creditSurplus = False, extrasPct = 0 }


panel : Sim.Panel
panel =
    { watts = 1000, price = 1000, areaM2 = 2.5 }


battery : Sim.Battery
battery =
    { kwh = 10, usablePct = 100, price = 5000, maxDischargeKw = 5 }


{-| A 30-day month using 300 kWh: 10 kWh a day, half of it after sunset.
-}
bills : List Sim.Bill
bills =
    [ { month = "2025-06", kwh = 300, paid = Nothing } ]


sunny : Float -> List Sim.Day
sunny sun =
    List.range 1 30 |> List.map (\d -> { date = "2025-06-" ++ String.padLeft 2 '0' (String.fromInt d), sunKwhM2 = sun })


{-| 27 sunny days, then 3 days with no sun at all.
-}
cloudyEnd : List Sim.Day
cloudyEnd =
    List.range 1 30
        |> List.map
            (\d ->
                { date = "2025-06-" ++ String.padLeft 2 '0' (String.fromInt d)
                , sunKwhM2 =
                    if d > 27 then
                        0

                    else
                        5
                }
            )


run : Sim.Config -> List Sim.Day -> Int -> Int -> Sim.Result
run c weather p b =
    Sim.simulate c panel battery bills weather { panels = p, batteries = b }


near : Float -> Float -> Expect.Expectation
near want got =
    Expect.within (Expect.Absolute 0.01) want got


suite : Test
suite =
    describe "Off-grid Start maths"
        [ describe "days"
            [ test "month lengths, leap years included" <|
                \_ -> List.map Sim.daysInMonth [ "2024-02", "2025-02", "2025-04", "2025-12", "1900-02", "2000-02" ] |> Expect.equal [ 29, 28, 30, 31, 28, 29 ]
            , test "a month without weather gets average days" <|
                \_ ->
                    run cfg [] 0 0 |> .days |> Expect.equal 30
            ]
        , describe "simulation"
            [ test "no panels: everything comes from the grid and the bill stays" <|
                \_ ->
                    let
                        r =
                            run cfg (sunny 5) 0 0
                    in
                    ( r.offGridPct, r.gridKwh, r.billAfter ) |> Expect.equal ( 0, 300, 300 )
            , test "panels without batteries cover only the daytime half" <|
                \_ ->
                    -- 2 kWp × 5 h = 10 kWh a day; 5 kWh used by day, 5 wasted
                    let
                        r =
                            run cfg (sunny 5) 2 0
                    in
                    ( r.offGridPct, r.gridFreeDays ) |> Expect.equal ( 50, 0 )
            , test "losses lower the production" <|
                \_ ->
                    run { cfg | lossPct = 20 } (sunny 5) 1 0 |> .solarKwh |> near 120
            , test "panels and a battery carry the night on sunny days" <|
                \_ ->
                    -- 2.2 kWp: 11 kWh, 5 by day, 6 × 0.9 = 5.4 stored ≥ 5 for the night
                    let
                        r =
                            Sim.simulate cfg { panel | watts = 1100 } battery bills (sunny 5) { panels = 2, batteries = 1 }
                    in
                    ( r.offGridPct, r.gridFreeDays ) |> Expect.equal ( 100, 30 )
            , test "three days without sun: the battery starts them after a night, so it takes four, not three" <|
                \_ ->
                    let
                        bigPanels =
                            { panel | watts = 3000 }

                        small =
                            Sim.simulate cfg bigPanels battery bills cloudyEnd { panels = 2, batteries = 1 }

                        three =
                            Sim.simulate cfg bigPanels battery bills cloudyEnd { panels = 2, batteries = 3 }

                        four =
                            Sim.simulate cfg bigPanels battery bills cloudyEnd { panels = 2, batteries = 4 }
                    in
                    ( small.offGridPct < 100, three.offGridPct < 100, four.offGridPct ) |> Expect.equal ( True, True, 100 )
            ]
        , describe "bills"
            [ test "the grid minimum is always paid while the grid is kept" <|
                \_ ->
                    run { cfg | gridMinKwh = 50 } (sunny 5) 2 3 |> .billAfter |> near 50
            , test "cancelling the grid makes the bill zero" <|
                \_ ->
                    run { cfg | gridMinKwh = 50, keepGrid = False } (sunny 5) 2 3 |> .billAfter |> near 0
            , test "the bill before uses the amount paid when known" <|
                \_ ->
                    Sim.simulate cfg panel battery [ { month = "2025-06", kwh = 300, paid = Just 420 } ] (sunny 5) { panels = 0, batteries = 0 }
                        |> .billBefore
                        |> near 420
            , test "net metering: extra solar pays for night grid kWh down to the minimum" <|
                \_ ->
                    -- 2 kWp, no battery: 5 kWh/day wasted becomes 150 kWh of credits
                    let
                        lost =
                            run { cfg | gridMinKwh = 30 } (sunny 5) 2 0

                        credited =
                            run { cfg | gridMinKwh = 30, creditSurplus = True } (sunny 5) 2 0
                    in
                    ( lost.billAfter, credited.billAfter, credited.offGridPct ) |> Expect.equal ( 150, 30, 50 )
            , test "savings per year scale the months to twelve" <|
                \_ ->
                    run cfg (sunny 5) 2 0 |> .savingsPerYear |> near (150 * 12)
            , test "tariff from bills with an amount paid" <|
                \_ ->
                    Sim.tariffFromBills [ { month = "a", kwh = 100, paid = Just 90 }, { month = "b", kwh = 100, paid = Just 110 }, { month = "c", kwh = 500, paid = Nothing } ]
                        |> Expect.equal (Just 1)
            ]
        , describe "peak"
            [ test "base + every AC + the two largest other loads; surge from the worst motor" <|
                \_ ->
                    let
                        apps =
                            [ { kind = "shower", count = 1, watts = 7000, surgeFactor = 1, isAc = False }
                            , { kind = "ac", count = 2, watts = 1200, surgeFactor = 3, isAc = True }
                            , { kind = "oven", count = 1, watts = 2500, surgeFactor = 1, isAc = False }
                            , { kind = "airfryer", count = 1, watts = 1500, surgeFactor = 1, isAc = False }
                            ]
                    in
                    Sim.estimatePeak 500 apps Nothing |> Expect.equal { watts = 500 + 2400 + 7000 + 2500, surgeWatts = 12400 + 2400 }
            , test "a measured peak replaces the estimate" <|
                \_ ->
                    Sim.estimatePeak 500 [ { kind = "pump", count = 1, watts = 1000, surgeFactor = 3, isAc = False } ] (Just 6000)
                        |> Expect.equal { watts = 6000, surgeWatts = 8000 }
            , test "the cheapest inverter with 25 % to spare that starts the motors; too big a peak: the biggest in parallel" <|
                \_ ->
                    let
                        invs =
                            [ { name = "3k", kw = 3, surgeKw = 6, price = 3000 }
                            , { name = "6k", kw = 6, surgeKw = 12, price = 6000 }
                            , { name = "12k", kw = 12, surgeKw = 24, price = 12000 }
                            ]
                    in
                    ( Sim.pickInverter { watts = 4000, surgeWatts = 7000 } invs |> Maybe.map .name
                    , Sim.pickInverter { watts = 20000, surgeWatts = 20000 } invs |> Maybe.map (\i -> ( i.name, i.price ))
                    , Sim.pickInverter { watts = 4000, surgeWatts = 4000 } []
                    )
                        |> Expect.equal ( Just "6k", Just ( "3 × 12k", 36000 ), Nothing )
            , test "batteries must deliver the peak" <|
                \_ ->
                    ( Sim.batteryPowerOk { watts = 8000, surgeWatts = 8000 } battery 1, Sim.batteryPowerOk { watts = 8000, surgeWatts = 8000 } battery 2 )
                        |> Expect.equal ( False, True )
            ]
        , describe "sizing"
            [ test "batteries for one night and for three days" <|
                \_ -> Sim.batteriesFor cfg battery bills |> Expect.equal { night = 1, days3 = 3 }
            , test "panels to cover the yearly use" <|
                \_ -> Sim.panelsToCover cfg panel bills (sunny 5) |> Expect.equal 2
            , test "roof space" <|
                \_ -> Sim.roofUsed panel 4 |> near 10
            , test "cost adds the inverter and extras; nothing bought costs nothing" <|
                \_ ->
                    let
                        inv =
                            Just { name = "x", kw = 5, surgeKw = 10, price = 2000 }
                    in
                    ( Sim.cost { cfg | extrasPct = 10 } panel battery inv { panels = 2, batteries = 1 }
                    , Sim.cost cfg panel battery inv { panels = 0, batteries = 0 }
                    )
                        |> Expect.equal ( (2000 + 5000 + 2000) * 1.1, 0 )
            ]
        , describe "journey"
            [ test "the cheapest set for each milestone, and what the budget buys" <|
                \_ ->
                    let
                        all =
                            Sim.combos cfg { panel | watts = 1100 } battery [] { watts = 3000, surgeWatts = 3000 } bills (sunny 5) { maxPanels = 4, maxBatteries = 2, minPanels = 0, minBatteries = 0, batteryStep = 1 }

                        steps =
                            Sim.journey [ 50, 100 ] all |> List.map (.combo >> Maybe.map (\c -> ( c.panels, c.batteries )))
                    in
                    ( steps, Sim.withinBudget 2500 all |> Maybe.map (\c -> ( c.panels, c.batteries )) )
                        |> Expect.equal ( [ Just ( 1, 0 ), Just ( 2, 1 ) ], Just ( 1, 0 ) )
            , test "below 100 % the inverter fits the panels; 100 % pays for one that carries the peak" <|
                \_ ->
                    let
                        invs =
                            [ { name = "3k", kw = 3, surgeKw = 6, price = 3000 }, { name = "12k", kw = 12, surgeKw = 24, price = 12000 } ]

                        all =
                            Sim.combos cfg { panel | watts = 1100 } battery invs { watts = 8000, surgeWatts = 8000 } bills (sunny 5) { maxPanels = 4, maxBatteries = 2, minPanels = 0, minBatteries = 0, batteryStep = 1 }
                    in
                    Sim.journey [ 50, 100 ] all
                        |> List.map (.combo >> Maybe.map (\c -> ( Maybe.map .name c.inverter, c.cost )))
                        |> Expect.equal [ Just ( Just "3k", 1100 * 0 + 1000 + 3000 ), Just ( Just "12k", 2000 + 10000 + 12000 ) ]
            , test "100 % needs batteries that deliver the peak, in the journey and in the budget" <|
                \_ ->
                    let
                        all =
                            Sim.combos cfg { panel | watts = 1100 } battery [] { watts = 8000, surgeWatts = 8000 } bills (sunny 5) { maxPanels = 4, maxBatteries = 2, minPanels = 0, minBatteries = 0, batteryStep = 1 }
                    in
                    ( Sim.journey [ 100 ] all |> List.map (.combo >> Maybe.map .batteries)
                    , Sim.withinBudget 100000 all |> Maybe.map (\c -> ( c.batteries, Sim.effectivePct c ))
                    , Sim.withinBudget 8000 all |> Maybe.map Sim.effectivePct
                    )
                        |> Expect.equal ( [ Just 2 ], Just ( 2, 100 ), Just 99 )
            ]
        , describe "battery inverters need batteries"
            [ test "every catalog inverter (off-grid and hybrid) runs from a battery bank" <|
                \_ ->
                    Catalog.inverters
                        |> List.all (\i -> List.member i.kind [ "offgrid", "hybrid" ] && i.batteryVolts > 0)
                        |> Expect.equal True
            , test "a battery inverter needs one string; 12 V batteries go 4 by 4 on 48 V, 2 by 2 on 24 V" <|
                \_ ->
                    ( List.map (\( iv, bv ) -> Sim.batteryRule { needsBattery = True, inverterVolts = iv, batteryVolts = bv }) [ ( 48, 48 ), ( 48, 12 ), ( 24, 12 ), ( 48, 24 ), ( 24, 48 ), ( 0, 12 ) ]
                    , Sim.batteryRule { needsBattery = False, inverterVolts = 48, batteryVolts = 48 }
                    )
                        |> Expect.equal
                            ( [ { min = 1, step = 1 }, { min = 4, step = 4 }, { min = 2, step = 2 }, { min = 2, step = 2 }, { min = 1, step = 1 }, { min = 1, step = 1 } ]
                            , { min = 0, step = 1 }
                            )
            , test "no combination, milestone or budget pick has 0 batteries or 0 panels" <|
                \_ ->
                    let
                        all =
                            Sim.combos cfg { panel | watts = 1100 } battery [] { watts = 3000, surgeWatts = 3000 } bills (sunny 5) { maxPanels = 4, maxBatteries = 2, minPanels = 1, minBatteries = 1, batteryStep = 1 }

                        picks =
                            (Sim.journey [ 25, 50, 75, 90, 100 ] all |> List.filterMap .combo)
                                ++ List.filterMap identity [ Sim.withinBudget 2500 all, Sim.withinBudget 9000 all, Sim.withinBudget 1.0e6 all ]
                    in
                    { allHaveBoth = List.all (\c -> c.batteries >= 1 && c.panels >= 1) all
                    , count = List.length all
                    , picksHaveBoth = List.all (\c -> c.batteries >= 1 && c.panels >= 1) picks && not (List.isEmpty picks)
                    , panelOnly = Sim.withinBudget 2500 all
                    }
                        |> Expect.equal { allHaveBoth = True, count = 8, picksHaveBoth = True, panelOnly = Nothing }
            , test "batteries in whole strings: 12 V on 48 V tries 4 and 8, never 1–3" <|
                \_ ->
                    let
                        rule =
                            Sim.batteryRule { needsBattery = True, inverterVolts = 48, batteryVolts = 12 }
                    in
                    Sim.combos cfg panel battery [] { watts = 3000, surgeWatts = 3000 } bills (sunny 5) { maxPanels = 1, maxBatteries = 9, minPanels = 1, minBatteries = rule.min, batteryStep = rule.step }
                        |> List.map .batteries
                        |> Expect.equal [ 4, 8 ]
            ]
        , describe "warranty"
            [ test "every catalog item states its warranty in years (0 = not stated, never negative)" <|
                \_ ->
                    (List.map .warrantyYears Catalog.panels
                        ++ List.map .perfWarrantyYears Catalog.panels
                        ++ List.map .warrantyYears Catalog.batteries
                        ++ List.map .warrantyYears Catalog.inverters
                        ++ List.map .warrantyYears Catalog.powerStations
                        ++ List.map .warrantyYears Catalog.stationPacks
                    )
                        |> List.all (\y -> y >= 0 && y <= 40)
                        |> Expect.equal True
            , test "cost per year of warranty: a longer warranty wins at a similar price; unknown or under a year counts as 1" <|
                \_ ->
                    ( Catalog.warrantyRank 6000 10 < Catalog.warrantyRank 5900 5
                    , Catalog.warrantyRank 2000 0 == Catalog.warrantyRank 2000 0.25
                    , Catalog.warrantyRank 2000 0 == 2000
                    )
                        |> Expect.equal ( True, True, True )
            ]
        , describe "start small"
            [ test "the 24 V kit: within 1.5 × the cheapest 24 V inverter / battery, a stated warranty first, then the lowest price per year of it" <|
                \_ ->
                    Catalog.smallKit
                        |> Maybe.map (\( i, b ) -> ( i.id, b.id, ( i.batteryVolts, b.volts ) ))
                        |> Expect.equal (Just ( "must-pv29-3024", "moura-24-100", ( 24, 24 ) ))
            , test "a warranty not stated in the listing ranks after any stated one, even a cheaper item" <|
                \_ ->
                    ( Catalog.rankKey 1000 0 > Catalog.rankKey 5000 0.25
                    , Catalog.rankKey 1000 2 < Catalog.rankKey 1000 0
                    , Catalog.rankKey 1000 5 < Catalog.rankKey 3000 5
                    )
                        |> Expect.equal ( True, True, True )
            , test "the 24 V inverters are in the catalog, 1 unit each (parallel not verified)" <|
                \_ ->
                    [ "felicity-4024", "srne-2430" ]
                        |> List.filterMap Catalog.inverterById
                        |> List.map (\i -> ( i.kw, i.parallelMax, i.url ))
                        |> Expect.equal [ ( 4, 1, "https://meli.la/12TxK7t" ), ( 3.3, 1, "https://meli.la/1EVLhjR" ) ]
            , test "a kit with no budget: one battery, the panels that get the most out of it" <|
                \_ ->
                    let
                        all =
                            Sim.combos cfg panel battery [] { watts = 3000, surgeWatts = 3000 } bills (sunny 5) { maxPanels = 3, maxBatteries = 2, minPanels = 1, minBatteries = 1, batteryStep = 1 }
                    in
                    ( Sim.bestWithin Nothing all |> Maybe.map (\c -> ( c.panels, c.batteries ))
                    , Sim.bestWithin (Just 7000) all |> Maybe.map (\c -> ( c.panels, c.batteries ))
                    )
                        -- no budget: 3 panels fill the battery for the night (100 %); 7,000 buys 2 panels and the battery
                        |> Expect.equal ( Just ( 3, 1 ), Just ( 2, 1 ) )
            ]
        , describe "power stations"
            [ test "panels are capped at the solar input, at least one (clipped)" <|
                \_ ->
                    ( List.map (\( s, w ) -> Sim.stationPanels s w) [ ( 500, 600 ), ( 1200, 600 ), ( 1600, 575 ), ( 2600, 615 ), ( 0, 600 ) ]
                    , (Sim.stationPanel 500 { watts = 600, price = 687, areaM2 = 2.6 }).watts
                    , (Sim.stationPanel 1200 { watts = 600, price = 687, areaM2 = 2.6 }).watts
                    )
                        |> Expect.equal ( [ 1, 2, 2, 4, 0 ], 500, 600 )
            , test "the catalog: EcoFlow, Bluetti and Inohouse, meli.la or store links, solar input and AC output" <|
                \_ ->
                    ( Catalog.powerStations |> List.map .brand |> List.foldr (\b acc -> if List.member b acc then acc else b :: acc) []
                    , Catalog.powerStations |> List.all (\st -> (if st.store == "Mercado Livre" then String.startsWith "https://meli.la/" st.url else st.store == "Inohouse" && String.startsWith "https://lojainohouse.com.br/" st.url) && st.kwh > 0 && st.acW > 0 && st.surgeW >= st.acW && st.solarW > 0 && st.price > 0)
                    , Catalog.stationById "ecoflow-deltapro" |> Maybe.map (\st -> ( st.kwh, st.acW, st.solarW ))
                    )
                        |> Expect.equal ( [ "EcoFlow", "Bluetti", "Inohouse" ], True, Just ( 3.6, 3600, 1600 ) )
            , test "a station is the battery and the inverter: one unit, its price, its capped panels" <|
                \_ ->
                    let
                        st =
                            { kwh = 2, usablePct = 100, price = 10000, maxDischargeKw = 2 }

                        free =
                            [ { name = "—", kw = 1.0e6, surgeKw = 1.0e6, price = 0 } ]

                        cap =
                            Sim.stationPanels 1200 600

                        all =
                            Sim.combos cfg (Sim.stationPanel 1200 { watts = 600, price = 700, areaM2 = 2.6 }) st free { watts = 1500, surgeWatts = 1500 } bills (sunny 5) { maxPanels = cap, maxBatteries = 1, minPanels = 1, minBatteries = 1, batteryStep = 1 }
                    in
                    all
                        |> List.map (\c -> ( c.panels, c.batteries, c.cost ))
                        |> Expect.equal [ ( 1, 1, 10700 ), ( 2, 1, 11400 ) ]
            ]
        ]
