module Pages.OffGrid.Sim exposing
    ( Appliance
    , arrayInverter
    , Battery
    , Bill
    , Combo
    , Config
    , Day
    , Inverter
    , Limits
    , MonthResult
    , Panel
    , Peak
    , Result
    , Step
    , batteriesFor
    , batteryPowerOk
    , batteryRule
    , bestWithin
    , stationPanel
    , stationPanels
    , combos
    , cost
    , daysInMonth
    , effectivePct
    , defaultSunKwhM2
    , estimatePeak
    , journey
    , monthDays
    , panelsToCover
    , pickInverter
    , roofUsed
    , simulate
    , tariffFromBills
    , withinBudget
    )

{-| Off-grid Start maths: day-by-day energy over the months of the bills,
with the real weather of those days. No I/O; the page and the tests call it.

Energy is kWh, power is W (appliances, peak) or kW (inverters, battery power).

-}

import Dict exposing (Dict)


type alias Bill =
    { month : String -- "YYYY-MM"
    , kwh : Float
    , paid : Maybe Float
    }


{-| One historical day: solar radiation on the ground, kWh/m² (= peak sun hours).
-}
type alias Day =
    { date : String -- "YYYY-MM-DD"
    , sunKwhM2 : Float
    }


type alias Panel =
    { watts : Float, price : Float, areaM2 : Float }


type alias Battery =
    { kwh : Float, usablePct : Float, price : Float, maxDischargeKw : Float }


type alias Inverter =
    { name : String, kw : Float, surgeKw : Float, price : Float }


type alias Appliance =
    { kind : String, count : Int, watts : Float, surgeFactor : Float, isAc : Bool }


type alias Config =
    { lossPct : Float -- 0..100
    , dayShare : Float -- 0..1, the part of each day's use while the sun is up
    , tariff : Float -- money per kWh
    , gridMinKwh : Float -- the grid minimum charged every month
    , keepGrid : Bool
    , creditSurplus : Bool -- net metering: extra solar becomes credits
    , extrasPct : Float -- installation, cables, structure
    }


type alias MonthResult =
    { month : String
    , useKwh : Float
    , solarKwh : Float
    , gridKwh : Float
    , extraKwh : Float -- solar that had nowhere to go
    , billBefore : Float
    , billAfter : Float
    , gridFreeDays : Int
    , days : Int
    }


type alias Result =
    { months : List MonthResult
    , useKwh : Float
    , solarKwh : Float
    , gridKwh : Float
    , offGridPct : Float -- 0..100: the share of use not taken from the grid
    , gridFreeDays : Int
    , days : Int
    , billBefore : Float
    , billAfter : Float
    , savingsPerYear : Float
    }


{-| Brazil's yearly average, used for a month with no weather yet.
-}
defaultSunKwhM2 : Float
defaultSunKwhM2 =
    4.5


roundTrip : Float
roundTrip =
    0.9


isLeap : Int -> Bool
isLeap y =
    (modBy 4 y == 0 && modBy 100 y /= 0) || modBy 400 y == 0


daysInMonth : String -> Int
daysInMonth month =
    case String.split "-" month |> List.map String.toInt of
        [ Just y, Just m ] ->
            if m == 2 then
                if isLeap y then
                    29

                else
                    28

            else if List.member m [ 4, 6, 9, 11 ] then
                30

            else
                31

        _ ->
            30


{-| The days of a month: the weather we have, or average days when we have none.
-}
monthDays : Dict String (List Day) -> String -> List Day
monthDays byMonth month =
    case Dict.get month byMonth of
        Just ((_ :: _) as ds) ->
            ds

        _ ->
            List.range 1 (daysInMonth month)
                |> List.map (\d -> { date = month ++ "-" ++ String.padLeft 2 '0' (String.fromInt d), sunKwhM2 = defaultSunKwhM2 })


groupByMonth : List Day -> Dict String (List Day)
groupByMonth days =
    List.foldr (\d acc -> Dict.update (String.left 7 d.date) (\m -> Just (d :: Maybe.withDefault [] m)) acc) Dict.empty days


billBeforeFor : Config -> Bill -> Float
billBeforeFor cfg b =
    case b.paid of
        Just p ->
            p

        Nothing ->
            (if cfg.keepGrid then
                max b.kwh cfg.gridMinKwh

             else
                b.kwh
            )
                * cfg.tariff


type alias DayState =
    { soc : Float, use : Float, solar : Float, grid : Float, extra : Float, free : Int }


{-| Simulate `panels` panels and `batteries` batteries over the bills' months.
-}
simulate : Config -> Panel -> Battery -> List Bill -> List Day -> { panels : Int, batteries : Int } -> Result
simulate cfg panel battery bills weather setup =
    let
        byMonth =
            groupByMonth weather

        kwp =
            toFloat setup.panels * panel.watts / 1000

        derate =
            1 - clamp 0 95 cfg.lossPct / 100

        cap =
            toFloat setup.batteries * battery.kwh * clamp 0 100 battery.usablePct / 100

        share =
            clamp 0 1 cfg.dayShare

        sorted =
            List.sortBy .month bills

        step perDay d st =
            let
                dayUse =
                    perDay * share

                nightUse =
                    perDay - dayUse

                prod =
                    kwp * d.sunKwhM2 * derate

                direct =
                    min prod dayUse

                surplus =
                    prod - direct

                charge =
                    min (surplus * roundTrip) (cap - st.soc) |> max 0

                soc1 =
                    st.soc + charge

                -- the battery covers what the sun did not: a cloudy day, then the night
                need =
                    (dayUse - direct) + nightUse

                fromBatt =
                    min need soc1

                fromGrid =
                    need - fromBatt
            in
            { soc = soc1 - fromBatt
            , use = st.use + perDay
            , solar = st.solar + prod
            , grid = st.grid + fromGrid
            , extra = st.extra + (surplus - charge / roundTrip)
            , free =
                st.free
                    + (if fromGrid < 0.01 then
                        1

                       else
                        0
                      )
            }

        -- months in order; the battery charge and the credit bank carry over
        go bs soc credits acc =
            case bs of
                [] ->
                    List.reverse acc

                b :: rest ->
                    let
                        ds =
                            monthDays byMonth b.month

                        n =
                            List.length ds

                        perDay =
                            b.kwh / toFloat (max 1 n)

                        st =
                            List.foldl (step perDay) { soc = soc, use = 0, solar = 0, grid = 0, extra = 0, free = 0 } ds

                        floorKwh =
                            if cfg.keepGrid then
                                cfg.gridMinKwh

                            else
                                0

                        bank =
                            if cfg.creditSurplus then
                                credits + st.extra

                            else
                                0

                        -- credits pay for grid kWh above the minimum
                        used =
                            min bank (max 0 (st.grid - floorKwh))

                        billed =
                            if cfg.keepGrid then
                                max (st.grid - used) cfg.gridMinKwh

                            else
                                0

                        m =
                            { month = b.month
                            , useKwh = st.use
                            , solarKwh = st.solar
                            , gridKwh = st.grid
                            , extraKwh = st.extra
                            , billBefore = billBeforeFor cfg b
                            , billAfter = billed * cfg.tariff
                            , gridFreeDays = st.free
                            , days = n
                            }
                    in
                    go rest st.soc (bank - used) (m :: acc)

        months =
            go sorted (cap / 2) 0 []

        total f =
            List.map f months |> List.sum

        use =
            total .useKwh

        grid =
            total .gridKwh

        before =
            total .billBefore

        after =
            total .billAfter

        nMonths =
            List.length months
    in
    { months = months
    , useKwh = use
    , solarKwh = total .solarKwh
    , gridKwh = grid
    , offGridPct =
        if use <= 0 then
            0

        else
            clamp 0 100 (100 * (1 - grid / use))
    , gridFreeDays = List.map .gridFreeDays months |> List.sum
    , days = List.map .days months |> List.sum
    , billBefore = before
    , billAfter = after
    , savingsPerYear =
        if nMonths == 0 then
            0

        else
            (before - after) * 12 / toFloat nMonths
    }


{-| The price per kWh the bills show (only bills with an amount paid count).
-}
tariffFromBills : List Bill -> Maybe Float
tariffFromBills bills =
    let
        paid =
            List.filterMap (\b -> b.paid |> Maybe.map (\p -> ( p, b.kwh ))) bills

        money =
            List.map Tuple.first paid |> List.sum

        kwh =
            List.map Tuple.second paid |> List.sum
    in
    if kwh > 0 && money > 0 then
        Just (money / kwh)

    else
        Nothing



-- PEAK


type alias Peak =
    { watts : Float -- what can run at once
    , surgeWatts : Float -- for a few seconds, when a motor or compressor starts
    }


{-| The house's base load, every AC (they run together on hot days) and the two
largest other loads at the same time. A measured peak replaces the estimate.
-}
estimatePeak : Float -> List Appliance -> Maybe Float -> Peak
estimatePeak baseW appliances measured =
    let
        active =
            List.filter (\a -> a.count > 0 && a.watts > 0) appliances

        acs =
            List.filter .isAc active |> List.map (\a -> a.watts * toFloat a.count) |> List.sum

        others =
            List.filter (not << .isAc) active
                |> List.concatMap (\a -> List.repeat a.count a.watts)
                |> List.sort
                |> List.reverse
                |> List.take 2
                |> List.sum

        kick =
            active |> List.map (\a -> a.watts * (max 1 a.surgeFactor - 1)) |> List.maximum |> Maybe.withDefault 0

        estimated =
            baseW + acs + others
    in
    case measured of
        Just w ->
            if w > 0 then
                { watts = w, surgeWatts = w + kick }

            else
                { watts = estimated, surgeWatts = estimated + kick }

        Nothing ->
            { watts = estimated, surgeWatts = estimated + kick }


{-| The cheapest inverter that carries the peak with 25 % to spare and starts the
biggest motor. When none is big enough alone, the biggest one in parallel.
-}
pickInverter : Peak -> List Inverter -> Maybe Inverter
pickInverter peak inverters =
    case
        inverters
            |> List.filter (\i -> i.kw * 1000 >= peak.watts * 1.25 && i.surgeKw * 1000 >= peak.surgeWatts)
            |> List.sortBy .price
            |> List.head
    of
        Just one ->
            Just one

        Nothing ->
            inverters
                |> List.filter (\i -> i.kw > 0 && i.surgeKw > 0)
                |> List.sortBy .kw
                |> List.reverse
                |> List.head
                |> Maybe.map
                    (\big ->
                        let
                            n =
                                max (ceiling (peak.watts * 1.25 / (big.kw * 1000) - 1.0e-9)) (ceiling (peak.surgeWatts / (big.surgeKw * 1000) - 1.0e-9))
                                    |> max 2
                        in
                        { name = String.fromInt n ++ " × " ++ big.name, kw = big.kw * toFloat n, surgeKw = big.surgeKw * toFloat n, price = big.price * toFloat n }
                    )


{-| Can the batteries deliver the peak on their own (at night, off the grid)?
-}
batteryPowerOk : Peak -> Battery -> Int -> Bool
batteryPowerOk peak battery n =
    toFloat n * battery.maxDischargeKw * 1000 >= peak.watts



-- SIZING HELPERS


avgDailyKwh : List Bill -> Float
avgDailyKwh bills =
    let
        days =
            List.map (.month >> daysInMonth) bills |> List.sum
    in
    if days == 0 then
        0

    else
        (List.map .kwh bills |> List.sum) / toFloat days


{-| Batteries for one night, and for `days` full days without sun.
-}
batteriesFor : Config -> Battery -> List Bill -> { night : Int, days3 : Int }
batteriesFor cfg battery bills =
    let
        usable =
            battery.kwh * battery.usablePct / 100

        daily =
            avgDailyKwh bills

        need kwh =
            if usable <= 0 then
                0

            else
                ceiling (kwh / usable - 1.0e-9)
    in
    { night = need (daily * (1 - cfg.dayShare)), days3 = need (daily * 3) }


{-| Panels whose yearly production equals the yearly use (ignores timing).
-}
panelsToCover : Config -> Panel -> List Bill -> List Day -> Int
panelsToCover cfg panel bills weather =
    let
        byMonth =
            groupByMonth weather

        perPanel =
            bills
                |> List.map (\b -> monthDays byMonth b.month |> List.map .sunKwhM2 |> List.sum)
                |> List.sum
                |> (*) (panel.watts / 1000 * (1 - cfg.lossPct / 100))

        use =
            List.map .kwh bills |> List.sum
    in
    if perPanel <= 0 then
        0

    else
        ceiling (use / perPanel - 1.0e-9)


roofUsed : Panel -> Int -> Float
roofUsed panel n =
    toFloat n * panel.areaM2


cost : Config -> Panel -> Battery -> Maybe Inverter -> { panels : Int, batteries : Int } -> Float
cost cfg panel battery inverter setup =
    let
        gear =
            toFloat setup.panels * panel.price + toFloat setup.batteries * battery.price

        inv =
            if setup.panels + setup.batteries > 0 then
                inverter |> Maybe.map .price |> Maybe.withDefault 0

            else
                0
    in
    (gear + inv) * (1 + cfg.extrasPct / 100)



-- JOURNEY


type alias Combo =
    { panels : Int
    , batteries : Int
    , offGridPct : Float
    , cost : Float -- with the inverter this step needs (see `combos`)
    , costFull : Float -- with an inverter that carries the whole peak
    , inverter : Maybe Inverter
    , inverterFull : Maybe Inverter
    , savingsPerYear : Float
    , billAfter : Float
    , powerOk : Bool
    }


{-| The inverter for the panels and batteries alone: with the grid kept, a hybrid
inverter passes the grid through, so the house peak above it comes from the grid.
-}
arrayInverter : Panel -> Battery -> { panels : Int, batteries : Int } -> List Inverter -> Maybe Inverter
arrayInverter panel battery setup invs =
    let
        w =
            max (toFloat setup.panels * panel.watts) (toFloat setup.batteries * battery.maxDischargeKw * 1000)
                |> max 1000
    in
    pickInverter { watts = w / 1.25, surgeWatts = 0 } invs


{-| What `combos` tries: panels from `minPanels` to `maxPanels`, batteries from
`minBatteries` to `maxBatteries` in steps of `batteryStep` (the batteries one
string needs to reach the inverter's voltage).
-}
type alias Limits =
    { maxPanels : Int
    , maxBatteries : Int
    , minPanels : Int
    , minBatteries : Int
    , batteryStep : Int
    }


{-| Batteries a plan needs. Every inverter in the catalog (off-grid and hybrid)
works from a battery bank, so it needs at least one string; a string is the
batteries in series that reach the inverter's voltage (12 V batteries: 4 for
48 V, 2 for 24 V). A battery of a higher voltage than the inverter (or unknown
volts) cannot be put in series to match: one at a time, and level 6 warns.
-}
batteryRule : { needsBattery : Bool, inverterVolts : Float, batteryVolts : Float } -> { min : Int, step : Int }
batteryRule r =
    let
        series =
            if r.inverterVolts > 0 && r.batteryVolts > 0 && r.inverterVolts > r.batteryVolts * 1.2 then
                max 1 (round (r.inverterVolts / r.batteryVolts))

            else
                1
    in
    { min =
        if r.needsBattery then
            series

        else
            0
    , step = series
    }


{-| Panels a power station takes: its solar input over one panel's watts. At
least one, since a panel bigger than the input still charges it (clipped: see
`stationPanel`).
-}
stationPanels : Float -> Float -> Int
stationPanels solarInW panelW =
    if solarInW <= 0 || panelW <= 0 then
        0

    else
        max 1 (floor (solarInW / panelW + 1.0e-9))


{-| A panel as a power station sees it: never more than its solar input.
-}
stationPanel : Float -> Panel -> Panel
stationPanel solarInW panel =
    if solarInW > 0 then
        { panel | watts = min panel.watts solarInW }

    else
        panel


{-| Every panel × battery count up to the limits, simulated once. With the grid
kept, `cost` uses an inverter sized to the panels and batteries; without the grid
it must carry the house peak, as `costFull` always does.
-}
combos : Config -> Panel -> Battery -> List Inverter -> Peak -> List Bill -> List Day -> Limits -> List Combo
combos cfg panel battery invs peak bills weather lim =
    let
        full =
            pickInverter peak invs

        step =
            max 1 lim.batteryStep

        -- whole strings only (12 V batteries on a 48 V inverter go 4 by 4)
        batteryCounts =
            List.range (ceiling (toFloat (max 0 lim.minBatteries) / toFloat step - 1.0e-9)) (lim.maxBatteries // step)
                |> List.map ((*) step)
    in
    List.range (max 0 lim.minPanels) lim.maxPanels
        |> List.concatMap
            (\p ->
                batteryCounts
                    |> List.map
                        (\b ->
                            let
                                setup =
                                    { panels = p, batteries = b }

                                r =
                                    simulate cfg panel battery bills weather setup

                                small =
                                    if cfg.keepGrid then
                                        arrayInverter panel battery setup invs

                                    else
                                        full
                            in
                            { panels = p
                            , batteries = b
                            , offGridPct = r.offGridPct
                            , cost = cost cfg panel battery small setup
                            , costFull = cost cfg panel battery full setup
                            , inverter = small
                            , inverterFull = full
                            , savingsPerYear = r.savingsPerYear
                            , billAfter = r.billAfter
                            , powerOk = batteryPowerOk peak battery b
                            }
                        )
            )


type alias Step =
    { target : Float, combo : Maybe Combo }


{-| The cheapest combination reaching each milestone. 100 % also needs batteries
that deliver the peak on their own, and an inverter that carries it (that cost is
the one shown for that step).
-}
journey : List Float -> List Combo -> List Step
journey targets all =
    targets
        |> List.map
            (\target ->
                let
                    full c =
                        if target >= 100 then
                            { c | cost = c.costFull, inverter = c.inverterFull }

                        else
                            c
                in
                { target = target
                , combo =
                    all
                        |> List.filter (\c -> c.offGridPct >= min target 99.5 && (target < 100 || c.powerOk))
                        |> List.map full
                        |> List.sortBy (\c -> ( c.cost, -c.offGridPct ))
                        |> List.head
                }
            )


{-| How off-grid a combination really is: 100 % only when its batteries can
deliver the peak on their own.
-}
effectivePct : Combo -> Float
effectivePct c =
    if c.powerOk then
        c.offGridPct

    else
        min 99 c.offGridPct


{-| The most off-grid the budget buys (ties: the cheaper one). Reaching 100 %
also takes the inverter that carries the peak.
-}
withinBudget : Float -> List Combo -> Maybe Combo
withinBudget budget all =
    all
        |> List.filterMap
            (\c ->
                if c.powerOk && c.offGridPct >= 99.5 && c.costFull <= budget then
                    Just { c | cost = c.costFull, inverter = c.inverterFull }

                else if c.cost <= budget then
                    Just { c | powerOk = False }

                else
                    Nothing
            )
        |> List.sortBy (\c -> ( -(effectivePct c), c.cost ))
        |> List.head


{-| A first step: with a budget, the most off-grid it buys (`withinBudget`);
without one, the combination with the fewest batteries that gets the most
(whole percent) out of them, the cheaper on ties.
-}
bestWithin : Maybe Float -> List Combo -> Maybe Combo
bestWithin budget all =
    case budget of
        Just b ->
            withinBudget b all

        Nothing ->
            let
                fewest =
                    List.map .batteries all |> List.minimum |> Maybe.withDefault 0
            in
            all
                |> List.filter (\c -> c.batteries == fewest)
                |> List.map (\c -> { c | powerOk = False })
                |> List.sortBy (\c -> ( -(toFloat (round (effectivePct c))), c.cost ))
                |> List.head
