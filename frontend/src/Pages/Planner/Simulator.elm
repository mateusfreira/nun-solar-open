module Pages.Planner.Simulator exposing
    ( DayTimeline
    , Impact
    , Point
    , Result
    , TimelinePoint
    , simulate
    )

{-| Energy-flow simulation over one or more days (port of
utils/solar-simulator.ts). Battery SOC carries over between days.
-}


type alias TimelinePoint =
    { timestamp : Int
    , pvElectricity : Float
    , feedOutput : Float
    , gridInput : Float
    , batteryCharging : Float
    , batteryDischarge : Float
    , backupLoad : Float
    , meterPower : Float
    , genTotalPower : Float
    }


type alias DayTimeline =
    { date : String
    , timeline : List TimelinePoint
    }


type alias Point =
    { index : Int
    , dayIndex : Int
    , dayLabel : String
    , origPv : Float
    , simPv : Float
    , consumption : Float
    , origGridImport : Float
    , simGridImport : Float
    , simGridExport : Float
    , batteryPower : Float
    , batterySoc : Float
    }


type alias Impact =
    { gridReduction : Int
    , selfSufficiency : Int
    , origSelfSufficiency : Int
    , batteryUtilization : Int
    , batteryChargedKwh : Float
    , batteryDischargedKwh : Float
    , hoursIndependent : Float
    , maxChargeRateW : Int
    }


type alias Result =
    { points : List Point
    , impact : Impact
    }


type alias Acc =
    { batteryKwh : Float
    , totalGridImport : Float
    , totalGridExport : Float
    , totalConsumption : Float
    , charged : Float
    , discharged : Float
    , hoursIndependent : Float
    , origGridImport : Float
    , origConsumption : Float
    , index : Int
    , points : List Point
    }


roundTo : Float -> Float -> Float
roundTo factor x =
    toFloat (round (x * factor)) / factor


{-| `simulate days addBatteryKwh addKwp currentBatteryKwh systemKwp consumptionScale inverterSelfW`
-}
simulate : List DayTimeline -> Float -> Float -> Float -> Float -> Float -> Float -> Result
simulate days additionalBatteryKwh additionalKwp currentBatteryKwh estimatedSystemKwp consumptionScale inverterSelfW =
    let
        scaleFactor =
            if estimatedSystemKwp > 0 then
                1 + additionalKwp / estimatedSystemKwp

            else
                1

        totalBattery =
            currentBatteryKwh + additionalBatteryKwh

        intervalHours =
            5 / 60

        minSocKwh =
            totalBattery * 0.1

        usableCapacity =
            totalBattery - minSocKwh

        maxChargeW =
            if totalBattery > 0 then
                min (totalBattery * 500) 5000

            else
                0

        maxPerInterval =
            maxChargeW * intervalHours / 1000

        step dayIdx day p acc =
            let
                simPv =
                    p.pvElectricity * scaleFactor

                simLoad =
                    p.backupLoad * consumptionScale + inverterSelfW

                netW =
                    simPv - simLoad

                ( batt, flows ) =
                    if netW > 0 then
                        let
                            excess =
                                netW * intervalHours / 1000

                            chargeKwh =
                                List.foldl min excess [ maxPerInterval, totalBattery - acc.batteryKwh ]
                        in
                        ( acc.batteryKwh + chargeKwh, { imp = 0, exp = excess - chargeKwh, power = chargeKwh / intervalHours * 1000, ch = chargeKwh, dis = 0 } )

                    else if netW < 0 then
                        let
                            deficit =
                                -netW * intervalHours / 1000

                            dischargeKwh =
                                List.foldl min deficit [ maxPerInterval, max 0 (acc.batteryKwh - minSocKwh) ]
                        in
                        ( acc.batteryKwh - dischargeKwh, { imp = deficit - dischargeKwh, exp = 0, power = -(dischargeKwh / intervalHours * 1000), ch = 0, dis = dischargeKwh } )

                    else
                        ( acc.batteryKwh, { imp = 0, exp = 0, power = 0, ch = 0, dis = 0 } )

                soc =
                    if totalBattery > 0 then
                        batt / totalBattery * 100

                    else
                        0

                point =
                    { index = acc.index
                    , dayIndex = dayIdx
                    , dayLabel = day.date
                    , origPv = p.pvElectricity
                    , simPv = toFloat (round simPv)
                    , consumption = toFloat (round simLoad)
                    , origGridImport = max 0 p.gridInput
                    , simGridImport = toFloat (round (flows.imp * 1000 / intervalHours))
                    , simGridExport = toFloat (round (flows.exp * 1000 / intervalHours))
                    , batteryPower = toFloat (round flows.power)
                    , batterySoc = roundTo 10 soc
                    }
            in
            { acc
                | batteryKwh = batt
                , totalGridImport = acc.totalGridImport + flows.imp
                , totalGridExport = acc.totalGridExport + flows.exp
                , totalConsumption = acc.totalConsumption + simLoad * intervalHours / 1000
                , charged = acc.charged + flows.ch
                , discharged = acc.discharged + flows.dis
                , hoursIndependent =
                    acc.hoursIndependent
                        + (if flows.imp < 0.0001 then
                            5 / 60

                           else
                            0
                          )
                , origGridImport = acc.origGridImport + max 0 p.gridInput * intervalHours / 1000
                , origConsumption = acc.origConsumption + p.backupLoad * intervalHours / 1000
                , index = acc.index + 1
                , points = point :: acc.points
            }

        final =
            List.foldl
                (\( dayIdx, day ) acc -> List.foldl (step dayIdx day) acc day.timeline)
                { batteryKwh = totalBattery * 0.2
                , totalGridImport = 0
                , totalGridExport = 0
                , totalConsumption = 0
                , charged = 0
                , discharged = 0
                , hoursIndependent = 0
                , origGridImport = 0
                , origConsumption = 0
                , index = 0
                , points = []
                }
                (List.indexedMap Tuple.pair days)

        selfSufficiency =
            if final.totalConsumption > 0 then
                max 0 (round ((1 - final.totalGridImport / final.totalConsumption) * 100))

            else
                0

        origSelfSufficiency =
            if final.origConsumption > 0 then
                max 0 (round ((1 - final.origGridImport / final.origConsumption) * 100))

            else
                0

        gridReduction =
            if final.origGridImport > 0 then
                round ((1 - final.totalGridImport / final.origGridImport) * 100)

            else
                0

        utilization =
            if usableCapacity > 0 then
                min 100 (round (final.discharged / usableCapacity * 100))

            else
                0
    in
    { points = List.reverse final.points
    , impact =
        { gridReduction = max 0 gridReduction
        , selfSufficiency = selfSufficiency
        , origSelfSufficiency = origSelfSufficiency
        , batteryUtilization = utilization
        , batteryChargedKwh = roundTo 100 final.charged
        , batteryDischargedKwh = roundTo 100 final.discharged
        , hoursIndependent = roundTo 10 final.hoursIndependent
        , maxChargeRateW = round maxChargeW
        }
    }
