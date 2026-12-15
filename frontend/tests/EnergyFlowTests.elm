module EnergyFlowTests exposing (suite)

{-| Ports of the original vitest suites of the Energy Flow logic
(flow-model-srne, runtime, storage-config) plus the SRNE settings rules.
-}

import Api exposing (Device, Readings)
import Dict
import Expect
import Json.Encode as E
import Pages.EnergyFlow.FlowModel as FM
import Pages.EnergyFlow.LocalTime as LocalTime
import Pages.EnergyFlow.Runtime as Runtime
import Pages.EnergyFlow.Srne as Srne
import Pages.EnergyFlow.Storage as Storage
import Test exposing (Test, describe, test)
import Time


zone : Time.Zone
zone =
    Time.customZone -180 []


local : Int -> Int -> Int -> Int -> Int -> Int
local y m d h mi =
    LocalTime.localToMillis zone y m d h mi 0


device : String -> String -> E.Value -> Device
device id kind metadata =
    { id = id, name = id, kind = kind, connectionInfo = E.object [], enabled = True, lastSeen = Nothing, metadata = metadata }


readingsAt : String -> Int -> List ( String, Float ) -> Readings
readingsAt id ts values =
    Dict.singleton id (Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = ts } )) values))


close : Float -> Float -> Float -> Expect.Expectation
close tol want got =
    Expect.within (Expect.Absolute tol) want got


flat : Float -> List Float
flat w =
    List.repeat 24 w


hour : Int
hour =
    3600000


base : Runtime.SimInput
base =
    { start = local 2026 10 20 20 0
    , main = { capacityWh = 19200, socPct = 50, cutoffPct = 10 }
    , b24 = { capacityWh = 7680, socPct = 100, cutoffPct = 10 }
    , eco = { capacityWh = 2048, socPct = 100, cutoffPct = 5 }
    , mainDemandW = flat 500
    , networkDemandW = flat 0
    , srneSolarW = flat 0
    , mainSolarW = \_ -> 0
    , flow = Nothing
    , hours = 72
    , zone = zone
    }


hoursFromStart : Int -> Float
hoursFromStart t =
    toFloat (t - base.start) / toFloat hour


suite : Test
suite =
    describe "Energy Flow"
        [ flowModelSrne
        , runtime
        , storageConfig
        , bankEstimate
        , srneSettings
        ]


flowModelSrne : Test
flowModelSrne =
    let
        now =
            1795359600000

        devices =
            [ { id = "srne", name = "SRNE Charger", kind = "srne_controller", connectionInfo = E.object [], enabled = True, lastSeen = Nothing, metadata = E.null } ]

        at values =
            readingsAt "srne" (now - 60000) values
    in
    describe "flow model — SRNE health"
        [ test "flags the latched BMS-overcharge stop as stuck (breakers, not restart)" <|
            \_ ->
                FM.build (at [ ( "fault_bits", 67108864 ), ( "battery_voltage", 24.8 ), ( "pv_voltage", 41 ), ( "pv_power", 0 ), ( "charging_state", 0 ) ]) devices now
                    |> .srne
                    |> .health
                    |> Maybe.map (\h -> ( h.state, h.canRestart ))
                    |> Expect.equal (Just ( Srne.Stuck, False ))
        , test "flags a BMS cut-off as battery_disconnected" <|
            \_ ->
                let
                    m =
                        FM.build (at [ ( "fault_bits", 8388609 ), ( "battery_voltage", 2.3 ), ( "pv_voltage", 42 ), ( "pv_power", 0 ), ( "charging_state", 0 ) ]) devices now
                in
                Expect.equal ( Maybe.map .state m.srne.health, m.srne.batteryVoltage ) ( Just Srne.BatteryDisconnected, Just 2.3 )
        , test "is healthy while charging, and unknown when the data is stale" <|
            \_ ->
                Expect.equal
                    ( FM.build (at [ ( "fault_bits", 0 ), ( "battery_voltage", 26 ), ( "pv_voltage", 38 ), ( "pv_power", 120 ), ( "charging_state", 2 ) ]) devices now |> .srne |> .health |> Maybe.map .state
                    , FM.build (readingsAt "srne" (now - 60 * 60000) [ ( "fault_bits", 67108864 ), ( "battery_voltage", 24.8 ) ]) devices now |> .srne |> .health
                    )
                    ( Just Srne.Ok, Nothing )
        , test "wrong system voltage: a 24 V bank on a controller running as 12 V" <|
            \_ ->
                FM.build (at [ ( "fault_bits", 0 ), ( "battery_voltage", 24.7 ), ( "system_voltage_detected", 12 ) ]) devices now
                    |> .srne
                    |> .health
                    |> Maybe.map .state
                    |> Expect.equal (Just Srne.WrongSystemVoltage)
        ]


runtime : Test
runtime =
    describe "runtime simulation"
        [ test "usable energy respects the cut-off" <|
            \_ ->
                Expect.all
                    [ \_ -> close 0.001 7680 (Runtime.usableWh { capacityWh = 19200, socPct = 50, cutoffPct = 10 })
                    , \_ -> Expect.equal 0 (Runtime.usableWh { capacityWh = 2048, socPct = 3, cutoffPct = 5 })
                    ]
                    ()
        , test "constant 500 W on 19.2 kWh at 50% (10% cut-off), no sun → house out after 15.36 h" <|
            \_ ->
                case (Runtime.simulate base).houseOutAt of
                    Just t ->
                        close 0.05 15.36 (hoursFromStart t)

                    Nothing ->
                        Expect.fail "house never goes out"
        , test "solar above demand fills the main bank and reports when it is full" <|
            \_ ->
                let
                    r =
                        Runtime.simulate { base | mainSolarW = \_ -> 2000 }
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing r.houseOutAt
                    , \_ ->
                        case r.mainFullAt of
                            Just t ->
                                close 0.5 6.5 (hoursFromStart t)

                            Nothing ->
                                Expect.fail "never full"
                    , \_ -> Expect.atMost 19200 (List.foldl (\p acc -> max acc p.mainWh) 0 r.points)
                    ]
                    ()
        , test "after the house goes out the network drains 24V before the EcoFlow" <|
            \_ ->
                let
                    r =
                        Runtime.simulate { base | main = { capacityWh = 19200, socPct = 10, cutoffPct = 10 }, networkDemandW = flat 100, hours = 24 }

                    last =
                        List.reverse r.points |> List.head
                in
                Expect.all
                    [ \_ -> Expect.equal (Just base.start) r.houseOutAt
                    , \_ -> close 0.01 2048 (last |> Maybe.map .ecoWh |> Maybe.withDefault 0)
                    , \_ -> close 0.01 (7680 - 2400) (last |> Maybe.map .b24Wh |> Maybe.withDefault 0)
                    , \_ -> Expect.equal Nothing r.networkOutAt
                    ]
                    ()
        , test "network runs out once both 24V and EcoFlow are at their cut-offs" <|
            \_ ->
                let
                    r =
                        Runtime.simulate
                            { base
                                | main = { capacityWh = 19200, socPct = 10, cutoffPct = 10 }
                                , b24 = { capacityWh = 1000, socPct = 20, cutoffPct = 10 }
                                , eco = { capacityWh = 1000, socPct = 15, cutoffPct = 5 }
                                , networkDemandW = flat 100
                            }
                in
                case r.networkOutAt of
                    Just t ->
                        close 0.05 2 (hoursFromStart t)

                    Nothing ->
                        Expect.fail "network never out"
        , test "hourly profile averages by hour of day" <|
            \_ ->
                let
                    d h =
                        local 2026 10 20 h 10

                    p =
                        Runtime.hourlyProfile zone [ ( d 3, 100 ), ( d 3, 300 ), ( d 4, 50 ) ]

                    at i =
                        List.drop i p |> List.head |> Maybe.withDefault -1
                in
                Expect.all
                    [ \_ -> Expect.equal 200 (at 3)
                    , \_ -> Expect.equal 50 (at 4)
                    , \_ -> close 0.001 150 (at 10)
                    ]
                    ()
        , test "forecast solar interpolates within the forecast and falls back to the typical day after it" <|
            \_ ->
                let
                    typical =
                        List.indexedMap
                            (\i _ ->
                                if i == 12 then
                                    999

                                else
                                    0
                            )
                            (flat 0)

                    solar =
                        Runtime.solarFromForecast zone [ ( "2026-10-20 11:00:00", 1000 ), ( "2026-10-20 12:00:00", 2000 ) ] typical
                in
                Expect.all
                    [ \_ -> close 0.001 1500 (solar.fn (local 2026 10 20 11 30))
                    , \_ -> Expect.equal 999 (solar.fn (local 2026 10 22 12 30))
                    ]
                    ()
        ]


storageConfig : Test
storageConfig =
    describe "battery storage config"
        [ test "reads metadata.storage and ignores devices without it" <|
            \_ ->
                let
                    cfg =
                        Storage.readStorageConfig
                            (device "x"
                                "srne_controller"
                                (E.object [ ( "storage", E.object [ ( "capacityWh", E.int 7680 ), ( "cellsSeries", E.int 8 ), ( "cutoffPct", E.int 10 ), ( "socSource", E.string "voltage" ) ] ) ])
                            )
                in
                Expect.all
                    [ \_ -> Expect.equal (Maybe.map (\c -> ( c.capacityWh, c.cellsSeries, ( c.cutoffPct, c.socSource ) )) cfg) (Just ( 7680, Just 8, ( 10, "voltage" ) ))
                    , \_ -> Expect.equal Nothing (Storage.readStorageConfig (device "y" "t" (E.object [])))
                    , \_ -> Expect.equal Nothing (Storage.readStorageConfig (device "z" "t" (E.object [ ( "storage", E.object [ ( "capacityWh", E.int 0 ) ] ) ])))
                    ]
                    ()
        , test "scales the 15S LiFePO4 table to other cell counts" <|
            \_ ->
                let
                    m8 =
                        Storage.lifepo4Map 8
                in
                Expect.all
                    [ \_ -> Expect.equal (List.head m8) (Just ( 22.4, 0 ))
                    , \_ -> Expect.equal (List.head (List.reverse m8)) (Just ( 28.8, 100 ))
                    , \_ -> Expect.equal (List.drop 6 (Storage.lifepo4Map 15) |> List.head) (Just ( 49.2, 60 ))
                    ]
                    ()
        , test "keeps the bank device a 24 V bank is told to take its % from" <|
            \_ ->
                let
                    cfg =
                        Storage.readStorageConfig
                            (device "x" "srne_controller" (E.object [ ( "storage", E.object [ ( "capacityWh", E.int 7680 ), ( "cutoffPct", E.int 10 ), ( "socSource", E.string "bank" ), ( "bankDeviceId", E.string "bank-24v" ) ] ) ]))

                    plain =
                        Storage.readStorageConfig
                            (device "x" "srne_controller" (E.object [ ( "storage", E.object [ ( "capacityWh", E.int 7680 ), ( "socSource", E.string "bank" ) ] ) ]))
                in
                Expect.all
                    [ \_ -> Expect.equal (Maybe.map (\c -> ( c.socSource, c.bankDeviceId )) cfg) (Just ( "bank", Just "bank-24v" ))
                    , \_ -> Expect.equal (Maybe.map (\c -> ( c.socSource, c.bankDeviceId )) plain) (Just ( "bank", Nothing ))
                    ]
                    ()
        , test "interpolates the voltage table and clamps at its ends" <|
            \_ ->
                let
                    map =
                        [ ( 48, 20 ), ( 42, 0 ), ( 54, 100 ) ]
                in
                Expect.equal [ Storage.interpolateSoc 40 map, Storage.interpolateSoc 45 map, Storage.interpolateSoc 51 map, Storage.interpolateSoc 60 map ] [ 0, 10, 60, 100 ]
        ]


bankEstimate : Test
bankEstimate =
    let
        now =
            1795608000000

        member ah dev =
            E.object
                (( "ah", E.int ah )
                    :: (case dev of
                            Just d ->
                                [ ( "deviceId", E.string d ) ]

                            Nothing ->
                                []
                       )
                )

        branches =
            E.list identity
                [ E.object [ ( "series", E.list identity [ member 100 (Just "a"), member 100 (Just "b") ] ) ]
                , E.object [ ( "series", E.list identity [ member 100 Nothing, member 100 Nothing ] ) ]
                , E.object [ ( "series", E.list identity [ member 100 Nothing ] ) ]
                ]

        bank =
            device "bank-24v" "battery_bank" (E.object [ ( "bank", E.object [ ( "branches", branches ) ] ) ])

        at age extra =
            readingsAt "bank-24v" (now - age) ([ ( "battery_soc", 79 ), ( "bank_batteries_reporting", 2 ) ] ++ extra)

        state r =
            Storage.bankSoc r (Just bank) now |> Maybe.map .state
    in
    describe "the 24 V bank estimate, judged by its age"
        [ test "fresh up to 5 minutes, held up to an hour, silent after that" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Expect.equal (Storage.bankSoc (at 20000 []) (Just bank) now)
                            (Just { deviceId = "bank-24v", state = Storage.Fresh, socPct = Just 79, updatedAt = Just (now - 20000), reporting = 2, total = 5, measured = False, voltageV = Nothing })
                    , \_ -> Expect.equal (state (at Storage.bmsFreshMs [])) (Just Storage.Fresh)
                    , \_ -> Expect.equal (state (at (Storage.bmsFreshMs + 1000) [])) (Just Storage.Held)
                    , \_ -> Expect.equal (state (at Storage.bmsHeldMs [])) (Just Storage.Held)
                    , \_ -> Expect.equal (state (at (Storage.bmsHeldMs + 1000) [])) (Just Storage.Silent)
                    ]
                    ()
        , test "never estimated is silent, with nothing to show" <|
            \_ ->
                Expect.equal (Storage.bankSoc Dict.empty (Just bank) now)
                    (Just { deviceId = "bank-24v", state = Storage.Silent, socPct = Nothing, updatedAt = Nothing, reporting = 2, total = 5, measured = False, voltageV = Nothing })
        , test "says how many batteries the estimate was made from" <|
            \_ ->
                Expect.equal
                    [ Storage.bankSoc (at 1000 [ ( "bank_batteries_reporting", 1 ) ]) (Just bank) now |> Maybe.map .reporting
                    , Storage.bankSoc (at 1000 [ ( "bank_batteries_reporting", 9 ) ]) (Just bank) now |> Maybe.map .reporting
                    ]
                    [ Just 1, Just 2 ]
        , test "is nothing for a device that is not a configured bank" <|
            \_ ->
                Expect.equal
                    [ Storage.bankSoc (at 1000 []) Nothing now
                    , Storage.bankSoc (at 1000 []) (Just { bank | metadata = E.object [] }) now
                    , Storage.bankSoc (at 1000 []) (Just { bank | metadata = E.object [ ( "bank", E.object [ ( "branches", E.list identity [] ) ] ) ] }) now
                    ]
                    [ Nothing, Nothing, Nothing ]
        ]


srneSettings : Test
srneSettings =
    let
        raw24 =
            Dict.fromList [ ( "overVoltage", 164 ), ( "chargeLimit", 155 ), ( "equalize", 146 ), ( "boost", 144 ), ( "float", 138 ), ( "boostReturn", 132 ), ( "overDischargeReturn", 126 ), ( "underVoltageWarning", 120 ), ( "overDischarge", 111 ), ( "dischargeLimit", 106 ) ]
    in
    describe "SRNE battery protection rules"
        [ test "a valid block has no problems" <|
            \_ -> Expect.equal [] (Srne.problems raw24 24)
        , test "volts become raw words per 12 V × 10" <|
            \_ -> Expect.equal [ Srne.voltsToRaw 22.2 24, Srne.voltsToRaw 11.1 12, Srne.voltsToRaw 23.5 24 ] [ 111, 111, 118 ]
        , test "a load cut-off above the warning breaks the chain" <|
            \_ ->
                Srne.problems (Dict.insert "overDischarge" 128 raw24) 24
                    |> Expect.equal [ Srne.Order { upper = "underVoltageWarning", lower = "overDischarge", upperVolts = 24, lowerVolts = 25.6, allowEqual = False } ]
        , test "out of range values are named with their volts and the allowed range" <|
            \_ ->
                Srne.problems (Dict.insert "overDischarge" 200 raw24) 24
                    |> List.head
                    |> Expect.equal (Just (Srne.Range { key = "overDischarge", volts = 40, min = 14, max = 34 }))
        , test "decodes the fault bits it knows and names the others" <|
            \_ ->
                Srne.decodeFaults (Just 0x00800001)
                    |> List.map (\f -> ( f.bit, f.key, f.severity ))
                    |> Expect.equal [ ( 0, "battery_over_discharge", "warning" ), ( 23, "battery_not_detected", "error" ) ]
        ]
