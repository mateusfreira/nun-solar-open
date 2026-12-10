module CentralDeriveTest exposing (suite)

import Api exposing (Device, Readings)
import Dict
import Expect
import Json.Encode as E
import Pages.Central.Derive as D
import Test exposing (Test, describe, test)


now : Int
now =
    1700000000000


dev : String -> String -> String -> Device
dev id name kind =
    { id = id, name = name, kind = kind, connectionInfo = E.object [], enabled = True, lastSeen = Just now, metadata = E.null }


r : Float -> String -> Api.Reading
r v unit =
    { value = v, unit = Just unit, timestamp = now }


devices : List Device
devices =
    [ dev "inv" "Main Inverter" "felicity_inverter", dev "tank" "Nível de Água" "tuya_sensor", dev "qual" "5-in-1 tester" "tuya_sensor" ]


readings : Readings
readings =
    Dict.fromList
        [ ( "inv"
          , Dict.fromList
                [ ( "pv_power", r 1500 "W" )
                , ( "ac_output_power", r 800 "W" )
                , ( "grid_input_power", r 200 "W" )
                , ( "battery_charge_power", r 300 "W" )
                , ( "battery_discharge_power", r 0 "W" )
                , ( "battery_soc", r 70 "%" )
                ]
          )
        , ( "tank", Dict.fromList [ ( "water_level", r 32 "%" ), ( "water_depth", r 64 "cm" ), ( "tuya_mini_set", r 20 "" ) ] )
        , ( "qual", Dict.fromList [ ( "water_ph", r 7.4 "pH" ), ( "water_temperature", r 26 "°C" ) ] )
        ]


setMetric : String -> String -> Float -> Readings -> Readings
setMetric id m v =
    Dict.update id (Maybe.map (Dict.insert m (r v "")))


suite : Test
suite =
    describe "central-derive"
        [ describe "device lookups"
            [ test "finds the primary inverter, tank and quality devices" <|
                \_ ->
                    ( Maybe.map .id (D.findPrimaryInverter devices), Maybe.map .id (D.findTankDevice devices readings), Maybe.map .id (D.findQualityDevice devices readings) )
                        |> Expect.equal ( Just "inv", Just "tank", Just "qual" )
            , test "falls back to an SRNE controller when no felicity inverter" <|
                \_ -> D.findPrimaryInverter [ dev "s" "SRNE" "srne_controller" ] |> Maybe.map .id |> Expect.equal (Just "s")
            ]
        , describe "deriveDomains"
            [ test "reads energy + water metrics from the right devices" <|
                \_ ->
                    let
                        s =
                            D.deriveDomains devices readings (Just 72)
                    in
                    Expect.all
                        [ \_ -> Expect.equal (Just 1500) s.solarW
                        , \_ -> Expect.equal (Just 800) s.consumptionW
                        , \_ -> Expect.equal (Just 200) s.gridW
                        , \_ -> Expect.equal (Just 72) s.batterySoc
                        , \_ -> Expect.equal 300 s.batteryFlowW
                        , \_ -> Expect.equal "Charging" s.batteryState
                        , \_ -> Expect.equal (Just 32) s.tankPct
                        , \_ -> Expect.equal (Just 64) s.tankDepth
                        , \_ -> Expect.equal (Just 7.4) s.ph
                        , \_ -> Expect.equal (Just "inv") s.primaryId
                        , \_ -> Expect.equal (Just "tank") s.tankId
                        ]
                        ()
            , test "computes self-sufficiency from grid vs consumption" <|
                \_ -> (D.deriveDomains devices readings Nothing).selfSufficiencyPct |> Expect.equal 75
            , test "is 100% self-sufficient when nothing is drawn from grid" <|
                \_ -> (D.deriveDomains devices (setMetric "inv" "grid_input_power" 0 readings) Nothing).selfSufficiencyPct |> Expect.equal 100
            , test "marks the battery discharging" <|
                \_ ->
                    let
                        s =
                            D.deriveDomains devices (readings |> setMetric "inv" "battery_charge_power" 0 |> setMetric "inv" "battery_discharge_power" 150) Nothing
                    in
                    ( s.batteryState, s.batteryFlowW ) |> Expect.equal ( "Discharging", -150 )
            ]
        , describe "deriveAlerts"
            [ test "has no alerts when tank is healthy and all sensors fresh" <|
                \_ -> D.deriveAlerts devices readings (D.deriveDomains devices readings Nothing) now |> Expect.equal []
            , test "raises a tank-low alert below the sensor threshold" <|
                \_ ->
                    let
                        rr =
                            setMetric "tank" "water_level" 15 readings
                    in
                    D.deriveAlerts devices rr (D.deriveDomains devices rr Nothing) now |> List.any (\a -> a.key == "tank") |> Expect.equal True
            , test "escalates to critical when tank is very low" <|
                \_ ->
                    let
                        rr =
                            setMetric "tank" "water_level" 8 readings
                    in
                    D.deriveAlerts devices rr (D.deriveDomains devices rr Nothing) now |> List.filter (\a -> a.key == "tank") |> List.map .severity |> Expect.equal [ "critical" ]
            , test "flags stale sensors (unseen > 15 min)" <|
                \_ ->
                    let
                        stale =
                            List.map (\d -> if d.id == "inv" then { d | lastSeen = Just (now - 30 * 60 * 1000) } else d) devices
                    in
                    D.deriveAlerts stale readings (D.deriveDomains stale readings Nothing) now
                        |> List.any (\a -> a.key == "stale" && String.contains "Main Inverter" a.text)
                        |> Expect.equal True
            ]
        , describe "findControllableDevices"
            (let
                ctrl =
                    [ dev "sw" "Luzes lago" "tuya_switch", dev "plug" "Boiler" "tuya_plug", (\d -> { d | enabled = False }) (dev "off" "Disabled plug" "tuya_plug"), dev "inv" "Inverter" "felicity_inverter" ]
             in
             [ test "lists only enabled tuya switches/plugs with live on/off + reachability" <|
                \_ ->
                    D.findControllableDevices ctrl (Dict.fromList [ ( "plug", Dict.fromList [ ( "switch_state", r 1 "" ) ] ), ( "sw", Dict.empty ) ])
                        |> List.map (\c -> ( c.id, c.on, c.reachable ))
                        |> Expect.equal [ ( "sw", Nothing, False ), ( "plug", Just True, True ) ]
             , test "marks an OFF switch" <|
                \_ ->
                    D.findControllableDevices ctrl (Dict.fromList [ ( "sw", Dict.fromList [ ( "switch_state", r 0 "" ) ] ), ( "plug", Dict.fromList [ ( "switch_state", r 1 "" ) ] ) ])
                        |> List.filter (\c -> c.id == "sw")
                        |> List.map (\c -> ( c.on, c.reachable ))
                        |> Expect.equal [ ( Just False, True ) ]
             ]
            )
        , describe "findClimateDevices"
            (let
                acs =
                    [ dev "quarto" "Quarto casal ac" "tcl_ac", dev "office" "Office AC" "tcl_ac", dev "new" "New AC" "tcl_ac" ]

                rs =
                    Dict.fromList
                        [ ( "quarto", Dict.fromList [ ( "ac_online", r 0 "" ), ( "ac_power", r 0 "" ), ( "ac_set_temp", r 26 "C" ), ( "ac_room_temp", r 26 "C" ) ] )
                        , ( "office", Dict.fromList [ ( "ac_online", r 1 "" ), ( "ac_power", r 1 "" ), ( "ac_set_temp", r 23 "C" ), ( "ac_room_temp", r 25 "C" ) ] )
                        ]

                of_ id =
                    D.findClimateDevices acs rs |> List.filter (\c -> c.id == id) |> List.map (\c -> ( c.offline, c.reachable, c.on ))
             in
             [ test "an AC that dropped off its cloud is offline and not reachable, whatever it last reported" <|
                \_ -> of_ "quarto" |> Expect.equal [ ( True, False, Just False ) ]
             , test "an online AC is reachable" <|
                \_ -> of_ "office" |> Expect.equal [ ( False, True, Just True ) ]
             , test "an AC without readings yet is not reachable, but is not called offline" <|
                \_ -> of_ "new" |> Expect.equal [ ( False, False, Nothing ) ]
             ]
            )
        , test "sensorLine counts active + stale sensors" <|
            \_ ->
                D.sensorLine (List.map (\d -> if d.id == "qual" then { d | lastSeen = Just (now - 30 * 60 * 1000) } else d) devices) now
                    |> Expect.equal "3 sensors · 1 stale"
        ]
