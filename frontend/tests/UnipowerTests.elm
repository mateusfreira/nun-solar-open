module UnipowerTests exposing (suite)

{-| The Unipower battery bank (RS485): the main bank's % from its BMS, the
add-device form and the device status line.
-}

import Api exposing (Device, Readings)
import Dict
import Expect
import Json.Encode as E
import Pages.Devices.Form as Form
import Pages.EnergyFlow.Storage as Storage
import Test exposing (Test, describe, test)
import Time
import Ui.DeviceActions as DA


now : Int
now =
    1795608000000


device : String -> String -> E.Value -> Device
device id kind metadata =
    { id = id, name = id, kind = kind, connectionInfo = E.object [], enabled = True, lastSeen = Nothing, metadata = metadata }


readingsAt : String -> Int -> List ( String, Float ) -> Readings
readingsAt id ts values =
    Dict.singleton id (Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = ts } )) values))


mainBattery : List ( String, E.Value ) -> Device
mainBattery storage =
    device "main"
        "lifepo4_battery"
        (E.object
            [ ( "role", E.string "battery" )
            , ( "linkedInverterId", E.string "fel" )
            , ( "storage", E.object ([ ( "capacityWh", E.int 25600 ), ( "cutoffPct", E.int 10 ) ] ++ storage) )
            ]
        )


devices : List ( String, E.Value ) -> List Device
devices storage =
    [ device "fel" "felicity_inverter" (E.object [])
    , mainBattery storage
    , device "up" "unipower_bms" (E.object [])
    ]


linked : List ( String, E.Value )
linked =
    [ ( "socSource", E.string "bank" ), ( "bankDeviceId", E.string "up" ) ]


readings : Int -> Readings
readings age =
    Dict.union
        (readingsAt "up" (now - age) [ ( "battery_soc", 48 ), ( "bms_pack_count", 5 ), ( "battery_voltage", 49.92 ) ])
        (readingsAt "fel" (now - 10000) [ ( "battery_soc", 60 ) ])


mainOf : Readings -> List Device -> Maybe Storage.BankView
mainOf latest devs =
    (Storage.compute
        { latest = latest
        , devices = devs
        , overrides = Nothing
        , now = now
        , zone = Time.utc
        , estimate = Nothing
        , v24Hist = Nothing
        , analysis = Nothing
        , netHist = Nothing
        , srnePvHist = Nothing
        , forecast = Nothing
        , energyForecast = Nothing
        , live = True
        }
    ).banks.main


suite : Test
suite =
    describe "Unipower battery bank"
        [ describe "main bank % from the batteries' BMS"
            [ test "a bank linked by id is measured: every pack, no estimate" <|
                \_ ->
                    Expect.equal (Storage.bankSoc (readings 40000) (Storage.mainBankDeviceFor (devices linked)) now)
                        (Just { deviceId = "up", state = Storage.Fresh, socPct = Just 48, updatedAt = Just (now - 40000), reporting = 5, total = 5, measured = True, voltageV = Just 49.92 })
            , test "fresh and held readings give the main %; silent keeps the BMS's last %, never the inverter's guess" <|
                \_ ->
                    Expect.equal
                        (List.map (\age -> mainOf (readings age) (devices linked) |> Maybe.map (\b -> ( b.socPct, b.socSource )))
                            [ 40000, 30 * 60000, 2 * 3600000 ]
                        )
                        [ Just ( Just 48, Storage.Bms ), Just ( Just 48, Storage.Bms ), Just ( Just 48, Storage.BmsLast ) ]
            , test "a bank never read at all falls back to the inverter's %" <|
                \_ ->
                    Expect.equal (mainOf (readings 40000 |> Dict.remove "up") (devices linked) |> Maybe.map (\b -> ( b.socPct, b.socSource )))
                        (Just ( Just 60, Storage.DeviceSoc ))
            , test "only socSource bank links it; without an id the first bank device is used" <|
                \_ ->
                    Expect.equal
                        [ Storage.mainBankDeviceFor (devices []) |> Maybe.map .id
                        , Storage.mainBankDeviceFor (devices [ ( "socSource", E.string "bank" ) ]) |> Maybe.map .id
                        , Storage.mainBankDeviceFor (devices [ ( "socSource", E.string "bank" ), ( "bankDeviceId", E.string "nope" ) ]) |> Maybe.map .id
                        ]
                        [ Nothing, Just "up", Nothing ]
            , test "without the link the main bank keeps the inverter's %" <|
                \_ -> mainOf (readings 40000) (devices []) |> Maybe.map .socPct |> Expect.equal (Just (Just 60))
            ]
        , describe "add-device form"
            [ test "connection info with defaults" <|
                \_ ->
                    Form.empty
                        |> Form.set "type" "unipower_bms"
                        |> Form.set "unipower_host" " 100.108.160.34 "
                        |> Form.buildConnectionInfo
                        |> E.encode 0
                        |> Expect.equal "{\"type\":\"unipower_rs485\",\"host\":\"100.108.160.34\",\"port\":7020,\"slaveId\":1}"
            , test "an edit reads it back" <|
                \_ ->
                    let
                        f =
                            Form.fromDevice
                                { id = "u"
                                , name = "Bank"
                                , kind = "unipower_bms"
                                , connectionInfo = E.object [ ( "type", E.string "unipower_rs485" ), ( "host", E.string "h" ), ( "port", E.int 8899 ), ( "slaveId", E.int 2 ) ]
                                , enabled = True
                                , lastSeen = Nothing
                                , metadata = E.null
                                }
                    in
                    ( Form.get "unipower_host" f, Form.get "unipower_port" f, Form.get "unipower_slaveId" f ) |> Expect.equal ( "h", "8899", "2" )
            , test "the bridge address is required, the battery ID is checked" <|
                \_ ->
                    let
                        f =
                            Form.empty |> Form.set "name" "Bank" |> Form.set "type" "unipower_bms"
                    in
                    [ Form.validate True { jbdInvalid = "x", paybackNeeds = "y" } f
                    , Form.validate True { jbdInvalid = "x", paybackNeeds = "y" } (f |> Form.set "unipower_host" "h" |> Form.set "unipower_slaveId" "300")
                    , Form.validate True { jbdInvalid = "x", paybackNeeds = "y" } (f |> Form.set "unipower_host" "h" |> Form.set "unipower_port" "")
                    , Form.validate True { jbdInvalid = "x", paybackNeeds = "y" } (f |> Form.set "unipower_host" "h")
                    ]
                        |> Expect.equal [ Just Form.unipowerHostInvalid, Just "Port must be 1–65535 and battery ID 1–247", Just "Port must be 1–65535 and battery ID 1–247", Nothing ]
            , test "it is offered as a device type" <|
                \_ -> Form.deviceTypeLabel "unipower_bms" |> Expect.equal "Unipower battery bank (RS485)"
            ]
        , test "status line: measured, so no ≈" <|
            \_ ->
                (DA.deviceStatus "unipower_bms"
                    (Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = 1000 } )) [ ( "battery_soc", 48 ), ( "battery_voltage", 49.92 ), ( "battery_current", 44.5 ) ]))
                    2000
                    Nothing
                ).text
                    |> Expect.equal "48% · 49.92 V · charging 44.5 A"
        ]
