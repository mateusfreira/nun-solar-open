module DevicesTests exposing (suite)

import Api exposing (Device)
import Dict
import Expect
import Json.Decode as D
import Json.Encode as E
import Pages.Devices.Form as Form
import Pages.Devices.Panels as Panels
import Test exposing (Test, describe, test)
import Ui.DeviceActions as DA


reads : List ( String, Float ) -> DA.Reads
reads l =
    l |> List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = 1000 } )) |> Dict.fromList


statusText : String -> List ( String, Float ) -> String
statusText kind r =
    (DA.deviceStatus kind (reads r) 2000 Nothing).text


device : String -> E.Value -> E.Value -> Device
device kind conn meta =
    { id = "d1", name = "D", kind = kind, connectionInfo = conn, enabled = True, lastSeen = Nothing, metadata = meta }


encode : E.Value -> String
encode =
    E.encode 0


msgs : { jbdInvalid : String, paybackNeeds : String }
msgs =
    { jbdInvalid = "x", paybackNeeds = "needs a price and a date" }


suite : Test
suite =
    describe "devices"
        [ describe "device status"
            [ test "battery read through its BMS" <| \_ -> statusText "jbd_bms" [ ( "battery_soc", 82 ), ( "battery_voltage", 13.31 ), ( "battery_current", -4.2 ) ] |> Expect.equal "82% · 13.31 V · 4.2 A out"
            , test "the bank is an estimate" <| \_ -> statusText "battery_bank" [ ( "battery_soc", 79 ), ( "battery_voltage", 26.67 ), ( "battery_current", 0.1 ) ] |> Expect.equal "≈79% · 26.67 V"
            , test "printer progress" <|
                \_ ->
                    statusText "bambu_printer" [ ( "printer_online", 1 ), ( "printer_state", 1 ), ( "print_progress", 45 ), ( "print_remaining_min", 80 ), ( "print_layer", 120 ), ( "print_total_layers", 300 ) ]
                        |> Expect.equal "Printing 45% · 1 h 20 left · layer 120/300"
            , test "server on battery" <| \_ -> statusText "server" [ ( "battery_level", 74 ), ( "on_ac", 0 ), ( "charging", 0 ) ] |> Expect.equal "Battery 74% · ON BATTERY"
            , test "AC off shows the room" <| \_ -> statusText "tcl_ac" [ ( "ac_power", 0 ), ( "ac_room_temp", 27 ) ] |> Expect.equal "Off · room 27°C"
            , test "an AC that dropped off its cloud is Offline, not the last values it sent" <| \_ -> statusText "tcl_ac" [ ( "ac_online", 0 ), ( "ac_power", 0 ), ( "ac_room_temp", 26 ) ] |> Expect.equal "Offline"
            , test "an online AC shows what it is doing" <| \_ -> statusText "tcl_ac" [ ( "ac_online", 1 ), ( "ac_power", 1 ), ( "ac_mode", 1 ), ( "ac_set_temp", 23 ), ( "ac_room_temp", 25 ) ] |> Expect.equal "Cool 23°C · room 25°C"
            , test "camera with eggs" <| \_ -> statusText "intelbras_camera" [ ( "camera_online", 1 ), ( "egg_count", 4 ) ] |> Expect.equal "Online · 4 eggs"
            , test "SRNE load and PV" <| \_ -> statusText "srne_controller" [ ( "load_state", 1 ), ( "pv_power", 120 ) ] |> Expect.equal "Load on · PV 120 W"
            , test "stale readings are no data" <| \_ -> (DA.deviceStatus "tuya_plug" (reads [ ( "switch_state", 1 ) ]) (1000 + 46 * 60000) Nothing).text |> Expect.equal "No data"
            , test "watts" <| \_ -> ( DA.formatWatts 1500, DA.formatWatts 42.4 ) |> Expect.equal ( "1.5 kW", "42 W" )
            ]
        , describe "actions and icons"
            [ test "plug toggles switch_1" <| \_ -> DA.deviceToggle "tuya_plug" (reads [ ( "switch_state", 1 ) ]) |> Maybe.andThen .isOn |> Expect.equal (Just True)
            , test "sensor has no switch" <| \_ -> DA.deviceToggle "tuya_switch" (reads [ ( "water_level", 3 ) ]) |> Expect.equal Nothing
            , test "AC temperature buttons" <| \_ -> DA.deviceActions "tcl_ac" (reads [ ( "ac_set_temp", 24 ) ]) |> List.map .label |> Expect.equal [ "− 23°", "+ 25°" ]
            , test "an offline AC has no switch and no temperature buttons" <|
                \_ ->
                    ( DA.deviceToggle "tcl_ac" (reads [ ( "ac_online", 0 ), ( "ac_power", 0 ) ]) |> Maybe.map .what
                    , DA.deviceActions "tcl_ac" (reads [ ( "ac_online", 0 ), ( "ac_set_temp", 26 ) ]) |> List.map .label
                    )
                        |> Expect.equal ( Nothing, [] )
            , test "an online AC keeps its switch" <| \_ -> DA.deviceToggle "tcl_ac" (reads [ ( "ac_online", 1 ), ( "ac_power", 1 ) ]) |> Maybe.andThen .isOn |> Expect.equal (Just True)
            , test "a camera called anything is a camera" <| \_ -> DA.deviceIcon "Galinheiro" "intelbras_camera" |> Expect.equal "📷"
            , test "generic types go by name" <| \_ -> ( DA.deviceIcon "Starlink" "tuya_plug", DA.deviceIcon "Nível de Água" "tuya_sensor", DA.deviceIcon "Thing" "tuya_plug" ) |> Expect.equal ( "📶", "💧", "🔌" )
            , test "per-inverter metric labels" <| \_ -> ( DA.metricLabel "inverter_temperature_2", DA.prettyMetric "inverter_temperature_2", DA.prettyMetric "tuya_mini_set" ) |> Expect.equal ( "Inverter Temp (C) — inverter 2", "Inverter Temp — inverter 2", "mini set" )
            ]
        , describe "manual form"
            [ test "SRNE connection info is trimmed" <|
                \_ ->
                    Form.empty
                        |> Form.set "type" "srne_controller"
                        |> Form.set "srne_username" " me@example.com "
                        |> Form.set "srne_password" "secret"
                        |> Form.set "srne_clientId" "WIFI-874D4E14"
                        |> Form.buildConnectionInfo
                        |> encode
                        |> Expect.equal "{\"type\":\"srne_cloud\",\"username\":\"me@example.com\",\"password\":\"secret\",\"clientId\":\"WIFI-874D4E14\"}"
            , test "JBD address is normalised and checked" <|
                \_ ->
                    Expect.all
                        [ \_ -> Form.isJbdAddress "a5-c2-37-18-90-a6" |> Expect.equal True
                        , \_ -> Form.isJbdAddress "battery in the shed" |> Expect.equal False
                        , \_ ->
                            Form.empty
                                |> Form.set "type" "jbd_bms"
                                |> Form.set "jbd_address" "a5-c2-37-18-90-a6"
                                |> Form.buildConnectionInfo
                                |> encode
                                |> Expect.equal "{\"type\":\"jbd_ble\",\"address\":\"A5:C2:37:18:90:A6\"}"
                        ]
                        ()
            , test "a new printer needs its access code; an edit keeps the stored one" <|
                \_ ->
                    let
                        f =
                            Form.empty |> Form.set "name" "P2S" |> Form.set "type" "bambu_printer" |> Form.set "bambu_host" "h" |> Form.set "bambu_serial" "s"
                    in
                    ( Form.validate True msgs f, Form.validate False msgs f, Form.buildConnectionInfo f |> encode )
                        |> Expect.equal ( Just "LAN access code is required", Nothing, "{\"type\":\"bambu_lan\",\"host\":\"h\",\"serial\":\"S\"}" )
            , test "server lists split on commas and spaces" <| \_ -> Form.splitList "100.1.1.1, 192.168.86.0/24  10.0.0.1" |> Expect.equal [ "100.1.1.1", "192.168.86.0/24", "10.0.0.1" ]
            , test "a server gets the id its reports use" <|
                \_ ->
                    Form.empty
                        |> Form.set "name" "pi"
                        |> Form.set "type" "server"
                        |> Form.set "server_host" " pi-server "
                        |> Form.payload True E.null
                        |> D.decodeValue (D.field "id" D.string)
                        |> Expect.equal (Ok "server-pi-server")
            , test "preset fills the voltage map and the metadata keeps other keys" <|
                \_ ->
                    let
                        f =
                            Form.applyPreset "unipower-uplfp48-100-3u" { empty_ | roleBattery = True }

                        empty_ =
                            Form.empty

                        meta =
                            Form.metadataPayload (E.object [ ( "floorPlan", E.int 1 ), ( "role", E.string "x" ) ]) f
                    in
                    ( List.length f.vsoc
                    , D.decodeValue (D.map3 (\a b c -> ( a, b, c )) (D.field "floorPlan" D.int) (D.field "batteryPresetId" D.string) (D.at [ "voltageSocMap" ] (D.index 3 (D.field "voltage" D.float)))) meta
                    )
                        |> Expect.equal ( 11, Ok ( 1, "unipower-uplfp48-100-3u", 48.45 ) )
            , test "without the battery role the role keys are dropped, the bank layout kept" <|
                \_ ->
                    Form.metadataPayload (E.object [ ( "bank", E.int 7 ), ( "role", E.string "battery" ) ]) Form.empty
                        |> encode
                        |> Expect.equal "{\"bank\":7}"
            , test "editing reads the form back from the device" <|
                \_ ->
                    let
                        f =
                            Form.fromDevice (device "tuya_plug" (E.object [ ( "type", E.string "tuya_local" ), ( "deviceId", E.string "bf1" ), ( "port", E.int 7001 ) ]) E.null)
                    in
                    ( Form.get "tuya_mode" f, Form.get "tuya_port" f, Form.get "tuya_protocolVersion" f ) |> Expect.equal ( "tuya_local", "7001", "3.3" )
            , test "a device counted for payback needs a price and a purchase date" <|
                \_ ->
                    let
                        plug =
                            Form.empty |> Form.set "name" "Plug" |> Form.set "type" "tuya_plug" |> Form.set "tuya_deviceId" "bf1"

                        counted =
                            { plug | paybackEnabled = True }
                    in
                    [ Form.validate False msgs plug
                    , Form.validate False msgs counted
                    , Form.validate False msgs (counted |> Form.set "payback_price" "350")
                    , Form.validate False msgs (counted |> Form.set "payback_price" "0" |> Form.set "payback_date" "2026-05-10")
                    , Form.validate False msgs (counted |> Form.set "payback_price" "350" |> Form.set "payback_date" "2026-05-10")
                    ]
                        |> Expect.equal [ Nothing, Just msgs.paybackNeeds, Just msgs.paybackNeeds, Just msgs.paybackNeeds, Nothing ]
            , test "saving the payback keeps the other metadata; a blank order takes the next free position" <|
                \_ ->
                    let
                        others =
                            [ device "felicity_inverter" (E.object []) (E.object [ ( "payback", E.object [ ( "order", E.int 2 ) ] ) ])
                            , device "tuya_plug" (E.object []) E.null
                            ]

                        empty_ =
                            Form.empty

                        f =
                            { empty_ | paybackEnabled = True } |> Form.set "payback_price" "350" |> Form.set "payback_date" "2026-05-10"

                        save form =
                            Form.metadataPayload (E.object [ ( "floorPlan", E.int 1 ), ( "payback", E.object [ ( "enabled", E.bool False ) ] ) ]) form |> encode
                    in
                    ( save (Form.defaultPaybackOrder others f)
                    , save (Form.defaultPaybackOrder others (Form.set "payback_order" "7" f))
                    , save (Form.defaultPaybackOrder [] f)
                    )
                        |> Expect.equal
                            ( "{\"floorPlan\":1,\"payback\":{\"enabled\":true,\"price\":350,\"purchaseDate\":\"2026-05-10\",\"order\":3}}"
                            , "{\"floorPlan\":1,\"payback\":{\"enabled\":true,\"price\":350,\"purchaseDate\":\"2026-05-10\",\"order\":7}}"
                            , "{\"floorPlan\":1,\"payback\":{\"enabled\":true,\"price\":350,\"purchaseDate\":\"2026-05-10\",\"order\":1}}"
                            )
            , test "a form without payback input leaves the stored payback as it was" <|
                \_ ->
                    Form.metadataPayload (E.object [ ( "payback", E.object [ ( "enabled", E.bool True ), ( "price", E.int 80 ) ] ) ]) Form.empty
                        |> encode
                        |> Expect.equal "{\"payback\":{\"enabled\":true,\"price\":80}}"
            , test "editing reads the stored payback back into the form" <|
                \_ ->
                    let
                        stored =
                            E.object [ ( "payback", E.object [ ( "enabled", E.bool True ), ( "price", E.float 10793.6 ), ( "purchaseDate", E.string "2025-11-15" ), ( "order", E.int 2 ) ] ) ]

                        f =
                            Form.fromDevice (device "tuya_plug" (E.object []) stored)

                        none =
                            Form.fromDevice (device "tuya_plug" (E.object []) (E.object [ ( "payback", E.object [ ( "enabled", E.bool False ), ( "price", E.int 0 ), ( "purchaseDate", E.string "" ) ] ) ]))
                    in
                    ( ( f.paybackEnabled, Form.get "payback_price" f, Form.get "payback_date" f ), Form.get "payback_order" f, ( none.paybackEnabled, Form.get "payback_price" none, Form.get "payback_order" none ) )
                        |> Expect.equal ( ( True, "10793.6", "2025-11-15" ), "2", ( False, "", "" ) )
            , test "parseInt semantics" <| \_ -> ( Form.jsParseInt "12abc", Form.jsParseInt "x", Form.jsParseFloat "51.2" ) |> Expect.equal ( Just 12, Nothing, Just 51.2 )
            ]
        , test "ISO times from the server" <| \_ -> Panels.isoToMillis "2026-11-04T00:00:00.000Z" |> Expect.equal (Just 1793750400000)
        , describe "Tuya cloud usage line"
            [ test "says the budget is spent when every call is refused, even if readings were paused first" <|
                \_ ->
                    Panels.usageNote clock { calls = 500, budget = 500, pausedUntil = Just "A", readsPausedUntil = Just "B" }
                        |> Expect.equal " — budget spent, cloud calls paused until <A>"
            , test "says readings are paused and how many calls are kept for switch commands" <|
                \_ ->
                    Panels.usageNote clock { calls = 452, budget = 500, pausedUntil = Nothing, readsPausedUntil = Just "B" }
                        |> Expect.equal " — readings paused until <B>, the last 48 calls are kept for switch commands"
            , test "otherwise explains the budget" <|
                \_ ->
                    Panels.usageNote clock { calls = 123, budget = 500, pausedUntil = Nothing, readsPausedUntil = Nothing }
                        |> Expect.equal " — the server stops calling the cloud at the budget until midnight UTC"
            , test "reads the pause of the readings from the server, and its absence from an older one" <|
                \_ ->
                    let
                        usage json =
                            D.decodeString Panels.bridgeDecoder json |> Result.toMaybe |> Maybe.andThen .cloudUsage
                    in
                    ( usage """{"cloudUsage":{"day":"2026-12-14","calls":452,"budget":500,"commandReserve":50,"pausedUntil":null,"readsPausedUntil":"2026-12-15T00:00:00.000Z"}}"""
                    , usage """{"cloudUsage":{"day":"2026-11-03","calls":123,"budget":500,"pausedUntil":null}}"""
                    , usage """{"cloudUsage":null}"""
                    )
                        |> Expect.equal
                            ( Just { calls = 452, budget = 500, pausedUntil = Nothing, readsPausedUntil = Just "2026-12-15T00:00:00.000Z" }
                            , Just { calls = 123, budget = 500, pausedUntil = Nothing, readsPausedUntil = Nothing }
                            , Nothing
                            )
            ]
        ]


clock : String -> String
clock iso =
    "<" ++ iso ++ ">"
