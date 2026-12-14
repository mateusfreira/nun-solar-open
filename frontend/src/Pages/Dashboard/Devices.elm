module Pages.Dashboard.Devices exposing
    ( Action
    , Command
    , Status(..)
    , Toggle
    , acMax
    , acMin
    , activeW
    , collationKey
    , deviceActions
    , deviceIcon
    , devicePower
    , deviceStatus
    , deviceToggle
    , deviceTypeLabel
    , formatWatts
    , hasLiveStream
    , hasSettingsPanel
    , hasSnapshot
    , isBatteryDevice
    , isCamera
    , lastReport
    , metricLabel
    , prettyMetric
    , staleMs
    , statusName
    )

{-| What a user can do with each device type, its one-line status, its icon
and readable metric names (same rules as the original dashboard's
device-status / device-icons / metric-labels).
-}

import Api exposing (Device, Reading)
import Dict exposing (Dict)
import Json.Encode as E
import Pages.Dashboard.Energy as Energy


type alias Reads =
    Dict String Reading


type alias Command =
    ( String, E.Value )


v : String -> Reads -> Maybe Float
v m r =
    Dict.get m r |> Maybe.map .value



-- ICONS


typeFirst : String -> Maybe String
typeFirst t =
    case t of
        "intelbras_camera" ->
            Just "📷"

        "nest_camera" ->
            Just "📷"

        "onvif_camera" ->
            Just "📷"

        "tcl_ac" ->
            Just "❄️"

        "byd_car" ->
            Just "🚗"

        "ecoflow_delta" ->
            Just "🔋"

        "lifepo4_battery" ->
            Just "🔋"

        "jbd_bms" ->
            Just "🔋"

        "unipower_bms" ->
            Just "🔋"

        "battery_bank" ->
            Just "🔋"

        "felicity_inverter" ->
            Just "⚡"

        "srne_controller" ->
            Just "🔆"

        "bambu_printer" ->
            Just "🖨️"

        "label_printer" ->
            Just "🏷️"

        "server" ->
            Just "🖥️"

        _ ->
            Nothing


isWordChar : Char -> Bool
isWordChar c =
    Char.isAlphaNum c && Char.toCode c < 128 || c == '_'


charAt : Int -> String -> Maybe Char
charAt i s =
    if i < 0 then
        Nothing

    else
        String.slice i (i + 1) s |> String.uncons |> Maybe.map Tuple.first


{-| `\bword\b` (JS word boundaries: ASCII letters, digits, underscore).
-}
word : String -> String -> Bool
word w s =
    String.indexes w s
        |> List.any
            (\i ->
                let
                    before =
                        charAt (i - 1) s |> Maybe.map isWordChar |> Maybe.withDefault False

                    after =
                        charAt (i + String.length w) s |> Maybe.map isWordChar |> Maybe.withDefault False
                in
                not before && not after
            )


{-| `word\b` (boundary after only).
-}
wordEnd : String -> String -> Bool
wordEnd w s =
    String.indexes w s
        |> List.any (\i -> not (charAt (i + String.length w) s |> Maybe.map isWordChar |> Maybe.withDefault False))


{-| `a.?b`: a, then at most one character, then b.
-}
gap1 : String -> String -> String -> Bool
gap1 a b s =
    String.indexes a s
        |> List.any
            (\i ->
                let
                    rest =
                        String.dropLeft (i + String.length a) s
                in
                String.startsWith b rest || String.startsWith b (String.dropLeft 1 rest)
            )


has : List String -> String -> Bool
has subs s =
    List.any (\x -> String.contains x s) subs


nameIcons : List ( String -> Bool, String )
nameIcons =
    [ ( \n -> word "ac" n || gap1 "air" "con" n || gap1 "ar" "condicionado" n, "❄️" )
    , ( has [ "aquec", "heat", "warm" ], "🔥" )
    , ( \n -> wordEnd "fan" n || has [ "ventil" ] n, "🌀" )
    , ( has [ "fridge", "refrigerat", "freezer", "geladeira" ], "❄️" )
    , ( has [ "nível", "nivel", "tanque", "water level", "cistern", "tank" ], "💧" )
    , ( \n -> word "ph" n || has [ "tester", "quality", "qualidade" ] n, "🧪" )
    , ( has [ "bomba", "bamba", "pump" ], "🌀" )
    , ( has [ "pool", "swim", "piscina" ], "🏊" )
    , ( has [ "irrigat", "sprinkl", "garden", "jardim" ], "🌱" )
    , ( has [ "lavar", "wash", "laundry", "lava-lou", "lavalou" ], "🧺" )
    , ( has [ "dryer", "secadora" ], "🌬️" )
    , ( has [ "oven", "stove", "forno", "fogao", "fogão" ], "🍳" )
    , ( has [ "coffee", "kettle", "cafe", "café" ], "☕" )
    , ( has [ "churras", "grill", "bbq" ], "🍖" )
    , ( \n -> word "led" n || has [ "luz", "luzes", "light", "lamp", "lâmp", "bulb", "refletor", "ilumin" ] n, "💡" )
    , ( has [ "starlink", "wifi", "wi-fi", "network", "rede", "router", "internet" ], "📶" )
    , ( \n -> word "tv" n || has [ "television", "monitor", "screen" ] n, "📺" )
    , ( has [ "speaker", "sound", "music" ], "🔊" )
    , ( \n -> has [ "charger", "carreg" ] n || word "ev" n, "🔌" )
    , ( has [ "medidor", "meter", "consumo", "consumption" ], "📊" )
    , ( has [ "inverter", "inversor" ], "⚡" )
    , ( has [ "battery", "bater", "ecoflow" ], "🔋" )
    , ( has [ "forecast", "previs" ], "🔆" )
    , ( \n -> has [ "solar", "panel" ] n || word "pv" n, "☀️" )
    , ( has [ "weather", "clima", "tempo" ], "🌤️" )
    , ( has [ "sensor", "temp", "humid" ], "🌡️" )
    , ( has [ "motion", "presen" ], "👀" )
    , ( has [ "smoke", "gas", "alarm", "siren" ], "🚨" )
    , ( \n -> has [ "camera", "câmera" ] n || word "cam" n, "📷" )
    , ( has [ "gate", "garage", "door", "lock", "portao", "portão" ], "🚪" )
    , ( has [ "robot", "vacuum" ], "🤖" )
    ]


typeFallback : String -> Maybe String
typeFallback t =
    case t of
        "tuya_switch" ->
            Just "💡"

        "tuya_plug" ->
            Just "🔌"

        "tuya_sensor" ->
            Just "🌡️"

        "virtual" ->
            Just "📟"

        _ ->
            Nothing


{-| Types that say what the thing is win over the name.
-}
deviceIcon : String -> String -> String
deviceIcon name kind =
    case typeFirst kind of
        Just i ->
            i

        Nothing ->
            let
                n =
                    String.toLower name
            in
            case List.filter (\( p, _ ) -> p n) nameIcons |> List.head of
                Just ( _, i ) ->
                    i

                Nothing ->
                    case typeFallback kind of
                        Just i ->
                            i

                        Nothing ->
                            if String.startsWith "tuya_" kind then
                                "🔌"

                            else
                                "📟"


deviceTypeLabel : String -> String
deviceTypeLabel t =
    case t of
        "intelbras_camera" ->
            "Camera"

        "nest_camera" ->
            "Camera"

        "onvif_camera" ->
            "Camera"

        "tcl_ac" ->
            "Air conditioner"

        "byd_car" ->
            "Car"

        "ecoflow_delta" ->
            "Power station"

        "lifepo4_battery" ->
            "Battery"

        "felicity_inverter" ->
            "Inverter"

        "srne_controller" ->
            "Charge controller"

        "tuya_plug" ->
            "Smart plug"

        "tuya_switch" ->
            "Switch"

        "tuya_sensor" ->
            "Sensor"

        "virtual" ->
            "Virtual"

        "bambu_printer" ->
            "3D printer"

        "label_printer" ->
            "Label printer"

        "server" ->
            "Server"

        "jbd_bms" ->
            "Bluetooth battery"

        "unipower_bms" ->
            "Battery bank (RS485)"

        "battery_bank" ->
            "Battery bank (estimate)"

        _ ->
            String.replace "_" " " t


isBatteryDevice : Device -> Bool
isBatteryDevice d =
    let
        n =
            String.toLower d.name
    in
    d.kind
        == "ecoflow_delta"
        || d.kind
        == "lifepo4_battery"
        || String.contains "battery" n
        || String.contains "ecoflow" n
        || Api.metaString [ "role" ] d
        == Just "battery"



-- METRIC LABELS


metrics : Dict String String
metrics =
    Dict.fromList
        [ ( "pv_power", "PV Power (W)" )
        , ( "pv_voltage", "PV Voltage (V)" )
        , ( "battery_soc", "Battery SOC (%)" )
        , ( "battery_voltage", "Battery Voltage (V)" )
        , ( "battery_power", "Battery Power (W, +charge/-discharge)" )
        , ( "battery_charge_power", "Battery Charge Power (W)" )
        , ( "battery_discharge_power", "Battery Discharge Power (W)" )
        , ( "battery_charge_current", "Battery Charge Current (A)" )
        , ( "ac_output_power", "AC Output Power (W)" )
        , ( "total_output_power", "Total Output Power (W)" )
        , ( "grid_input_power", "Grid Input Power (W)" )
        , ( "grid_meter_power", "Grid Meter Power (W)" )
        , ( "grid_voltage", "Grid Voltage (V)" )
        , ( "load_percent", "Load (%)" )
        , ( "gen_power", "Generator Power (W)" )
        , ( "smart_load_power", "Smart Load Power (W)" )
        , ( "ct_power", "CT Sensor Power (W)" )
        , ( "load_power", "Load Power (W)" )
        , ( "battery_temperature", "Battery Temp (C)" )
        , ( "generation_today_wh", "Solar Generated Today (Wh)" )
        , ( "charging_state", "Charging State (0-6)" )
        , ( "load_state", "Load Output State (0/1)" )
        , ( "water_level", "Water Level (%)" )
        , ( "water_depth", "Water Depth (cm)" )
        , ( "input_power", "EcoFlow Input Power (W)" )
        , ( "output_power", "EcoFlow Output Power (W)" )
        , ( "switch_state", "Switch State (0/1)" )
        , ( "power_consumption", "Power Consumption (W)" )
        , ( "inverter_temperature", "Inverter Temp (C)" )
        , ( "inverter_stage_temperature", "Inverter Power-Stage Temp (C)" )
        , ( "battery_current", "Battery Current (A, +charge/-discharge)" )
        , ( "cloud_cover", "Cloud Cover (%)" )
        , ( "temperature", "Temperature (C)" )
        , ( "rain", "Current Rainfall (mm)" )
        , ( "wind_speed", "Wind Speed (km/h)" )
        , ( "weather_code", "Weather Code (WMO)" )
        , ( "storm_severity", "Storm Severity (0-4)" )
        , ( "hours_to_storm", "Hours to Next Storm" )
        , ( "rain_prob_next_1h", "Rain probability next hour (%)" )
        , ( "rain_prob_next_6h", "Rain probability next 6h (%)" )
        , ( "rain_prob_next_10h", "Rain probability next 10h (%)" )
        , ( "rain_prob_next_24h", "Rain probability next 24h (%)" )
        , ( "rain_mm_next_24h", "Rainfall next 24h (mm)" )
        , ( "rain_prob_tomorrow", "Rain probability tomorrow (%)" )
        , ( "rain_mm_tomorrow", "Rainfall tomorrow (mm)" )
        , ( "expected_kwh_today", "Expected Solar Today (kWh)" )
        , ( "camera_online", "Camera Online (0/1)" )
        , ( "camera_motion", "Camera Motion (0/1)" )
        , ( "camera_person", "Camera Person (0/1)" )
        , ( "egg_count", "Egg count" )
        , ( "battery_remaining_ah", "Battery Remaining (Ah)" )
        , ( "battery_capacity_ah", "Battery Design Capacity (Ah)" )
        , ( "battery_full_capacity_ah", "Battery Full Capacity (Ah)" )
        , ( "battery_cycles", "Battery Cycles" )
        , ( "cell_voltage_min", "Weakest Cell (V)" )
        , ( "cell_voltage_max", "Strongest Cell (V)" )
        , ( "cell_voltage_delta", "Cell Spread (mV)" )
        , ( "bms_protection_bits", "BMS Protection (0 = none tripped)" )
        , ( "bms_charge_fet", "BMS Allows Charging (1/0)" )
        , ( "bms_discharge_fet", "BMS Allows Discharging (1/0)" )
        , ( "bms_balancing_bits", "BMS Balancing Cells (0 = none)" )
        , ( "battery_soh", "Battery Health (%)" )
        , ( "bms_charge_voltage", "BMS Charge Voltage (V)" )
        , ( "bms_low_voltage_cutoff", "BMS Low-Voltage Cut-off (V)" )
        , ( "bms_charge_current_limit", "BMS Charge Current Limit (A)" )
        , ( "bms_pack_count", "Packs Linked" )
        , ( "bms_status", "BMS Status (raw)" )
        , ( "branch_current", "Measured String Current (A)" )
        , ( "series_voltage_delta", "Difference Between Series Batteries (V)" )
        , ( "series_current_delta", "Current Difference Between Series Batteries (A)" )
        , ( "series_soc_delta", "Charge Difference Between Series Batteries (%)" )
        , ( "bank_batteries_reporting", "Batteries Reporting" )
        , ( "printer_state", "Printer State (0 idle, 1 printing, 2 paused, 3 finished, 4 failed, 5 preparing)" )
        , ( "printer_online", "Printer Online (1/0)" )
        , ( "print_progress", "Print Progress (%)" )
        , ( "print_remaining_min", "Print Time Left (min)" )
        , ( "print_layer", "Print Layer" )
        , ( "nozzle_temp", "Nozzle Temp (C)" )
        , ( "bed_temp", "Bed Temp (C)" )
        , ( "chamber_temp", "Chamber Temp (C)" )
        , ( "printer_error", "Printer Error Code (0 = none)" )
        , ( "printer_hms_count", "Printer HMS Alerts" )
        , ( "chamber_light", "Chamber Light (1/0)" )
        ]


allDigits : String -> Bool
allDigits s =
    s /= "" && String.all Char.isDigit s


{-| Per-inverter values (`<metric>_<n>`) get "<label> — inverter n".
-}
metricLabel : String -> String
metricLabel key =
    case Dict.get key metrics of
        Just l ->
            l

        Nothing ->
            let
                cell =
                    String.dropLeft (String.length "cell_voltage_") key
            in
            if String.startsWith "cell_voltage_" key && allDigits cell then
                "Cell " ++ cell ++ " Voltage (V)"

            else
                case List.reverse (String.indexes "_" key) of
                    i :: _ ->
                        let
                            base =
                                String.left i key

                            n =
                                String.dropLeft (i + 1) key
                        in
                        case ( allDigits n, Dict.get base metrics ) of
                            ( True, Just l ) ->
                                l ++ " — inverter " ++ n

                            _ ->
                                key

                    [] ->
                        key


{-| "Inverter Temp (C) — inverter 2" → "Inverter Temp — inverter 2"; unknown keys de-snake-cased.
-}
prettyMetric : String -> String
prettyMetric key =
    let
        label =
            metricLabel key
    in
    if label /= key then
        [ " (C)", " (W)", " (V)", " (A)", " (%)", " (min)" ]
            |> List.filter (\u -> String.contains u label)
            |> List.head
            |> Maybe.map (\u -> replaceFirst u "" label)
            |> Maybe.withDefault label

    else
        (if String.startsWith "tuya_" key then
            String.dropLeft 5 key

         else
            key
        )
            |> String.replace "_" " "


replaceFirst : String -> String -> String -> String
replaceFirst needle with s =
    case String.indexes needle s of
        i :: _ ->
            String.left i s ++ with ++ String.dropLeft (i + String.length needle) s

        [] ->
            s



-- ACTIONS


isCamera : String -> Bool
isCamera t =
    t == "intelbras_camera" || t == "nest_camera" || t == "onvif_camera"


hasSnapshot : String -> Bool
hasSnapshot t =
    t == "intelbras_camera" || t == "onvif_camera" || t == "bambu_printer"


hasLiveStream : String -> Bool
hasLiveStream t =
    t == "intelbras_camera" || t == "onvif_camera"


hasSettingsPanel : String -> Bool
hasSettingsPanel t =
    t == "ecoflow_delta" || t == "srne_controller"


type alias Toggle =
    { isOn : Maybe Bool
    , on : List Command
    , off : List Command
    , what : String
    }


cmd : String -> E.Value -> List Command
cmd code value =
    [ ( code, value ) ]


switch : String -> Maybe Bool -> String -> Toggle
switch code isOn what =
    { isOn = isOn, on = cmd code (E.bool True), off = cmd code (E.bool False), what = what }


deviceToggle : String -> Reads -> Maybe Toggle
deviceToggle kind r =
    let
        is1 m =
            v m r |> Maybe.map (\x -> x == 1)
    in
    if (kind == "tuya_plug" || kind == "tuya_switch") && (kind == "tuya_plug" || v "switch_state" r /= Nothing) then
        Just (switch "switch_1" (is1 "switch_state") "power")

    else if kind == "tcl_ac" then
        -- Dropped off its cloud (ac_online = 0): a command cannot reach it, so there is nothing to switch.
        if v "ac_online" r == Just 0 then
            Nothing

        else
            Just (switch "power" (is1 "ac_power") "power")

    else if kind == "bambu_printer" then
        Just (switch "light" (is1 "chamber_light") "light")

    else if kind == "srne_controller" then
        Just (switch "load" (v "load_state" r |> Maybe.map (\x -> x /= 0)) "load output")

    else
        Nothing


type alias Action =
    { key : String
    , label : String
    , commands : List Command
    , confirm : Maybe String
    }


acMin : Float
acMin =
    16


acMax : Float
acMax =
    31


num : Float -> String
num x =
    if x == toFloat (round x) then
        String.fromInt (round x)

    else
        String.fromFloat x


deviceActions : String -> Reads -> List Action
deviceActions kind r =
    case kind of
        "byd_car" ->
            [ Action "lock" "🔒 Lock" (cmd "lock" (E.bool True)) Nothing
            , Action "unlock" "🔓 Unlock" (cmd "unlock" (E.bool True)) (Just "Unlock the car?")
            ]

        "bambu_printer" ->
            let
                st =
                    v "printer_state" r
            in
            List.filterMap identity
                [ if st == Just 1 || st == Just 5 then
                    Just (Action "pause" "⏸ Pause" (cmd "pause" (E.bool True)) Nothing)

                  else
                    Nothing
                , if st == Just 2 then
                    Just (Action "resume" "▶ Resume" (cmd "resume" (E.bool True)) Nothing)

                  else
                    Nothing
                , if st == Just 1 || st == Just 2 || st == Just 5 then
                    Just (Action "stop" "⏹ Stop" (cmd "stop" (E.bool True)) (Just "Stop the print? It cannot be resumed."))

                  else
                    Nothing
                ]

        "tcl_ac" ->
            case
                if v "ac_online" r == Just 0 then
                    Nothing

                else
                    v "ac_set_temp" r
            of
                Nothing ->
                    []

                Just set ->
                    List.filterMap identity
                        [ if set > acMin then
                            Just (Action "temp-down" ("− " ++ num (set - 1) ++ "°") (cmd "temp" (E.float (set - 1))) Nothing)

                          else
                            Nothing
                        , if set < acMax then
                            Just (Action "temp-up" ("+ " ++ num (set + 1) ++ "°") (cmd "temp" (E.float (set + 1))) Nothing)

                          else
                            Nothing
                        ]

        _ ->
            []



-- STATUS


{-| Cloud-polled Tuya devices report every 30 min, so "no data" means nothing for longer than that.
-}
staleMs : Int
staleMs =
    45 * 60000


activeW : Float
activeW =
    5


type Status
    = On
    | Off
    | Idle
    | NoData


statusName : Status -> String
statusName s =
    case s of
        On ->
            "on"

        Off ->
            "off"

        Idle ->
            "idle"

        NoData ->
            "nodata"


lastReport : Reads -> Int
lastReport r =
    Dict.values r |> List.map .timestamp |> List.foldl max 0


devicePower : Reads -> Float
devicePower r =
    [ "power_consumption", "ac_output_power", "output_power", "load_power", "current_power" ]
        |> List.filterMap (\m -> v m r)
        |> List.head
        |> Maybe.withDefault 0


toFixed : Int -> Float -> String
toFixed =
    Energy.toFixed


formatWatts : Float -> String
formatWatts w =
    if abs w >= 1000 then
        toFixed 1 (w / 1000) ++ " kW"

    else
        String.fromInt (round w) ++ " W"


modeName : Maybe Float -> Maybe String
modeName m =
    case m |> Maybe.map round of
        Just 0 ->
            Just "Auto"

        Just 1 ->
            Just "Cool"

        Just 2 ->
            Just "Dry"

        Just 3 ->
            Just "Fan"

        Just 4 ->
            Just "Heat"

        _ ->
            Nothing


join : List (Maybe String) -> String
join parts =
    List.filterMap identity parts |> String.join " · "


orElse : String -> String -> String
orElse fallback s =
    if s == "" then
        fallback

    else
        s


rnd : Float -> String
rnd x =
    String.fromInt (round x)


{-| One status + short human summary per device type. `override` is an
optimistic on/off right after a command.
-}
deviceStatus : String -> Reads -> Int -> Maybe Bool -> ( Status, String )
deviceStatus kind r now override =
    let
        last =
            lastReport r

        val m =
            v m r
    in
    if kind == "label_printer" then
        ( Idle, "Bluetooth — print from this browser" )

    else if last == 0 || now - last > staleMs then
        ( NoData, "No data" )

    else if kind == "server" then
        let
            ac =
                val "on_ac"

            power =
                if val "charging" == Just 1 then
                    Just "charging"

                else if ac == Just 1 then
                    Just "on power"

                else if ac == Just 0 then
                    Just "ON BATTERY"

                else
                    Nothing
        in
        ( if ac == Just 0 then
            Off

          else
            On
        , join [ val "battery_level" |> Maybe.map (\p -> "Battery " ++ rnd p ++ "%"), power ] |> orElse "Server"
        )

    else if isCamera kind then
        if val "camera_online" == Just 0 then
            ( Off, "Offline" )

        else
            ( Idle
            , "Online"
                ++ (case val "egg_count" of
                        Just e ->
                            " · " ++ num e ++ " eggs"

                        Nothing ->
                            ""
                   )
            )

    else if kind == "tcl_ac" then
        let
            on =
                Maybe.withDefault (val "ac_power" == Just 1) override

            room =
                val "ac_room_temp" |> Maybe.map (\x -> " · room " ++ rnd x ++ "°C") |> Maybe.withDefault ""

            set =
                val "ac_set_temp" |> Maybe.map (\x -> " " ++ num x ++ "°C") |> Maybe.withDefault ""
        in
        if val "ac_online" == Just 0 then
            -- its last power/temperature values are old, so they are not shown
            ( Off, "Offline" )

        else if not on then
            ( Off, "Off" ++ room )

        else
            ( On, Maybe.withDefault "On" (modeName (val "ac_mode")) ++ set ++ room )

    else if kind == "felicity_inverter" then
        let
            out =
                val "ac_output_power"
        in
        ( if Maybe.withDefault 0 out >= activeW && out /= Nothing then
            On

          else
            Idle
        , join [ out |> Maybe.map formatWatts, val "inverter_stage_temperature" |> Maybe.map (\s -> "stage " ++ rnd s ++ "°C") ] |> orElse "Inverter"
        )

    else if kind == "bambu_printer" then
        bambuStatus val

    else if kind == "byd_car" then
        ( Idle, join [ val "car_soc" |> Maybe.map (\s -> rnd s ++ "%"), val "car_range" |> Maybe.map (\x -> rnd x ++ " km") ] |> orElse "Car" )

    else if kind == "srne_controller" then
        srneStatus val override

    else if kind == "jbd_bms" || kind == "battery_bank" || kind == "unipower_bms" then
        let
            pct =
                val "battery_soc"
                    |> Maybe.map
                        (\s ->
                            (if kind == "battery_bank" then
                                "≈"

                             else
                                ""
                            )
                                ++ rnd s
                                ++ "%"
                        )

            amps =
                val "battery_current"
        in
        if Maybe.withDefault 0 (val "bms_protection_bits") /= 0 || val "bms_discharge_fet" == Just 0 then
            ( Off, join [ Just "⚠ BMS protection tripped", pct ] )

        else
            let
                moving =
                    case amps of
                        Just a ->
                            abs a >= 0.3

                        Nothing ->
                            False

                flow =
                    case amps of
                        Just a ->
                            if not moving then
                                Nothing

                            else if a > 0 then
                                Just ("charging " ++ toFixed 1 a ++ " A")

                            else
                                Just (toFixed 1 (abs a) ++ " A out")

                        Nothing ->
                            Nothing
            in
            ( if moving then
                On

              else
                Idle
            , join [ pct, val "battery_voltage" |> Maybe.map (\b -> toFixed 2 b ++ " V"), flow ] |> orElse "Battery"
            )

    else if kind == "ecoflow_delta" || kind == "lifepo4_battery" then
        let
            out =
                case val "output_power" of
                    Just o ->
                        Just o

                    Nothing ->
                        val "ac_output_power"

            active =
                case out of
                    Just o ->
                        o >= activeW

                    Nothing ->
                        False
        in
        ( if active then
            On

          else
            Idle
        , join
            [ val "battery_soc" |> Maybe.map (\s -> rnd s ++ "%")
            , if active then
                out |> Maybe.map formatWatts

              else
                Nothing
            ]
            |> orElse "Battery"
        )

    else if kind == "virtual" then
        case val "temperature" of
            Just t ->
                ( Idle, rnd t ++ "°C" ++ (val "rain_prob_next_6h" |> Maybe.map (\p -> " · rain " ++ rnd p ++ "%") |> Maybe.withDefault "") )

            Nothing ->
                case val "expected_kwh_today" of
                    Just k ->
                        ( Idle, toFixed 1 k ++ " kWh expected" )

                    Nothing ->
                        ( Idle, "Virtual" )

    else if kind == "tuya_sensor" || (String.startsWith "tuya_" kind && val "switch_state" == Nothing && kind /= "tuya_plug") then
        case val "water_level" of
            Just l ->
                ( Idle, "Level " ++ rnd l ++ "%" )

            Nothing ->
                case val "water_ph" of
                    Just ph ->
                        ( Idle, "pH " ++ toFixed 1 ph ++ (val "water_temperature" |> Maybe.map (\t -> " · " ++ toFixed 0 t ++ "°C") |> Maybe.withDefault "") )

                    Nothing ->
                        ( Idle, "Sensor" )

    else
        let
            sw =
                case override of
                    Just o ->
                        Just o

                    Nothing ->
                        val "switch_state" |> Maybe.map (\s -> s == 1)

            p =
                devicePower r
        in
        case sw of
            Just False ->
                ( Off, "Off" )

            Just True ->
                ( On
                , "On"
                    ++ (if p >= activeW || p > 0 then
                            " · " ++ formatWatts p

                        else
                            ""
                       )
                )

            Nothing ->
                if p >= activeW then
                    ( On, formatWatts p )

                else
                    ( Idle, "Idle" )


bambuStatus : (String -> Maybe Float) -> ( Status, String )
bambuStatus val =
    if val "printer_online" == Just 0 then
        ( Off, "Offline" )

    else
        let
            st =
                val "printer_state" |> Maybe.map round

            pct =
                val "print_progress"

            leftTxt =
                val "print_remaining_min"
                    |> Maybe.map
                        (\left ->
                            if left >= 60 then
                                String.fromInt (floor (left / 60)) ++ " h " ++ String.fromInt (round (left - 60 * toFloat (floor (left / 60)))) ++ " left"

                            else
                                rnd left ++ " min left"
                        )

            layerTxt =
                case ( val "print_layer", val "print_total_layers" ) of
                    ( Just l, Just t ) ->
                        if t /= 0 then
                            Just ("layer " ++ num l ++ "/" ++ num t)

                        else
                            Nothing

                    _ ->
                        Nothing
        in
        case st of
            Just 1 ->
                ( On
                , ([ Just "Printing", pct |> Maybe.map (\p -> rnd p ++ "%") ] |> List.filterMap identity |> String.join " ")
                    ++ (List.filterMap identity [ leftTxt, layerTxt ] |> List.map (\x -> " · " ++ x) |> String.concat)
                )

            Just 5 ->
                ( On, "Preparing" )

            Just 2 ->
                ( Idle, "Paused" ++ (pct |> Maybe.map (\p -> " at " ++ rnd p ++ "%") |> Maybe.withDefault "") )

            Just 3 ->
                ( Idle, "Finished" )

            Just 4 ->
                ( Off
                , "Failed"
                    ++ (case val "printer_error" of
                            Just e ->
                                if e /= 0 then
                                    " · error " ++ toHex (round e)

                                else
                                    ""

                            Nothing ->
                                ""
                       )
                )

            _ ->
                ( Idle, "Idle" ++ (val "nozzle_temp" |> Maybe.map (\n -> " · nozzle " ++ rnd n ++ "°C") |> Maybe.withDefault "") )


toHex : Int -> String
toHex n =
    let
        digit d =
            String.slice d (d + 1) "0123456789ABCDEF"

        go x acc =
            if x < 16 then
                digit x ++ acc

            else
                go (x // 16) (digit (modBy 16 x) ++ acc)
    in
    go (abs n) ""


srneStatus : (String -> Maybe Float) -> Maybe Bool -> ( Status, String )
srneStatus val override =
    let
        bv =
            val "battery_voltage"

        faults =
            Maybe.withDefault 0 (val "fault_bits") |> round

        sys =
            val "system_voltage_detected"

        bit26 =
            modBy 2 (faults // (2 ^ 26)) == 1
    in
    case ( bv, sys ) of
        ( Just b, _ ) ->
            if b < 10 then
                ( Off, "⚠ Battery disconnected (" ++ toFixed 1 b ++ " V)" )

            else
                case sys of
                    Just s ->
                        if s > 0 && b > s * 1.5 then
                            ( Off, "⚠ Running as " ++ num s ++ " V on a " ++ toFixed 1 b ++ " V bank (lock to 24 V)" )

                        else
                            srneRest val override bit26 bv

                    Nothing ->
                        srneRest val override bit26 bv

        ( Nothing, _ ) ->
            srneRest val override bit26 bv


srneRest : (String -> Maybe Float) -> Maybe Bool -> Bool -> Maybe Float -> ( Status, String )
srneRest val override bit26 bv =
    if bit26 && (bv == Nothing || Maybe.withDefault 0 bv < 26) then
        ( Off, "⚠ Stuck — not charging (restart it)" )

    else
        let
            on =
                case override of
                    Just o ->
                        Just o

                    Nothing ->
                        val "load_state" |> Maybe.map (\s -> s /= 0)

            parts =
                join
                    [ on
                        |> Maybe.map
                            (\o ->
                                "Load "
                                    ++ (if o then
                                            "on"

                                        else
                                            "off"
                                       )
                            )
                    , val "pv_power" |> Maybe.map (\p -> "PV " ++ formatWatts p)
                    ]
        in
        ( case on of
            Just True ->
                On

            Just False ->
                Off

            Nothing ->
                Idle
        , orElse "Charger" parts
        )



-- SORTING


{-| A rough Portuguese collation key: lower case without accents.
-}
collationKey : String -> String
collationKey s =
    String.toLower s
        |> String.toList
        |> List.map
            (\c ->
                case c of
                    'á' ->
                        'a'

                    'à' ->
                        'a'

                    'â' ->
                        'a'

                    'ã' ->
                        'a'

                    'é' ->
                        'e'

                    'ê' ->
                        'e'

                    'í' ->
                        'i'

                    'ó' ->
                        'o'

                    'ô' ->
                        'o'

                    'õ' ->
                        'o'

                    'ú' ->
                        'u'

                    'ç' ->
                        'c'

                    _ ->
                        c
            )
        |> String.fromList
