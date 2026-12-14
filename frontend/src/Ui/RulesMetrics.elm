module Ui.RulesMetrics exposing
    ( category
    , categoryColor
    , deviceMetrics
    , isDigits
    , metricLabel
    , metricMax
    , metricOptions
    , metricUnit
    , metrics
    , shortLabel
    )

{-| Readable names for reading metrics (same list as the original rules editor
and device dialog), the metrics each device type publishes, and the helpers the
rule chips use (short label, unit, scale, colour category).
-}

import Dict


metrics : List ( String, String )
metrics =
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
    , ( "ac_power", "AC Power (1 on / 0 off)" )
    , ( "ac_room_temp", "AC Room Temp (C)" )
    , ( "ac_set_temp", "AC Set Temp (C)" )
    , ( "ac_mode", "AC Mode (0 auto, 1 cool, 2 dry, 3 fan, 4 heat)" )
    , ( "ac_fan", "AC Fan Speed (0 auto)" )
    , ( "ac_online", "AC Online (1/0)" )
    , ( "ac_eco", "AC Eco (1/0)" )
    , ( "ac_turbo", "AC Turbo (1/0)" )
    , ( "ac_sleep", "AC Sleep (1/0)" )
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


isDigits : String -> Bool
isDigits s =
    s /= "" && String.all Char.isDigit s


{-| Known label; `cell_voltage_<n>` → "Cell n Voltage (V)"; `<metric>_<n>` → "<label> — inverter n".
-}
metricLabel : String -> String
metricLabel value =
    case lookup value of
        Just l ->
            l

        Nothing ->
            let
                parts =
                    String.split "_" value

                lastPart =
                    List.reverse parts |> List.head |> Maybe.withDefault ""

                base =
                    String.join "_" (List.take (List.length parts - 1) parts)
            in
            if List.length parts >= 2 && isDigits lastPart then
                if base == "cell_voltage" then
                    "Cell " ++ lastPart ++ " Voltage (V)"

                else
                    case lookup base of
                        Just l ->
                            l ++ " — inverter " ++ lastPart

                        Nothing ->
                            value

            else
                value


lookup : String -> Maybe String
lookup v =
    metrics |> List.filter (\( k, _ ) -> k == v) |> List.head |> Maybe.map Tuple.second


{-| Dropdown entries: known metrics in list order, then the others (sorted) with a derived label.
-}
metricOptions : List String -> List ( String, String )
metricOptions allowed =
    let
        known =
            List.filter (\( v, _ ) -> List.member v allowed) metrics

        extra =
            allowed
                |> List.filter (\v -> lookup v == Nothing)
                |> dedupe
                |> List.sort
                |> List.map (\v -> ( v, metricLabel v ))
    in
    known ++ extra


dedupe : List String -> List String
dedupe =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []


{-| "Battery SOC (%)" → "Battery SOC"; "PV Power (W) — inverter 2" → "PV Power — inverter 2".
-}
shortLabel : String -> String
shortLabel name =
    let
        label =
            metricLabel name
    in
    if label == name then
        name

    else
        case String.indexes "(" label of
            i :: _ ->
                let
                    after =
                        String.dropLeft (i + 1) label
                in
                case String.indexes ")" after of
                    j :: _ ->
                        if i > 0 then
                            String.trimRight (String.left i label) ++ String.dropLeft (j + 1) after

                        else
                            label

                    [] ->
                        label

            [] ->
                label


{-| The unit inside the label's first parentheses ("Battery SOC (%)" → "%").
-}
metricUnit : String -> String
metricUnit name =
    let
        label =
            metricLabel name
    in
    if label == name then
        ""

    else
        String.indexes "(" label
            |> List.filterMap
                (\i ->
                    let
                        u =
                            String.dropLeft (i + 1) label
                                |> String.toList
                                |> takeWhile (\c -> c /= ',' && c /= ')')
                                |> String.fromList
                    in
                    if u == "" then
                        Nothing

                    else
                        Just u
                )
            |> List.head
            |> Maybe.withDefault ""


takeWhile : (a -> Bool) -> List a -> List a
takeWhile f xs =
    case xs of
        x :: rest ->
            if f x then
                x :: takeWhile f rest

            else
                []

        [] ->
            []


metricMax : String -> Float
metricMax m =
    if String.contains "soc" m || m == "load_percent" then
        100

    else if String.startsWith "rain_prob_" m || m == "cloud_cover" then
        100

    else if String.startsWith "rain_mm_" m then
        50

    else if m == "rain" then
        30

    else if m == "wind_speed" then
        120

    else if m == "storm_severity" then
        4

    else if m == "hours_to_storm" then
        72

    else if m == "weather_code" then
        99

    else if m == "expected_kwh_today" then
        30

    else if String.contains "power" m then
        5000

    else if String.contains "voltage" m then
        300

    else if String.contains "current" m then
        50

    else if String.contains "temperature" m then
        100

    else if m == "switch_state" then
        1

    else
        100


category : String -> String
category m =
    if m == "ac_room_temp" || m == "ac_set_temp" then
        "temperature"

    else if List.member m [ "ac_power", "ac_mode", "ac_fan", "ac_online", "ac_eco", "ac_turbo", "ac_sleep" ] then
        "switch"

    else if String.startsWith "pv_" m || m == "expected_kwh_today" then
        "solar"

    else if String.startsWith "battery_" m then
        "battery"

    else if String.startsWith "rain_" m || List.member m [ "rain", "cloud_cover", "wind_speed", "weather_code", "storm_severity", "hours_to_storm" ] then
        "weather"

    else if String.contains "grid" m || String.contains "ac_output" m || String.contains "total_output" m || m == "load_percent" then
        "grid"

    else if String.contains "gen_" m || m == "smart_load_power" || m == "ct_power" then
        "generator"

    else if m == "input_power" || m == "output_power" then
        "ecoflow"

    else if m == "switch_state" || m == "power_consumption" then
        "switch"

    else if String.contains "temperature" m then
        "temperature"

    else
        "grid"


categoryColor : String -> String
categoryColor c =
    case c of
        "solar" ->
            "#f59e0b"

        "battery" ->
            "#22c55e"

        "grid" ->
            "#3b82f6"

        "generator" ->
            "#f97316"

        "ecoflow" ->
            "#06b6d4"

        "switch" ->
            "#a855f7"

        "temperature" ->
            "#ef4444"

        "weather" ->
            "#0ea5e9"

        _ ->
            "#94a3b8"


{-| Metrics a device is expected to publish: by id for the virtual devices
(weather, solar-forecast), else by type. Observed readings add to these.
-}
deviceMetrics : String -> Maybe String -> List String
deviceMetrics deviceId deviceType =
    case deviceId of
        "weather" ->
            [ "cloud_cover", "temperature", "rain", "wind_speed", "weather_code", "storm_severity", "hours_to_storm", "rain_prob_next_1h", "rain_prob_next_6h", "rain_prob_next_10h", "rain_prob_next_24h", "rain_mm_next_24h", "rain_prob_tomorrow", "rain_mm_tomorrow" ]

        "solar-forecast" ->
            [ "expected_kwh_today" ]

        _ ->
            case deviceType of
                Just "felicity_inverter" ->
                    [ "pv_power", "pv_voltage", "pv_current", "battery_soc", "battery_voltage", "battery_charge_current", "battery_power", "battery_charge_power", "battery_discharge_power", "grid_voltage", "grid_frequency", "ac_output_power", "ac_output_voltage", "ac_output_frequency", "grid_input_power", "grid_meter_power", "load_percent", "inverter_temperature", "inverter_stage_temperature", "battery_current", "gen_power", "smart_load_power", "ct_power", "total_output_power" ]

                Just "srne_controller" ->
                    [ "battery_soc", "battery_voltage", "battery_charge_current", "battery_charge_power", "battery_temperature", "inverter_temperature", "pv_voltage", "pv_current", "pv_power", "load_voltage", "load_current", "load_power", "load_state", "generation_today_wh", "consumption_today_wh", "charging_state", "fault_bits" ]

                Just "ecoflow_delta" ->
                    [ "battery_soc", "battery_voltage", "battery_charge_current", "input_power", "output_power", "pv_voltage", "pv_current", "pv_power", "grid_voltage", "ac_output_power" ]

                Just "tuya_switch" ->
                    [ "switch_state", "power_consumption", "grid_voltage" ]

                Just "tuya_plug" ->
                    [ "switch_state", "power_consumption", "grid_voltage" ]

                Just "tuya_sensor" ->
                    [ "switch_state", "power_consumption", "grid_voltage", "water_level", "water_depth" ]

                Just "intelbras_camera" ->
                    [ "camera_online", "camera_motion" ]

                Just "jbd_bms" ->
                    [ "battery_soc", "battery_voltage", "battery_current", "battery_power", "battery_remaining_ah", "battery_temperature", "cell_voltage_min", "cell_voltage_max", "cell_voltage_delta", "bms_protection_bits", "bms_charge_fet", "bms_discharge_fet", "battery_cycles", "battery_capacity_ah", "battery_full_capacity_ah", "bms_balancing_bits" ]

                Just "unipower_bms" ->
                    [ "battery_soc", "battery_voltage", "battery_current", "battery_power", "battery_temperature", "battery_remaining_ah", "battery_soh", "bms_pack_count", "bms_charge_current_limit", "bms_charge_voltage", "bms_low_voltage_cutoff", "battery_capacity_ah", "bms_status" ]

                Just "battery_bank" ->
                    [ "battery_soc", "battery_voltage", "battery_current", "battery_power", "battery_remaining_ah", "battery_temperature", "bank_batteries_reporting", "bms_protection_bits", "cell_voltage_min", "cell_voltage_max", "cell_voltage_delta", "series_voltage_delta", "series_current_delta", "series_soc_delta", "branch_current" ]

                Just "bambu_printer" ->
                    [ "printer_state", "printer_online", "print_progress", "print_remaining_min", "print_layer", "nozzle_temp", "bed_temp", "chamber_temp", "printer_error", "printer_hms_count", "chamber_light" ]

                Just "nest_camera" ->
                    [ "camera_online", "camera_motion", "camera_person" ]

                Just "tcl_ac" ->
                    [ "ac_power", "ac_room_temp", "ac_set_temp", "ac_mode", "ac_fan", "ac_online", "ac_eco", "ac_turbo", "ac_sleep" ]

                _ ->
                    []
