module Dashboard.DevicesTest exposing (suite)

import Api exposing (Reading)
import Dict
import Expect
import Pages.Dashboard.Dates as Dates
import Pages.Dashboard.Devices as Dev exposing (Status(..))
import Test exposing (Test, describe, test)
import Time
import Ui.DashboardChart as Chart


now : Int
now =
    1800000000000


reads : List ( String, Float ) -> Dict.Dict String Reading
reads kv =
    Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = now } )) kv)


suite : Test
suite =
    describe "Dashboard devices"
        [ test "type wins over name for icons, then name, then type fallback" <|
            \_ ->
                [ Dev.deviceIcon "Galinheiro" "intelbras_camera", Dev.deviceIcon "Office AC" "tcl_ac", Dev.deviceIcon "Starlink" "tuya_plug", Dev.deviceIcon "Nível de Água" "tuya_sensor", Dev.deviceIcon "Máquina de lavar" "tuya_plug", Dev.deviceIcon "Thing" "tuya_plug", Dev.deviceIcon "Led office" "tuya_switch", Dev.deviceIcon "Placa" "virtual" ]
                    |> Expect.equal [ "📷", "❄️", "📶", "💧", "🧺", "🔌", "💡", "📟" ]
        , test "word boundaries: 'ac' only as a word" <|
            \_ -> [ Dev.deviceIcon "Ac lab" "tuya_plug", Dev.deviceIcon "Bacon" "tuya_plug" ] |> Expect.equal [ "❄️", "🔌" ]
        , test "metric labels, per-inverter suffix and pretty names" <|
            \_ ->
                [ Dev.metricLabel "inverter_temperature_1", Dev.metricLabel "cell_voltage_3", Dev.metricLabel "weird_7", Dev.prettyMetric "inverter_stage_temperature_2", Dev.prettyMetric "tuya_mini_set" ]
                    |> Expect.equal [ "Inverter Temp (C) — inverter 1", "Cell 3 Voltage (V)", "weird_7", "Inverter Power-Stage Temp — inverter 2", "mini set" ]
        , test "plug status" <|
            \_ ->
                [ Dev.deviceStatus "tuya_plug" (reads [ ( "switch_state", 1 ), ( "power_consumption", 1500 ) ]) now Nothing
                , Dev.deviceStatus "tuya_plug" (reads [ ( "switch_state", 0 ) ]) now Nothing
                , Dev.deviceStatus "tuya_plug" (reads [ ( "switch_state", 0 ) ]) now (Just True)
                , Dev.deviceStatus "tuya_plug" (reads [ ( "switch_state", 1 ) ]) (now + 46 * 60000) Nothing
                ]
                    |> Expect.equal [ ( On, "On · 1.5 kW" ), ( Off, "Off" ), ( On, "On" ), ( NoData, "No data" ) ]
        , test "camera, AC, car and inverter status" <|
            \_ ->
                [ Dev.deviceStatus "intelbras_camera" (reads [ ( "camera_online", 1 ), ( "egg_count", 4 ) ]) now Nothing
                , Dev.deviceStatus "tcl_ac" (reads [ ( "ac_power", 0 ), ( "ac_room_temp", 27 ) ]) now Nothing
                , Dev.deviceStatus "tcl_ac" (reads [ ( "ac_power", 1 ), ( "ac_set_temp", 24 ), ( "ac_mode", 1 ), ( "ac_room_temp", 27 ) ]) now Nothing
                , Dev.deviceStatus "byd_car" (reads [ ( "car_soc", 64 ), ( "car_range", 242 ) ]) now Nothing
                , Dev.deviceStatus "felicity_inverter" (reads [ ( "ac_output_power", 800 ), ( "inverter_stage_temperature", 62 ) ]) now Nothing
                ]
                    |> Expect.equal
                        [ ( Idle, "Online · 4 eggs" ), ( Off, "Off · room 27°C" ), ( On, "Cool 24°C · room 27°C" ), ( Idle, "64% · 242 km" ), ( On, "800 W · stage 62°C" ) ]
        , test "SRNE: latched stop-charging fault" <|
            \_ -> Dev.deviceStatus "srne_controller" (reads [ ( "battery_voltage", 25 ), ( "fault_bits", 67108864 ) ]) now Nothing |> Expect.equal ( Off, "⚠ Stuck — not charging (restart it)" )
        , test "an AC that dropped off its cloud: Offline, no switch, no temperature actions" <|
            \_ ->
                let
                    offline =
                        reads [ ( "ac_online", 0 ), ( "ac_power", 0 ), ( "ac_set_temp", 26 ), ( "ac_mode", 1 ), ( "ac_room_temp", 26 ) ]
                in
                ( Dev.deviceStatus "tcl_ac" offline now Nothing
                , Dev.deviceToggle "tcl_ac" offline |> Maybe.map .what
                , Dev.deviceActions "tcl_ac" offline |> List.map .key
                )
                    |> Expect.equal ( ( Off, "Offline" ), Nothing, [] )
        , test "an online AC keeps its status, switch and temperature actions" <|
            \_ ->
                let
                    online =
                        reads [ ( "ac_online", 1 ), ( "ac_power", 1 ), ( "ac_set_temp", 23 ), ( "ac_mode", 1 ), ( "ac_room_temp", 25 ) ]
                in
                ( Dev.deviceStatus "tcl_ac" online now Nothing
                , Dev.deviceToggle "tcl_ac" online |> Maybe.map .what
                , Dev.deviceActions "tcl_ac" online |> List.map .key
                )
                    |> Expect.equal ( ( On, "Cool 23°C · room 25°C" ), Just "power", [ "temp-down", "temp-up" ] )
        , test "AC temperature actions" <|
            \_ -> Dev.deviceActions "tcl_ac" (reads [ ( "ac_set_temp", 24 ) ]) |> List.map (\a -> ( a.key, a.label )) |> Expect.equal [ ( "temp-down", "− 23°" ), ( "temp-up", "+ 25°" ) ]
        , test "toggles" <|
            \_ ->
                [ Dev.deviceToggle "tuya_plug" (reads []) |> Maybe.map .what
                , Dev.deviceToggle "tuya_switch" (reads []) |> Maybe.map .what
                , Dev.deviceToggle "srne_controller" (reads [ ( "load_state", 1 ) ]) |> Maybe.map .what
                ]
                    |> Expect.equal [ Just "power", Nothing, Just "load output" ]
        , test "weekday and dates" <|
            \_ ->
                [ Dates.weekday "2026-11-29" |> String.fromInt, Dates.dateToUtcMs "1970-01-02" |> Maybe.map String.fromInt |> Maybe.withDefault "", Dates.parseDateTime Time.utc "2026-04-06 06:00:00" |> Maybe.map String.fromInt |> Maybe.withDefault "" ]
                    |> Expect.equal [ "0", "86400000", "1775455200000" ]
        , test "nice ticks like Recharts" <|
            \_ -> ( Chart.niceTicks 5 ( 0, 2000 ), Chart.niceTicks 5 ( 0, 100 ) ) |> Expect.equal ( [ 0, 500, 1000, 1500, 2000 ], [ 0, 25, 50, 75, 100 ] )
        ]
