module Ui.DeviceActions exposing
    ( Model, Msg, init, update, subscriptions
    , switch, dialog, open, close, openId, errorOf
    , Command, Toggle, Action, Status(..), Reads
    , deviceToggle, deviceActions, deviceStatus, lastReport, devicePower, formatWatts
    , hasSnapshot, hasLiveStream, hasSettingsPanel, isCamera, isActionable
    , deviceIcon, deviceTypeLabel, metricLabel, prettyMetric, fixed, jsRound
    )

{-| What a user can do with each device, shared by every page that shows
devices (React `components/DeviceActions.tsx` + `utils/device-actions.ts`).

A page keeps one `Model` (optimistic switch state, busy/error per device and
the open dialog), forwards `Msg`s to `update`, and renders `switch` on rows /
tiles and `dialog` once at the end of the page:

    DeviceActions.switch DaMsg shared model.actions device
    DeviceActions.dialog DaMsg shared model.actions

Open the dialog with `DeviceActions.open deviceId model.actions`.

-}

import Pages.Settings.TelegramSendPanel as TelegramSendPanel
import Api exposing (Device, Reading)
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, img, span, text)
import Html.Attributes exposing (attribute, class, href, src, style, target)
import Html.Events exposing (onClick, stopPropagationOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Ports
import Process
import Shared exposing (Effect, Shared, testid)
import Task
import Time
import TimeFmt



-- PURE LOGIC (assistant-core device-status.ts)


type alias Reads =
    Dict String Reading


type alias Command =
    { code : String, value : E.Value }


type alias Toggle =
    { isOn : Maybe Bool
    , on : List Command
    , off : List Command
    , what : String
    }


type alias Action =
    { key : String
    , label : String
    , commands : List Command
    , confirm : Maybe String
    }


val : String -> Reads -> Maybe Float
val m r =
    Dict.get m r |> Maybe.map .value


cmd : String -> Bool -> Command
cmd code b =
    { code = code, value = E.bool b }


isCamera : String -> Bool
isCamera t =
    List.member t [ "intelbras_camera", "nest_camera", "onvif_camera" ]


hasSnapshot : String -> Bool
hasSnapshot t =
    List.member t [ "intelbras_camera", "onvif_camera", "bambu_printer" ]


hasLiveStream : String -> Bool
hasLiveStream t =
    List.member t [ "intelbras_camera", "onvif_camera" ]


hasSettingsPanel : String -> Bool
hasSettingsPanel t =
    t == "ecoflow_delta" || t == "srne_controller"


{-| The AC's target temperature for its − / + buttons; none while it is offline.
-}
acSetTemp : Maybe Float -> Maybe Float -> Maybe Float
acSetTemp online set =
    if online == Just 0 then
        Nothing

    else
        set


{-| The main on/off of a device, when it has one.
-}
deviceToggle : String -> Reads -> Maybe Toggle
deviceToggle t r =
    let
        state m isOn =
            val m r |> Maybe.map isOn
    in
    if (t == "tuya_plug" || t == "tuya_switch") && (t == "tuya_plug" || val "switch_state" r /= Nothing) then
        Just { isOn = state "switch_state" (\s -> s == 1), on = [ cmd "switch_1" True ], off = [ cmd "switch_1" False ], what = "power" }

    else if t == "tcl_ac" then
        -- Dropped off its cloud (ac_online = 0): a command cannot reach it, so there is nothing to switch.
        if val "ac_online" r == Just 0 then
            Nothing

        else
            Just { isOn = state "ac_power" (\s -> s == 1), on = [ cmd "power" True ], off = [ cmd "power" False ], what = "power" }

    else if t == "bambu_printer" then
        Just { isOn = state "chamber_light" (\s -> s == 1), on = [ cmd "light" True ], off = [ cmd "light" False ], what = "light" }

    else if t == "srne_controller" then
        Just { isOn = state "load_state" (\s -> s /= 0), on = [ cmd "load" True ], off = [ cmd "load" False ], what = "load output" }

    else
        Nothing


{-| Extra one-shot actions beyond the main toggle.
-}
deviceActions : String -> Reads -> List Action
deviceActions t r =
    if t == "byd_car" then
        [ { key = "lock", label = "🔒 Lock", commands = [ cmd "lock" True ], confirm = Nothing }
        , { key = "unlock", label = "🔓 Unlock", commands = [ cmd "unlock" True ], confirm = Just "Unlock the car?" }
        ]

    else if t == "bambu_printer" then
        let
            st =
                val "printer_state" r
        in
        List.filterMap identity
            [ if st == Just 1 || st == Just 5 then
                Just { key = "pause", label = "⏸ Pause", commands = [ cmd "pause" True ], confirm = Nothing }

              else
                Nothing
            , if st == Just 2 then
                Just { key = "resume", label = "▶ Resume", commands = [ cmd "resume" True ], confirm = Nothing }

              else
                Nothing
            , if st == Just 1 || st == Just 2 || st == Just 5 then
                Just { key = "stop", label = "⏹ Stop", commands = [ cmd "stop" True ], confirm = Just "Stop the print? It cannot be resumed." }

              else
                Nothing
            ]

    else if t == "tcl_ac" then
        case acSetTemp (val "ac_online" r) (val "ac_set_temp" r) of
            Nothing ->
                []

            Just set ->
                List.filterMap identity
                    [ if set > 16 then
                        Just { key = "temp-down", label = "− " ++ String.fromFloat (set - 1) ++ "°", commands = [ { code = "temp", value = E.float (set - 1) } ], confirm = Nothing }

                      else
                        Nothing
                    , if set < 31 then
                        Just { key = "temp-up", label = "+ " ++ String.fromFloat (set + 1) ++ "°", commands = [ { code = "temp", value = E.float (set + 1) } ], confirm = Nothing }

                      else
                        Nothing
                    ]

    else
        []


isActionable : String -> Reads -> Bool
isActionable t r =
    deviceToggle t r /= Nothing || not (List.isEmpty (deviceActions t r)) || hasSnapshot t || hasSettingsPanel t || t == "label_printer"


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


lastReport : Reads -> Int
lastReport r =
    Dict.values r |> List.map .timestamp |> List.foldl max 0


devicePower : Reads -> Float
devicePower r =
    [ "power_consumption", "ac_output_power", "output_power", "load_power", "current_power" ]
        |> List.filterMap (\m -> val m r)
        |> List.head
        |> Maybe.withDefault 0


{-| JavaScript's Math.round (halves go up).
-}
jsRound : Float -> Int
jsRound x =
    floor (x + 0.5)


{-| Number.prototype.toFixed.
-}
fixed : Int -> Float -> String
fixed decimals x =
    let
        factor =
            10 ^ decimals

        n =
            round (abs x * toFloat factor)

        sign =
            if x < 0 && n /= 0 then
                "-"

            else
                ""

        whole =
            n // factor

        frac =
            modBy factor n
    in
    if decimals <= 0 then
        sign ++ String.fromInt n

    else
        sign ++ String.fromInt whole ++ "." ++ String.padLeft decimals '0' (String.fromInt frac)


formatWatts : Float -> String
formatWatts w =
    if abs w >= 1000 then
        fixed 1 (w / 1000) ++ " kW"

    else
        String.fromInt (jsRound w) ++ " W"


num : Float -> String
num x =
    String.fromFloat x


joinSome : String -> List (Maybe String) -> String
joinSome sep parts =
    List.filterMap identity parts |> String.join sep


orElse : String -> String -> String
orElse fallback s =
    if s == "" then
        fallback

    else
        s


{-| One status + short human summary per device type. The override is an
optimistic on/off right after a command.
-}
deviceStatus : String -> Reads -> Int -> Maybe Bool -> { status : Status, text : String }
deviceStatus t r now switchOverride =
    let
        last =
            lastReport r

        v m =
            val m r

        pctOf x =
            String.fromInt (jsRound x) ++ "%"
    in
    if t == "label_printer" then
        { status = Idle, text = "Bluetooth — print from this browser" }

    else if last == 0 || now - last > staleMs then
        { status = NoData, text = "No data" }

    else if t == "server" then
        let
            ac =
                v "on_ac"

            power =
                if v "charging" == Just 1 then
                    Just "charging"

                else if ac == Just 1 then
                    Just "on power"

                else if ac == Just 0 then
                    Just "ON BATTERY"

                else
                    Nothing
        in
        { status =
            if ac == Just 0 then
                Off

            else
                On
        , text = joinSome " · " [ v "battery_level" |> Maybe.map (\p -> "Battery " ++ pctOf p), power ] |> orElse "Server"
        }

    else if isCamera t then
        if v "camera_online" == Just 0 then
            { status = Off, text = "Offline" }

        else
            { status = Idle
            , text =
                "Online"
                    ++ (case v "egg_count" of
                            Just e ->
                                " · " ++ num e ++ " eggs"

                            Nothing ->
                                ""
                       )
            }

    else if t == "tcl_ac" then
        let
            on =
                Maybe.withDefault (v "ac_power" == Just 1) switchOverride

            room =
                v "ac_room_temp" |> Maybe.map (\x -> " · room " ++ String.fromInt (jsRound x) ++ "°C") |> Maybe.withDefault ""

            set =
                v "ac_set_temp" |> Maybe.map (\x -> " " ++ num x ++ "°C") |> Maybe.withDefault ""

            mode =
                v "ac_mode" |> Maybe.andThen (\m -> List.drop (round m) [ "Auto", "Cool", "Dry", "Fan", "Heat" ] |> List.head)
        in
        if v "ac_online" == Just 0 then
            -- its last power/temperature values are old, so they are not shown
            { status = Off, text = "Offline" }

        else if not on then
            { status = Off, text = "Off" ++ room }

        else
            { status = On, text = Maybe.withDefault "On" mode ++ set ++ room }

    else if t == "felicity_inverter" then
        let
            out =
                v "ac_output_power"
        in
        { status =
            if Maybe.withDefault 0 out >= activeW && out /= Nothing then
                On

            else
                Idle
        , text = joinSome " · " [ Maybe.map formatWatts out, v "inverter_stage_temperature" |> Maybe.map (\s -> "stage " ++ String.fromInt (jsRound s) ++ "°C") ] |> orElse "Inverter"
        }

    else if t == "bambu_printer" then
        if v "printer_online" == Just 0 then
            { status = Off, text = "Offline" }

        else
            let
                st =
                    v "printer_state"

                pct =
                    v "print_progress"

                leftTxt =
                    v "print_remaining_min"
                        |> Maybe.map
                            (\left ->
                                if left >= 60 then
                                    String.fromInt (floor (left / 60)) ++ " h " ++ String.fromInt (jsRound (left - 60 * toFloat (floor (left / 60)))) ++ " left"

                                else
                                    String.fromInt (jsRound left) ++ " min left"
                            )

                layerTxt =
                    case ( v "print_layer", v "print_total_layers" ) of
                        ( Just l, Just tot ) ->
                            if tot /= 0 then
                                Just ("layer " ++ num l ++ "/" ++ num tot)

                            else
                                Nothing

                        _ ->
                            Nothing
            in
            if st == Just 1 then
                { status = On
                , text =
                    joinSome " " [ Just "Printing", Maybe.map pctOf pct ]
                        ++ (List.filterMap identity [ leftTxt, layerTxt ] |> List.map (\x -> " · " ++ x) |> String.concat)
                }

            else if st == Just 5 then
                { status = On, text = "Preparing" }

            else if st == Just 2 then
                { status = Idle, text = "Paused" ++ (pct |> Maybe.map (\p -> " at " ++ pctOf p) |> Maybe.withDefault "") }

            else if st == Just 3 then
                { status = Idle, text = "Finished" }

            else if st == Just 4 then
                { status = Off
                , text =
                    "Failed"
                        ++ (case v "printer_error" of
                                Just e ->
                                    if e /= 0 then
                                        " · error " ++ String.toUpper (toHex (round e))

                                    else
                                        ""

                                Nothing ->
                                    ""
                           )
                }

            else
                { status = Idle, text = "Idle" ++ (v "nozzle_temp" |> Maybe.map (\n -> " · nozzle " ++ String.fromInt (jsRound n) ++ "°C") |> Maybe.withDefault "") }

    else if t == "byd_car" then
        { status = Idle
        , text = joinSome " · " [ v "car_soc" |> Maybe.map pctOf, v "car_range" |> Maybe.map (\x -> String.fromInt (jsRound x) ++ " km") ] |> orElse "Car"
        }

    else if t == "srne_controller" then
        let
            bv =
                v "battery_voltage"

            faults =
                v "fault_bits" |> Maybe.withDefault 0 |> round

            sys =
                v "system_voltage_detected"

            stuck =
                (modBy 2 (faults // (2 ^ 26)) == 1) && (bv == Nothing || Maybe.withDefault 0 bv < 26)
        in
        case bv of
            Just b ->
                if b < 10 then
                    { status = Off, text = "⚠ Battery disconnected (" ++ fixed 1 b ++ " V)" }

                else
                    case sys of
                        Just s ->
                            if s > 0 && b > s * 1.5 then
                                { status = Off, text = "⚠ Running as " ++ num s ++ " V on a " ++ fixed 1 b ++ " V bank (lock to 24 V)" }

                            else
                                srneRest stuck r switchOverride

                        Nothing ->
                            srneRest stuck r switchOverride

            Nothing ->
                srneRest stuck r switchOverride

    else if t == "jbd_bms" || t == "battery_bank" || t == "unipower_bms" then
        let
            pct =
                v "battery_soc"
                    |> Maybe.map
                        (\s ->
                            (if t == "battery_bank" then
                                "≈"

                             else
                                ""
                            )
                                ++ pctOf s
                        )

            amps =
                v "battery_current"
        in
        if Maybe.withDefault 0 (v "bms_protection_bits") /= 0 || v "bms_discharge_fet" == Just 0 then
            { status = Off, text = joinSome " · " [ Just "⚠ BMS protection tripped", pct ] }

        else
            let
                moving =
                    case amps of
                        Just a ->
                            abs a >= 0.3

                        Nothing ->
                            False

                flow =
                    case ( moving, amps ) of
                        ( True, Just a ) ->
                            if a > 0 then
                                Just ("charging " ++ fixed 1 a ++ " A")

                            else
                                Just (fixed 1 (abs a) ++ " A out")

                        _ ->
                            Nothing
            in
            { status =
                if moving then
                    On

                else
                    Idle
            , text = joinSome " · " [ pct, v "battery_voltage" |> Maybe.map (\b -> fixed 2 b ++ " V"), flow ] |> orElse "Battery"
            }

    else if t == "ecoflow_delta" || t == "lifepo4_battery" then
        let
            out =
                case v "output_power" of
                    Just o ->
                        Just o

                    Nothing ->
                        v "ac_output_power"

            active =
                case out of
                    Just o ->
                        o >= activeW

                    Nothing ->
                        False
        in
        { status =
            if active then
                On

            else
                Idle
        , text =
            joinSome " · "
                [ v "battery_soc" |> Maybe.map pctOf
                , if active then
                    Maybe.map formatWatts out

                  else
                    Nothing
                ]
                |> orElse "Battery"
        }

    else if t == "virtual" then
        case v "temperature" of
            Just temp ->
                { status = Idle, text = String.fromInt (jsRound temp) ++ "°C" ++ (v "rain_prob_next_6h" |> Maybe.map (\p -> " · rain " ++ pctOf p) |> Maybe.withDefault "") }

            Nothing ->
                case v "expected_kwh_today" of
                    Just k ->
                        { status = Idle, text = fixed 1 k ++ " kWh expected" }

                    Nothing ->
                        { status = Idle, text = "Virtual" }

    else if t == "tuya_sensor" || (String.startsWith "tuya_" t && v "switch_state" == Nothing && t /= "tuya_plug") then
        case v "water_level" of
            Just l ->
                { status = Idle, text = "Level " ++ pctOf l }

            Nothing ->
                case v "water_ph" of
                    Just ph ->
                        { status = Idle, text = "pH " ++ fixed 1 ph ++ (v "water_temperature" |> Maybe.map (\w -> " · " ++ fixed 0 w ++ "°C") |> Maybe.withDefault "") }

                    Nothing ->
                        { status = Idle, text = "Sensor" }

    else
        let
            sw =
                case switchOverride of
                    Just o ->
                        Just o

                    Nothing ->
                        v "switch_state" |> Maybe.map (\s -> s == 1)

            p =
                devicePower r
        in
        case sw of
            Just False ->
                { status = Off, text = "Off" }

            Just True ->
                { status = On
                , text =
                    "On"
                        ++ (if p >= activeW || p > 0 then
                                " · " ++ formatWatts p

                            else
                                ""
                           )
                }

            Nothing ->
                if p >= activeW then
                    { status = On, text = formatWatts p }

                else
                    { status = Idle, text = "Idle" }


srneRest : Bool -> Reads -> Maybe Bool -> { status : Status, text : String }
srneRest stuck r switchOverride =
    if stuck then
        { status = Off, text = "⚠ Stuck — not charging (restart it)" }

    else
        let
            on =
                case switchOverride of
                    Just o ->
                        Just o

                    Nothing ->
                        val "load_state" r |> Maybe.map (\s -> s /= 0)

            parts =
                joinSome " · "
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
                    , val "pv_power" r |> Maybe.map (\pv -> "PV " ++ formatWatts pv)
                    ]
        in
        { status =
            case on of
                Just True ->
                    On

                Just False ->
                    Off

                Nothing ->
                    Idle
        , text = orElse "Charger" parts
        }


toHex : Int -> String
toHex n =
    let
        digit d =
            String.slice d (d + 1) "0123456789abcdef"
    in
    if n < 16 then
        digit n

    else
        toHex (n // 16) ++ digit (modBy 16 n)



-- ICONS AND LABELS (utils/device-icons.ts, metric-labels.ts)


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
    Char.isAlphaNum c || c == '_'


{-| `\bw\b` of a JavaScript regex.
-}
word : String -> String -> Bool
word w n =
    String.indexes w n
        |> List.any
            (\i ->
                let
                    before =
                        String.slice (i - 1) i n |> String.toList |> List.head

                    after =
                        String.slice (i + String.length w) (i + String.length w + 1) n |> String.toList |> List.head

                    boundary c =
                        case c of
                            Nothing ->
                                True

                            Just ch ->
                                not (isWordChar ch)
                in
                (i == 0 || boundary before) && boundary after
            )


{-| `w\b`: the word ends there.
-}
endsWord : String -> String -> Bool
endsWord w n =
    String.indexes w n
        |> List.any
            (\i ->
                case String.slice (i + String.length w) (i + String.length w + 1) n |> String.toList |> List.head of
                    Nothing ->
                        True

                    Just ch ->
                        not (isWordChar ch)
            )


{-| `a.?b` -}
gap : String -> String -> String -> Bool
gap x y n =
    String.contains (x ++ y) n
        || (String.indexes x n |> List.any (\i -> String.slice (i + String.length x + 1) (i + String.length x + 1 + String.length y) n == y && String.length n >= i + String.length x + 1 + String.length y))


any : List String -> String -> Bool
any ws n =
    List.any (\w -> String.contains w n) ws


nameIcons : List ( String -> Bool, String )
nameIcons =
    [ ( \n -> word "ac" n || gap "air" "con" n || gap "ar" "condicionado" n, "❄️" )
    , ( any [ "aquec", "heat", "warm" ], "🔥" )
    , ( \n -> endsWord "fan" n || String.contains "ventil" n, "🌀" )
    , ( any [ "fridge", "refrigerat", "freezer", "geladeira" ], "❄️" )
    , ( any [ "nivel", "nível", "tanque", "water level", "cistern", "tank" ], "💧" )
    , ( \n -> word "ph" n || any [ "tester", "quality", "qualidade" ] n, "🧪" )
    , ( any [ "bomba", "bamba", "pump" ], "🌀" )
    , ( any [ "pool", "swim", "piscina" ], "🏊" )
    , ( any [ "irrigat", "sprinkl", "garden", "jardim" ], "🌱" )
    , ( any [ "lavar", "wash", "laundry", "lava-lou", "lavalou" ], "🧺" )
    , ( any [ "dryer", "secadora" ], "🌬️" )
    , ( any [ "oven", "stove", "forno", "fogao", "fogão" ], "🍳" )
    , ( any [ "coffee", "kettle", "cafe", "café" ], "☕" )
    , ( any [ "churras", "grill", "bbq" ], "🍖" )
    , ( \n -> word "led" n || any [ "luz", "light", "lamp", "lâmp", "bulb", "refletor", "ilumin" ] n, "💡" )
    , ( any [ "starlink", "wi-fi", "wifi", "network", "rede", "router", "internet" ], "📶" )
    , ( \n -> word "tv" n || any [ "television", "monitor", "screen" ] n, "📺" )
    , ( any [ "speaker", "sound", "music" ], "🔊" )
    , ( \n -> word "ev" n || any [ "charger", "carreg" ] n, "🔌" )
    , ( any [ "medidor", "meter", "consumo", "consumption" ], "📊" )
    , ( any [ "inverter", "inversor" ], "⚡" )
    , ( any [ "battery", "bater", "ecoflow" ], "🔋" )
    , ( any [ "forecast", "previs" ], "🔆" )
    , ( \n -> word "pv" n || any [ "solar", "panel" ] n, "☀️" )
    , ( any [ "weather", "clima", "tempo" ], "🌤️" )
    , ( any [ "sensor", "temp", "humid" ], "🌡️" )
    , ( any [ "motion", "presen" ], "👀" )
    , ( any [ "smoke", "gas", "alarm", "siren" ], "🚨" )
    , ( \n -> word "cam" n || any [ "camera", "câmera" ] n, "📷" )
    , ( any [ "gate", "garage", "door", "lock", "portao", "portão" ], "🚪" )
    , ( any [ "robot", "vacuum" ], "🤖" )
    ]


deviceIcon : String -> String -> String
deviceIcon name t =
    case typeFirst t of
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
                    case t of
                        "tuya_switch" ->
                            "💡"

                        "tuya_plug" ->
                            "🔌"

                        "tuya_sensor" ->
                            "🌡️"

                        "virtual" ->
                            "📟"

                        _ ->
                            if String.startsWith "tuya_" t then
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


lookupMetric : String -> Maybe String
lookupMetric k =
    List.filter (\( m, _ ) -> m == k) metrics |> List.head |> Maybe.map Tuple.second


allDigits : String -> Bool
allDigits s =
    s /= "" && String.all Char.isDigit s


{-| Readable name of a reading metric (per-inverter `<metric>_<n>` included).
-}
metricLabel : String -> String
metricLabel k =
    case lookupMetric k of
        Just l ->
            l

        Nothing ->
            let
                cellN =
                    String.dropLeft (String.length "cell_voltage_") k
            in
            if String.startsWith "cell_voltage_" k && allDigits cellN then
                "Cell " ++ cellN ++ " Voltage (V)"

            else
                case List.reverse (String.indexes "_" k) |> List.head of
                    Just i ->
                        let
                            base =
                                String.left i k

                            n =
                                String.dropLeft (i + 1) k
                        in
                        case ( allDigits n, lookupMetric base ) of
                            ( True, Just l ) ->
                                l ++ " — inverter " ++ n

                            _ ->
                                k

                    Nothing ->
                        k


{-| "Inverter Temp (C) — inverter 2" → "Inverter Temp — inverter 2"; unknown keys de-snake-cased.
-}
prettyMetric : String -> String
prettyMetric k =
    let
        label =
            metricLabel k
    in
    if label /= k then
        firstUnitOnly label

    else
        (if String.startsWith "tuya_" k then
            String.dropLeft 5 k

         else
            k
        )
            |> String.replace "_" " "


{-| The original removes only the first unit in parentheses. -}
firstUnitOnly : String -> String
firstUnitOnly label =
    let
        candidates =
            [ "C", "W", "V", "A", "%", "min" ]
                |> List.filterMap
                    (\u ->
                        String.indexes (" (" ++ u ++ ")") label |> List.head |> Maybe.map (\i -> ( i, u ))
                    )
                |> List.sortBy Tuple.first
    in
    case candidates of
        ( i, u ) :: _ ->
            String.left i label ++ String.dropLeft (i + String.length u + 3) label

        [] ->
            label



-- COMPONENT


type alias Pending =
    { deviceId : String, key : String, commands : List Command, setOverride : Maybe Bool }


type alias Model =
    { overrides : Dict String ( Bool, Int )
    , busy : Dict String String
    , errors : Dict String String
    , ok : Dict String ( String, Int )
    , seq : Int
    , pending : Maybe Pending
    , openId : Maybe String
    , live : Bool
    , snapTs : Int
    , telegram : Maybe TelegramSendPanel.Model
    }


init : Model
init =
    { overrides = Dict.empty
    , busy = Dict.empty
    , errors = Dict.empty
    , ok = Dict.empty
    , seq = 0
    , pending = Nothing
    , openId = Nothing
    , live = False
    , snapTs = 0
    , telegram = Nothing
    }


open : String -> Model -> Model
open id m =
    { m | openId = Just id, live = False }


close : Model -> Model
close m =
    { m | openId = Nothing, live = False, telegram = Nothing }


openId : Model -> Maybe String
openId m =
    m.openId


type Msg
    = Run String String (List Command) (Maybe String) (Maybe Bool)
    | Confirmed ( String, Bool )
    | Sent Pending (Result Http.Error ())
    | ClearOk String Int
    | Close
    | ToggleLive
    | OpenTelegram
    | CloseTelegram
    | TelegramMsg TelegramSendPanel.Msg
    | RefreshSnap
    | SnapTick Time.Posix
    | GotNow Int
    | NoOp


confirmPrefix : String
confirmPrefix =
    "device-actions:"


send : Pending -> Cmd Msg
send p =
    Api.sendJson "POST"
        ("/api/devices/" ++ p.deviceId ++ "/command")
        (E.object [ ( "commands", E.list (\c -> E.object [ ( "code", E.string c.code ), ( "value", c.value ) ]) p.commands ) ])
        (D.succeed ())
        (Sent p)


start : Pending -> Model -> ( Model, Cmd Msg )
start p m =
    ( { m | busy = Dict.insert p.deviceId p.key m.busy, errors = Dict.remove p.deviceId m.errors, ok = Dict.remove p.deviceId m.ok, pending = Nothing }, send p )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update shared msg m =
    case msg of
        Run deviceId key commands confirmText setOverride ->
            let
                p =
                    { deviceId = deviceId, key = key, commands = commands, setOverride = setOverride }
            in
            case confirmText of
                Just text ->
                    ( { m | pending = Just p }, Ports.confirmDialog ( confirmPrefix ++ deviceId ++ ":" ++ key, text ), [] )

                Nothing ->
                    let
                        ( m2, c ) =
                            start p m
                    in
                    ( m2, c, [] )

        Confirmed ( id, yes ) ->
            case m.pending of
                Just p ->
                    if id == confirmPrefix ++ p.deviceId ++ ":" ++ p.key then
                        if yes then
                            let
                                ( m2, c ) =
                                    start p m
                            in
                            ( m2, c, [] )

                        else
                            ( { m | pending = Nothing }, Cmd.none, [] )

                    else
                        ( m, Cmd.none, [] )

                Nothing ->
                    ( m, Cmd.none, [] )

        Sent p (Ok ()) ->
            let
                stamp =
                    Api.metric p.deviceId (switchMetric p.deviceId shared) shared.readings |> Maybe.map .timestamp |> Maybe.withDefault 0

                seq =
                    m.seq + 1
            in
            ( { m
                | busy = Dict.remove p.deviceId m.busy
                , overrides =
                    case p.setOverride of
                        Just on ->
                            Dict.insert p.deviceId ( on, stamp ) m.overrides

                        Nothing ->
                            m.overrides
                , ok = Dict.insert p.deviceId ( p.key, seq ) m.ok
                , seq = seq
              }
            , Process.sleep 2500 |> Task.perform (\_ -> ClearOk p.deviceId seq)
            , []
            )

        Sent p (Err e) ->
            ( { m | busy = Dict.remove p.deviceId m.busy, errors = Dict.insert p.deviceId (commandError e) m.errors }, Cmd.none, [] )

        ClearOk id seq ->
            case Dict.get id m.ok of
                Just ( _, s ) ->
                    if s == seq then
                        ( { m | ok = Dict.remove id m.ok }, Cmd.none, [] )

                    else
                        ( m, Cmd.none, [] )

                Nothing ->
                    ( m, Cmd.none, [] )

        Close ->
            ( close m, Cmd.none, [] )

        ToggleLive ->
            ( { m | live = not m.live }, Cmd.none, [] )

        OpenTelegram ->
            let
                ( panel, panelCmd ) =
                    TelegramSendPanel.init m.openId
            in
            ( { m | telegram = Just panel }, Cmd.map TelegramMsg panelCmd, [] )

        CloseTelegram ->
            ( { m | telegram = Nothing }, Cmd.none, [] )

        TelegramMsg tm ->
            case m.telegram of
                Just panel ->
                    let
                        ( p2, panelCmd ) =
                            TelegramSendPanel.update shared tm panel
                    in
                    ( { m | telegram = Just p2 }, Cmd.map TelegramMsg panelCmd, [] )

                Nothing ->
                    ( m, Cmd.none, [] )

        RefreshSnap ->
            ( m, Task.perform (Time.posixToMillis >> GotNow) Time.now, [] )

        SnapTick p ->
            ( { m | snapTs = Time.posixToMillis p }, Cmd.none, [] )

        GotNow t ->
            ( { m | snapTs = t }, Cmd.none, [] )

        NoOp ->
            ( m, Cmd.none, [] )


commandError : Http.Error -> String
commandError e =
    case e of
        Http.BadBody m ->
            if String.isEmpty m then
                "Command failed"

            else
                m

        _ ->
            Api.errorMessage e


switchMetric : String -> Shared -> String
switchMetric deviceId shared =
    case List.filter (\d -> d.id == deviceId) shared.devices |> List.head |> Maybe.map .kind of
        Just "tcl_ac" ->
            "ac_power"

        Just "bambu_printer" ->
            "chamber_light"

        Just "srne_controller" ->
            "load_state"

        _ ->
            "switch_state"


subscriptions : Model -> Sub Msg
subscriptions m =
    Sub.batch
        [ case m.pending of
            Just _ ->
                Ports.confirmAnswer Confirmed

            Nothing ->
                Sub.none
        , case m.openId of
            Just _ ->
                if m.live then
                    Sub.none

                else
                    Time.every 10000 SnapTick

            Nothing ->
                Sub.none
        , case m.openId of
            Just _ ->
                Browser.Events.onKeyDown (D.field "key" D.string |> D.map (\k -> if k == "Escape" then (if m.telegram /= Nothing then CloseTelegram else Close) else NoOp))

            Nothing ->
                Sub.none
        ]



-- VIEW


{-| Effective on/off: the optimistic value until the device reports it back.
-}
effective : Model -> Device -> Reads -> Maybe Toggle -> ( Maybe Bool, Maybe Bool )
effective m d r toggle =
    let
        reported =
            toggle |> Maybe.andThen .isOn

        override =
            case Dict.get d.id m.overrides of
                Just ( on, stamp ) ->
                    let
                        newest =
                            Dict.get (switchMetricOf d.kind) r |> Maybe.map .timestamp |> Maybe.withDefault 0
                    in
                    if reported == Just on then
                        Nothing

                    else if newest > stamp + 120000 then
                        Nothing

                    else
                        Just on

                Nothing ->
                    Nothing
    in
    ( case override of
        Just o ->
            Just o

        Nothing ->
            reported
    , override
    )


switchMetricOf : String -> String
switchMetricOf kind =
    case kind of
        "tcl_ac" ->
            "ac_power"

        "bambu_printer" ->
            "chamber_light"

        "srne_controller" ->
            "load_state"

        _ ->
            "switch_state"


stop : msg -> Html.Attribute msg
stop m =
    stopPropagationOn "click" (D.succeed ( m, True ))


{-| Compact switch for rows, tiles and markers (nothing when the device has no on/off).
-}
switch : (Msg -> msg) -> Model -> Device -> Reads -> Html msg
switch toMsg m d r =
    case deviceToggle d.kind r of
        Nothing ->
            text ""

        Just toggle ->
            let
                ( isOn, _ ) =
                    effective m d r (Just toggle)

                on =
                    isOn == Just True
            in
            button
                [ class
                    ("hdp-switch"
                        ++ (if on then
                                " hdp-switch-on"

                            else
                                ""
                           )
                    )
                , testid ("device-switch-" ++ d.id)
                , attribute "role" "switch"
                , attribute "aria-checked" (boolStr on)
                , attribute "aria-label"
                    ((if on then
                        "Turn off"

                      else
                        "Turn on"
                     )
                        ++ " "
                        ++ toggle.what
                        ++ " of "
                        ++ d.name
                    )
                , Html.Attributes.disabled (Dict.member d.id m.busy)
                , stop
                    (toMsg
                        (Run d.id
                            "toggle"
                            (if on then
                                toggle.off

                             else
                                toggle.on
                            )
                            Nothing
                            (Just (not on))
                        )
                    )
                , stopPropagationOn "keydown" (D.succeed ( toMsg NoOp, True ))
                , stopPropagationOn "pointerdown" (D.succeed ( toMsg NoOp, True ))
                ]
                [ span [ class "hdp-knob" ] [] ]


boolStr : Bool -> String
boolStr b =
    if b then
        "true"

    else
        "false"


{-| The last error of a command sent to this device (pages show it their own way). -}
errorOf : String -> Model -> Maybe String
errorOf id m =
    Dict.get id m.errors


actionBar : (Msg -> msg) -> Shared -> Model -> Device -> Reads -> Html msg
actionBar toMsg shared m d r =
    let
        toggle =
            deviceToggle d.kind r

        ( isOn, _ ) =
            effective m d r toggle

        busy =
            Dict.get d.id m.busy

        okKey =
            Dict.get d.id m.ok |> Maybe.map Tuple.first

        extra =
            deviceActions d.kind r

        camera =
            hasSnapshot d.kind

        labelPrinter =
            d.kind == "label_printer"

        nothing =
            toggle == Nothing && List.isEmpty extra && not camera && not (hasSettingsPanel d.kind) && not labelPrinter

        okMark key =
            if okKey == Just key then
                span [ class "dab-ok" ] [ text " ✓" ]

            else
                text ""

        snapTs =
            if m.snapTs == 0 then
                shared.now

            else
                m.snapTs
    in
    div [ class "dab", testid ("device-actions-" ++ d.id) ]
        (List.concat
            [ case toggle of
                Just tg ->
                    let
                        what =
                            if tg.what /= "power" then
                                " " ++ tg.what

                            else
                                ""
                    in
                    [ button
                        [ class
                            ("dab-power"
                                ++ (if isOn == Just True then
                                        " is-on"

                                    else
                                        ""
                                   )
                            )
                        , testid ("device-power-" ++ d.id)
                        , Html.Attributes.disabled (busy /= Nothing)
                        , onClick
                            (toMsg
                                (Run d.id
                                    "toggle"
                                    (if isOn == Just True then
                                        tg.off

                                     else
                                        tg.on
                                    )
                                    Nothing
                                    (Just (isOn /= Just True))
                                )
                            )
                        ]
                        [ text
                            (if busy == Just "toggle" then
                                "Sending…"

                             else if isOn == Just True then
                                "Turn off" ++ what

                             else
                                "Turn on" ++ what
                            )
                        , okMark "toggle"
                        ]
                    ]

                Nothing ->
                    []
            , if List.isEmpty extra then
                []

              else
                [ div [ class "dab-row" ]
                    (List.map
                        (\act ->
                            button
                                [ class "dab-btn"
                                , testid ("device-action-" ++ act.key ++ "-" ++ d.id)
                                , Html.Attributes.disabled (busy /= Nothing)
                                , onClick (toMsg (Run d.id act.key act.commands act.confirm Nothing))
                                ]
                                [ text
                                    (if busy == Just act.key then
                                        "Sending…"

                                     else
                                        act.label
                                    )
                                , okMark act.key
                                ]
                        )
                        extra
                    )
                ]
            , case Dict.get d.id m.errors of
                Just e ->
                    [ div [ class "dab-error", attribute "role" "alert", testid ("device-action-error-" ++ d.id) ] [ text e ] ]

                Nothing ->
                    []
            , if camera then
                [ div [ class "dab-camera" ]
                    [ if m.live then
                        div [ class "dab-live", testid ("device-live-player-" ++ d.id) ]
                            [ img [ class "dab-snapshot", src ("/api/cameras/" ++ d.id ++ "/snapshot.jpg?t=" ++ String.fromInt snapTs), Html.Attributes.alt (d.name ++ " live") ] [] ]

                      else
                        img [ class "dab-snapshot", testid ("device-snapshot-" ++ d.id), src ("/api/cameras/" ++ d.id ++ "/snapshot.jpg?t=" ++ String.fromInt snapTs), Html.Attributes.alt (d.name ++ " snapshot") ] []
                    , div [ class "dab-row" ]
                        (List.filterMap identity
                            [ if hasLiveStream d.kind then
                                Just
                                    (button [ class "dab-btn", testid ("device-live-" ++ d.id), onClick (toMsg ToggleLive) ]
                                        [ text
                                            (if m.live then
                                                "🖼 Snapshot"

                                             else
                                                "▶ Live"
                                            )
                                        ]
                                    )

                              else
                                Nothing
                            , if not m.live then
                                Just (button [ class "dab-btn", onClick (toMsg RefreshSnap) ] [ text "↻ Refresh" ])

                              else
                                Nothing
                            , Just (button [ class "dab-btn", testid ("device-telegram-" ++ d.id), onClick (toMsg OpenTelegram) ] [ text "✈ Enviar foto no Telegram" ])
                            ]
                        )
                    , case m.telegram of
                        Just panel ->
                            telegramDialog toMsg shared panel d

                        Nothing ->
                            text ""
                    ]
                ]

              else
                []
            , if hasSettingsPanel d.kind then
                [ a [ class "dab-btn", testid ("device-settings-" ++ d.id), href "/", style "text-decoration" "none" ] [ text "⚙ Settings" ] ]

              else
                []
            , if labelPrinter then
                [ div [ class "dab-row" ]
                    [ a [ class "dab-btn", testid ("device-print-labels-" ++ d.id), href "/labels", target "_self", style "text-decoration" "none" ] [ text "🏷️ Print labels" ] ]
                ]

              else
                []
            , if nothing then
                [ div [ class "dab-none" ] [ text "Read-only device — no actions." ] ]

              else
                []
            ]
        )


primaryUnit : String -> String
primaryUnit u =
    case u of
        "C" ->
            "°C"

        _ ->
            u


{-| The device dialog (header, status, every action, every reading), when one is open.
-}
dialog : (Msg -> msg) -> Shared -> Model -> List Device -> Api.Readings -> Html msg
dialog toMsg shared m devices readings =
    case m.openId |> Maybe.andThen (\id -> List.filter (\d -> d.id == id) devices |> List.head) of
        Nothing ->
            text ""

        Just d ->
            let
                r =
                    Dict.get d.id readings |> Maybe.withDefault Dict.empty

                ( _, override ) =
                    effective m d r (deviceToggle d.kind r)

                st =
                    deviceStatus d.kind r shared.now override

                last =
                    lastReport r

                metricsList =
                    Dict.toList r
                        |> (if d.kind == "felicity_inverter" then
                                List.sortWith
                                    (\( a1, _ ) ( b1, _ ) ->
                                        let
                                            rank k =
                                                if String.contains "temperature" k then
                                                    0

                                                else
                                                    1
                                        in
                                        case compare (rank a1) (rank b1) of
                                            EQ ->
                                                compare a1 b1

                                            o ->
                                                o
                                    )

                            else
                                identity
                           )
            in
            div [ class "efh-popup-overlay", testid "efh-popup-overlay", onClick (toMsg Close) ]
                [ div [ class "efh-popup dad", testid "efh-popup", attribute "role" "dialog", attribute "aria-label" d.name, stop (toMsg NoOp) ]
                    [ div [ class "efh-popup-header" ]
                        [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px", style "min-width" "0" ]
                            [ span [ style "font-size" "28px" ] [ text (deviceIcon d.name d.kind) ]
                            , div [ style "min-width" "0" ]
                                [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text d.name ]
                                , div [ style "font-size" "12px", style "color" "var(--text-secondary)", testid "device-dialog-status" ]
                                    [ text
                                        (deviceTypeLabel d.kind
                                            ++ " · "
                                            ++ st.text
                                            ++ (if last > 0 then
                                                    " · " ++ TimeFmt.hhmm shared.zone last

                                                else
                                                    ""
                                               )
                                        )
                                    ]
                                ]
                            ]
                        , button [ class "efh-popup-close", testid "efh-popup-close", attribute "aria-label" "Close", onClick (toMsg Close) ] [ text "✕" ]
                        ]
                    , actionBar toMsg shared m d r
                    , if List.isEmpty metricsList then
                        text ""

                      else
                        div [ class "efh-popup-metrics" ]
                            (List.map
                                (\( key, rd ) ->
                                    div [ class "efh-popup-metric-row" ]
                                        [ span [ class "efh-popup-metric-label", attribute "data-metric" key ] [ text (prettyMetric key) ]
                                        , span [ class "efh-popup-metric-value" ]
                                            [ text
                                                ((if toFloat (round rd.value) == rd.value then
                                                    String.fromInt (round rd.value)

                                                  else
                                                    fixed 1 rd.value
                                                 )
                                                    ++ (case rd.unit of
                                                            Just u ->
                                                                if u == "" then
                                                                    ""

                                                                else
                                                                    " " ++ primaryUnit u

                                                            Nothing ->
                                                                ""
                                                       )
                                                )
                                            ]
                                        ]
                                )
                                metricsList
                            )
                    ]
                ]


{-| "Enviar foto no Telegram" for a camera (React TelegramSendDialog). The send
panel itself (Settings TelegramSendPanel) is mounted in `telegram-send-slot`.
-}
telegramDialog : (Msg -> msg) -> Shared -> TelegramSendPanel.Model -> Device -> Html msg
telegramDialog toMsg shared panel d =
    div [ class "efh-popup-overlay", testid "telegram-send-dialog", stop (toMsg CloseTelegram), style "z-index" "2500" ]
        [ div [ class "efh-popup", attribute "role" "dialog", attribute "aria-label" "Enviar foto no Telegram", stop (toMsg NoOp), style "max-width" "460px" ]
            [ div [ class "efh-popup-header" ]
                [ div [ style "font-size" "15px", style "font-weight" "700" ] [ text ("Enviar foto no Telegram · " ++ d.name) ]
                , button [ class "efh-popup-close", attribute "aria-label" "Close", onClick (toMsg CloseTelegram) ] [ text "✕" ]
                ]
            , div [ testid "telegram-send-slot", attribute "data-camera-id" d.id ] [ Html.map (toMsg << TelegramMsg) (TelegramSendPanel.view shared panel) ]
            ]
        ]
