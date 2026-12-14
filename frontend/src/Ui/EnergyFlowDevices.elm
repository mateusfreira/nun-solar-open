module Ui.EnergyFlowDevices exposing
    ( Model
    , Msg
    , cleanup
    , deviceStatus
    , getDeviceIcon
    , init
    , isBatteryDevice
    , openDevice
    , prettyMetric
    , subscriptions
    , update
    , viewDialog
    , viewPanel
    )

{-| Every device on the home page as a compact tile (full name, live status, a
one-tap switch for anything with an on/off), and the device dialog with all
its actions. Same markup and class names as the original HomeDevicePanel /
DeviceDialog.
-}

import Api exposing (Device, Readings)
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, img, span, text)
import Html.Attributes exposing (alt, attribute, class, disabled, href, rel, src, style, tabindex, target, title)
import Html.Events exposing (on, onClick, stopPropagationOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.EnergyFlow.Controls as Controls
import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.LocalTime as LocalTime
import Ports
import Process
import Set exposing (Set)
import Shared exposing (Shared, testid)
import Task
import Time
import Ui.DeviceHistory as DH


type alias Reading =
    Api.Reading


type alias Reads =
    Dict String Reading



-- Device status (assistant-core/device-status.ts)


type alias Command =
    ( String, E.Value )


type alias Toggle =
    { isOn : Maybe Bool, on : List Command, off : List Command, what : String }


v : Reads -> String -> Maybe Float
v r m =
    Dict.get m r |> Maybe.map .value


deviceToggle : String -> Reads -> Maybe Toggle
deviceToggle kind r =
    let
        sw onCode offVal onVal what metric isOnF =
            Just { isOn = Maybe.map isOnF (v r metric), on = [ ( onCode, onVal ) ], off = [ ( onCode, offVal ) ], what = what }
    in
    if (kind == "tuya_plug" || kind == "tuya_switch") && (kind == "tuya_plug" || v r "switch_state" /= Nothing) then
        sw "switch_1" (E.bool False) (E.bool True) "power" "switch_state" (\s -> s == 1)

    else if kind == "tcl_ac" then
        -- Dropped off its cloud (ac_online = 0): a command cannot reach it, so there is nothing to switch.
        if v r "ac_online" == Just 0 then
            Nothing

        else
            sw "power" (E.bool False) (E.bool True) "power" "ac_power" (\s -> s == 1)

    else if kind == "bambu_printer" then
        sw "light" (E.bool False) (E.bool True) "light" "chamber_light" (\s -> s == 1)

    else if kind == "srne_controller" then
        sw "load" (E.bool False) (E.bool True) "load output" "load_state" (\s -> s /= 0)

    else
        Nothing


type alias Action =
    { key : String, label : String, commands : List Command, confirm : Maybe String }


deviceActions : String -> Reads -> List Action
deviceActions kind r =
    if kind == "byd_car" then
        [ { key = "lock", label = "🔒 Lock", commands = [ ( "lock", E.bool True ) ], confirm = Nothing }
        , { key = "unlock", label = "🔓 Unlock", commands = [ ( "unlock", E.bool True ) ], confirm = Just "Unlock the car?" }
        ]

    else if kind == "bambu_printer" then
        let
            st =
                v r "printer_state"
        in
        List.filterMap identity
            [ if st == Just 1 || st == Just 5 then
                Just { key = "pause", label = "⏸ Pause", commands = [ ( "pause", E.bool True ) ], confirm = Nothing }

              else
                Nothing
            , if st == Just 2 then
                Just { key = "resume", label = "▶ Resume", commands = [ ( "resume", E.bool True ) ], confirm = Nothing }

              else
                Nothing
            , if st == Just 1 || st == Just 2 || st == Just 5 then
                Just { key = "stop", label = "⏹ Stop", commands = [ ( "stop", E.bool True ) ], confirm = Just "Stop the print? It cannot be resumed." }

              else
                Nothing
            ]

    else if kind == "tcl_ac" then
        case
            if v r "ac_online" == Just 0 then
                Nothing

            else
                v r "ac_set_temp"
        of
            Nothing ->
                []

            Just set ->
                List.filterMap identity
                    [ if set > 16 then
                        Just { key = "temp-down", label = "− " ++ Fmt.jsNum (set - 1) ++ "°", commands = [ ( "temp", E.float (set - 1) ) ], confirm = Nothing }

                      else
                        Nothing
                    , if set < 31 then
                        Just { key = "temp-up", label = "+ " ++ Fmt.jsNum (set + 1) ++ "°", commands = [ ( "temp", E.float (set + 1) ) ], confirm = Nothing }

                      else
                        Nothing
                    ]

    else
        []


isCamera : String -> Bool
isCamera kind =
    List.member kind [ "intelbras_camera", "nest_camera", "onvif_camera" ]


hasSnapshot : String -> Bool
hasSnapshot kind =
    List.member kind [ "intelbras_camera", "onvif_camera", "bambu_printer" ]


hasSettingsPanel : String -> Bool
hasSettingsPanel kind =
    kind == "ecoflow_delta" || kind == "srne_controller"


staleMs : Int
staleMs =
    45 * 60000


activeW : Float
activeW =
    5


lastReport : Reads -> Int
lastReport r =
    Dict.values r |> List.map .timestamp |> List.maximum |> Maybe.withDefault 0 |> max 0


devicePower : Reads -> Float
devicePower r =
    [ "power_consumption", "ac_output_power", "output_power", "load_power", "current_power" ]
        |> List.filterMap (v r)
        |> List.head
        |> Maybe.withDefault 0


modeName : Maybe Float -> Maybe String
modeName m =
    case m of
        Just x ->
            List.drop (round x) [ "Auto", "Cool", "Dry", "Fan", "Heat" ] |> List.head

        Nothing ->
            Nothing


joinParts : List (Maybe String) -> String
joinParts xs =
    List.filterMap identity xs |> String.join " · "


orDefault : String -> String -> String
orDefault d s =
    if s == "" then
        d

    else
        s


{-| One status ("on" | "off" | "idle" | "nodata") + short human summary.
-}
deviceStatus : String -> Reads -> Int -> Maybe Bool -> ( String, String )
deviceStatus kind r now switchOverride =
    let
        last =
            lastReport r

        val =
            v r

        rnd x =
            String.fromInt (round x)
    in
    if kind == "label_printer" then
        ( "idle", "Bluetooth — print from this browser" )

    else if last == 0 || now - last > staleMs then
        ( "nodata", "No data" )

    else if kind == "server" then
        let
            power =
                if val "charging" == Just 1 then
                    Just "charging"

                else if val "on_ac" == Just 1 then
                    Just "on power"

                else if val "on_ac" == Just 0 then
                    Just "ON BATTERY"

                else
                    Nothing
        in
        ( if val "on_ac" == Just 0 then
            "off"

          else
            "on"
        , joinParts [ val "battery_level" |> Maybe.map (\p -> "Battery " ++ rnd p ++ "%"), power ] |> orDefault "Server"
        )

    else if isCamera kind then
        if val "camera_online" == Just 0 then
            ( "off", "Offline" )

        else
            ( "idle"
            , "Online"
                ++ (case val "egg_count" of
                        Just e ->
                            " · " ++ Fmt.jsNum e ++ " eggs"

                        Nothing ->
                            ""
                   )
            )

    else if kind == "tcl_ac" then
        let
            on =
                Maybe.withDefault (val "ac_power" == Just 1) switchOverride

            room =
                val "ac_room_temp" |> Maybe.map (\x -> " · room " ++ rnd x ++ "°C") |> Maybe.withDefault ""
        in
        if val "ac_online" == Just 0 then
            -- its last power/temperature values are old, so they are not shown
            ( "off", "Offline" )

        else if not on then
            ( "off", "Off" ++ room )

        else
            ( "on", Maybe.withDefault "On" (modeName (val "ac_mode")) ++ (val "ac_set_temp" |> Maybe.map (\s -> " " ++ Fmt.jsNum s ++ "°C") |> Maybe.withDefault "") ++ room )

    else if kind == "felicity_inverter" then
        let
            out =
                val "ac_output_power"
        in
        ( if Maybe.withDefault 0 out >= activeW && out /= Nothing then
            "on"

          else
            "idle"
        , joinParts [ Maybe.map Fmt.watts out, val "inverter_stage_temperature" |> Maybe.map (\s -> "stage " ++ rnd s ++ "°C") ] |> orDefault "Inverter"
        )

    else if kind == "bambu_printer" then
        if val "printer_online" == Just 0 then
            ( "off", "Offline" )

        else
            let
                st =
                    val "printer_state"

                pctT =
                    val "print_progress"

                leftTxt =
                    val "print_remaining_min"
                        |> Maybe.map
                            (\left ->
                                if left >= 60 then
                                    String.fromInt (floor (left / 60)) ++ " h " ++ rnd (toFloat (modBy 60 (round left))) ++ " left"

                                else
                                    rnd left ++ " min left"
                            )

                layerTxt =
                    case ( val "print_layer", val "print_total_layers" ) of
                        ( Just l, Just tot ) ->
                            if tot /= 0 then
                                Just ("layer " ++ Fmt.jsNum l ++ "/" ++ Fmt.jsNum tot)

                            else
                                Nothing

                        _ ->
                            Nothing
            in
            if st == Just 1 then
                ( "on"
                , ([ Just "Printing", Maybe.map (\p -> rnd p ++ "%") pctT ] |> List.filterMap identity |> String.join " ")
                    ++ (List.filterMap identity [ leftTxt, layerTxt ] |> List.map (\x -> " · " ++ x) |> String.concat)
                )

            else if st == Just 5 then
                ( "on", "Preparing" )

            else if st == Just 2 then
                ( "idle", "Paused" ++ (pctT |> Maybe.map (\p -> " at " ++ rnd p ++ "%") |> Maybe.withDefault "") )

            else if st == Just 3 then
                ( "idle", "Finished" )

            else if st == Just 4 then
                ( "off", "Failed" )

            else
                ( "idle", "Idle" ++ (val "nozzle_temp" |> Maybe.map (\n -> " · nozzle " ++ rnd n ++ "°C") |> Maybe.withDefault "") )

    else if kind == "byd_car" then
        ( "idle", joinParts [ val "car_soc" |> Maybe.map (\s -> rnd s ++ "%"), val "car_range" |> Maybe.map (\x -> rnd x ++ " km") ] |> orDefault "Car" )

    else if kind == "srne_controller" then
        let
            bv =
                val "battery_voltage"

            faults =
                val "fault_bits" |> Maybe.withDefault 0

            sys =
                val "system_voltage_detected"

            latched =
                modBy 2 (truncate faults // 67108864) == 1
        in
        case ( bv, sys ) of
            ( Just b, _ ) ->
                if b < 10 then
                    ( "off", "⚠ Battery disconnected (" ++ Fmt.toFixed 1 b ++ " V)" )

                else
                    srneRest kind r switchOverride bv sys latched

            _ ->
                srneRest kind r switchOverride bv sys latched

    else if kind == "jbd_bms" || kind == "battery_bank" || kind == "unipower_bms" then
        let
            pctT =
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
            ( "off", joinParts [ Just "⚠ BMS protection tripped", pctT ] )

        else
            let
                moving =
                    case amps of
                        Just x ->
                            abs x >= 0.3

                        Nothing ->
                            False

                flow =
                    case ( moving, amps ) of
                        ( True, Just x ) ->
                            if x > 0 then
                                Just ("charging " ++ Fmt.toFixed 1 x ++ " A")

                            else
                                Just (Fmt.toFixed 1 (abs x) ++ " A out")

                        _ ->
                            Nothing
            in
            ( if moving then
                "on"

              else
                "idle"
            , joinParts [ pctT, val "battery_voltage" |> Maybe.map (\b -> Fmt.toFixed 2 b ++ " V"), flow ] |> orDefault "Battery"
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
                Maybe.withDefault 0 out >= activeW && out /= Nothing
        in
        ( if active then
            "on"

          else
            "idle"
        , joinParts
            [ val "battery_soc" |> Maybe.map (\s -> rnd s ++ "%")
            , if active then
                Maybe.map Fmt.watts out

              else
                Nothing
            ]
            |> orDefault "Battery"
        )

    else if kind == "virtual" then
        case val "temperature" of
            Just temp ->
                ( "idle", rnd temp ++ "°C" ++ (val "rain_prob_next_6h" |> Maybe.map (\x -> " · rain " ++ rnd x ++ "%") |> Maybe.withDefault "") )

            Nothing ->
                case val "expected_kwh_today" of
                    Just e ->
                        ( "idle", Fmt.toFixed 1 e ++ " kWh expected" )

                    Nothing ->
                        ( "idle", "Virtual" )

    else if kind == "tuya_sensor" || (String.startsWith "tuya_" kind && val "switch_state" == Nothing && kind /= "tuya_plug") then
        case val "water_level" of
            Just w ->
                ( "idle", "Level " ++ rnd w ++ "%" )

            Nothing ->
                case val "water_ph" of
                    Just ph ->
                        ( "idle", "pH " ++ Fmt.toFixed 1 ph ++ (val "water_temperature" |> Maybe.map (\x -> " · " ++ Fmt.toFixed 0 x ++ "°C") |> Maybe.withDefault "") )

                    Nothing ->
                        ( "idle", "Sensor" )

    else
        let
            sw =
                case switchOverride of
                    Just o ->
                        Just o

                    Nothing ->
                        val "switch_state" |> Maybe.map (\s -> s == 1)

            p =
                devicePower r
        in
        case sw of
            Just False ->
                ( "off", "Off" )

            Just True ->
                ( "on"
                , "On"
                    ++ (if p >= activeW || p > 0 then
                            " · " ++ Fmt.watts p

                        else
                            ""
                       )
                )

            Nothing ->
                if p >= activeW then
                    ( "on", Fmt.watts p )

                else
                    ( "idle", "Idle" )


srneRest : String -> Reads -> Maybe Bool -> Maybe Float -> Maybe Float -> Bool -> ( String, String )
srneRest _ r switchOverride bv sys latched =
    let
        wrongSys =
            case ( sys, bv ) of
                ( Just s, Just b ) ->
                    s > 0 && b > s * 1.5

                _ ->
                    False
    in
    if wrongSys then
        ( "off", "⚠ Running as " ++ Fmt.jsNum (Maybe.withDefault 0 sys) ++ " V on a " ++ Fmt.toFixed 1 (Maybe.withDefault 0 bv) ++ " V bank (lock to 24 V)" )

    else if latched && (bv == Nothing || Maybe.withDefault 0 bv < 26) then
        ( "off", "⚠ Stuck — not charging (restart it)" )

    else
        let
            on =
                case switchOverride of
                    Just o ->
                        Just o

                    Nothing ->
                        v r "load_state" |> Maybe.map (\s -> s /= 0)

            parts =
                joinParts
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
                    , v r "pv_power" |> Maybe.map (\p -> "PV " ++ Fmt.watts p)
                    ]
        in
        ( case on of
            Just True ->
                "on"

            Just False ->
                "off"

            Nothing ->
                "idle"
        , orDefault "Charger" parts
        )



-- Icons


isWordChar : Char -> Bool
isWordChar c =
    Char.isAlphaNum c && Char.toCode c < 128 || c == '_'


charAt : Int -> String -> Maybe Char
charAt idx s =
    String.slice idx (idx + 1) s |> String.uncons |> Maybe.map Tuple.first


{-| `\bword\b` (or only the end boundary with `startFree`).
-}
wordMatch : Bool -> String -> String -> Bool
wordMatch startFree w s =
    String.indexes w s
        |> List.any
            (\idx ->
                let
                    before =
                        if startFree || idx == 0 then
                            True

                        else
                            charAt (idx - 1) s |> Maybe.map (not << isWordChar) |> Maybe.withDefault True

                    after =
                        charAt (idx + String.length w) s |> Maybe.map (not << isWordChar) |> Maybe.withDefault True
                in
                before && after
            )


{-| `a.?b`
-}
gap1 : String -> String -> String -> Bool
gap1 a b s =
    String.indexes a s
        |> List.any
            (\idx ->
                let
                    rest =
                        String.dropLeft (idx + String.length a) s
                in
                String.startsWith b rest || String.startsWith b (String.dropLeft 1 rest)
            )


type Pat
    = Has String
    | Word String
    | EndWord String
    | Gap String String


matches : String -> Pat -> Bool
matches s p =
    case p of
        Has x ->
            String.contains x s

        Word x ->
            wordMatch False x s

        EndWord x ->
            wordMatch True x s

        Gap a b ->
            gap1 a b s


nameIcons : List ( List Pat, String )
nameIcons =
    [ ( [ Word "ac", Gap "air" "con", Gap "ar" "condicionado" ], "❄️" )
    , ( [ Has "aquec", Has "heat", Has "warm" ], "🔥" )
    , ( [ EndWord "fan", Has "ventil" ], "🌀" )
    , ( [ Has "fridge", Has "refrigerat", Has "freezer", Has "geladeira" ], "❄️" )
    , ( [ Has "nivel", Has "nível", Has "tanque", Has "water level", Has "cistern", Has "tank" ], "💧" )
    , ( [ Word "ph", Has "tester", Has "quality", Has "qualidade" ], "🧪" )
    , ( [ Has "bomba", Has "bamba", Has "pump" ], "🌀" )
    , ( [ Has "pool", Has "swim", Has "piscina" ], "🏊" )
    , ( [ Has "irrigat", Has "sprinkl", Has "garden", Has "jardim" ], "🌱" )
    , ( [ Has "lavar", Has "wash", Has "laundry", Has "lavalou", Has "lava-lou" ], "🧺" )
    , ( [ Has "dryer", Has "secadora" ], "🌬️" )
    , ( [ Has "oven", Has "stove", Has "forno", Has "fogao", Has "fogão" ], "🍳" )
    , ( [ Has "coffee", Has "kettle", Has "cafe", Has "café" ], "☕" )
    , ( [ Has "churras", Has "grill", Has "bbq" ], "🍖" )
    , ( [ Word "led", Has "luz", Has "light", Has "lamp", Has "lâmp", Has "bulb", Has "refletor", Has "ilumin" ], "💡" )
    , ( [ Has "starlink", Has "wifi", Has "wi-fi", Has "network", Has "rede", Has "router", Has "internet" ], "📶" )
    , ( [ Word "tv", Has "television", Has "monitor", Has "screen" ], "📺" )
    , ( [ Has "speaker", Has "sound", Has "music" ], "🔊" )
    , ( [ Has "charger", Has "carreg", Word "ev" ], "🔌" )
    , ( [ Has "medidor", Has "meter", Has "consumo", Has "consumption" ], "📊" )
    , ( [ Has "inverter", Has "inversor" ], "⚡" )
    , ( [ Has "battery", Has "bater", Has "ecoflow" ], "🔋" )
    , ( [ Has "forecast", Has "previs" ], "🔆" )
    , ( [ Has "solar", Has "panel", Word "pv" ], "☀️" )
    , ( [ Has "weather", Has "clima", Has "tempo" ], "🌤️" )
    , ( [ Has "sensor", Has "temp", Has "humid" ], "🌡️" )
    , ( [ Has "motion", Has "presen" ], "👀" )
    , ( [ Has "smoke", Has "gas", Has "alarm", Has "siren" ], "🚨" )
    , ( [ Has "camera", Has "câmera", Word "cam" ], "📷" )
    , ( [ Has "gate", Has "garage", Has "door", Has "lock", Has "portao", Has "portão" ], "🚪" )
    , ( [ Has "robot", Has "vacuum" ], "🤖" )
    ]


typeFirst : Dict String String
typeFirst =
    Dict.fromList
        [ ( "intelbras_camera", "📷" )
        , ( "nest_camera", "📷" )
        , ( "onvif_camera", "📷" )
        , ( "tcl_ac", "❄️" )
        , ( "byd_car", "🚗" )
        , ( "ecoflow_delta", "🔋" )
        , ( "lifepo4_battery", "🔋" )
        , ( "jbd_bms", "🔋" )
        , ( "unipower_bms", "🔋" )
        , ( "battery_bank", "🔋" )
        , ( "felicity_inverter", "⚡" )
        , ( "srne_controller", "🔆" )
        , ( "bambu_printer", "🖨️" )
        , ( "label_printer", "🏷️" )
        , ( "server", "🖥️" )
        ]


getDeviceIcon : String -> String -> String
getDeviceIcon name kind =
    case Dict.get kind typeFirst of
        Just icon ->
            icon

        Nothing ->
            let
                n =
                    String.toLower name
            in
            case List.filter (\( pats, _ ) -> List.any (matches n) pats) nameIcons |> List.head of
                Just ( _, icon ) ->
                    icon

                Nothing ->
                    case kind of
                        "tuya_switch" ->
                            "💡"

                        "tuya_plug" ->
                            "🔌"

                        "tuya_sensor" ->
                            "🌡️"

                        "virtual" ->
                            "📟"

                        _ ->
                            if String.startsWith "tuya_" kind then
                                "🔌"

                            else
                                "📟"


deviceTypeLabel : String -> String
deviceTypeLabel kind =
    Dict.get kind
        (Dict.fromList
            [ ( "intelbras_camera", "Camera" )
            , ( "nest_camera", "Camera" )
            , ( "onvif_camera", "Camera" )
            , ( "tcl_ac", "Air conditioner" )
            , ( "byd_car", "Car" )
            , ( "ecoflow_delta", "Power station" )
            , ( "lifepo4_battery", "Battery" )
            , ( "felicity_inverter", "Inverter" )
            , ( "srne_controller", "Charge controller" )
            , ( "tuya_plug", "Smart plug" )
            , ( "tuya_switch", "Switch" )
            , ( "tuya_sensor", "Sensor" )
            , ( "virtual", "Virtual" )
            , ( "bambu_printer", "3D printer" )
            , ( "label_printer", "Label printer" )
            , ( "server", "Server" )
            , ( "jbd_bms", "Bluetooth battery" )
            , ( "unipower_bms", "Battery bank (RS485)" )
            , ( "battery_bank", "Battery bank (estimate)" )
            ]
        )
        |> Maybe.withDefault (String.replace "_" " " kind)


isBatteryDevice : Device -> Bool
isBatteryDevice d =
    let
        n =
            String.toLower d.name
    in
    d.kind == "ecoflow_delta" || d.kind == "lifepo4_battery" || String.contains "battery" n || String.contains "ecoflow" n || Api.metaString [ "role" ] d == Just "battery"



-- Metric labels


metricLabel : String -> String
metricLabel key =
    case List.filter (\( k, _ ) -> k == key) metrics |> List.head of
        Just ( _, l ) ->
            l

        Nothing ->
            if String.startsWith "cell_voltage_" key && String.all Char.isDigit (String.dropLeft 13 key) && String.length key > 13 then
                "Cell " ++ String.dropLeft 13 key ++ " Voltage (V)"

            else
                let
                    parts =
                        String.split "_" key

                    lastPart =
                        List.reverse parts |> List.head |> Maybe.withDefault ""

                    base =
                        String.join "_" (List.take (List.length parts - 1) parts)
                in
                if List.length parts > 1 && lastPart /= "" && String.all Char.isDigit lastPart then
                    case List.filter (\( k, _ ) -> k == base) metrics |> List.head of
                        Just ( _, l ) ->
                            l ++ " — inverter " ++ lastPart

                        Nothing ->
                            key

                else
                    key


unitSuffixes : List String
unitSuffixes =
    [ " (C)", " (W)", " (V)", " (A)", " (%)", " (min)" ]


prettyMetric : String -> String
prettyMetric key =
    let
        l =
            metricLabel key
    in
    if l /= key then
        case List.filter (\u -> String.contains u l) unitSuffixes |> List.head of
            Just u ->
                String.replace u "" l |> (\x -> x)

            Nothing ->
                l

    else
        (if String.startsWith "tuya_" key then
            String.dropLeft 5 key

         else
            key
        )
            |> String.replace "_" " "


primaryUnit : String -> String
primaryUnit u =
    case u of
        "C" ->
            "°C"

        _ ->
            u



-- Model


type alias Model =
    { filter : String
    , overrides : Dict String Bool
    , busy : Dict String String
    , errors : Dict String String
    , dialog : Maybe Dialog
    , pending : Maybe ( String, String, Action )
    , seq : Int
    }


type alias Dialog =
    { id : String
    , okKey : Maybe String
    , snapTs : Int
    , settings : Maybe Controls.Model
    , history : Maybe DH.Model
    }


init : Model
init =
    { filter = "all", overrides = Dict.empty, busy = Dict.empty, errors = Dict.empty, dialog = Nothing, pending = Nothing, seq = 0 }


openDevice : Shared -> String -> Model -> Model
openDevice shared id model =
    { model | dialog = Just { id = id, okKey = Nothing, snapTs = shared.now, settings = Nothing, history = Nothing } }


{-| Optimistic values are dropped once the device reports the same state.
-}
cleanup : List Device -> Readings -> Model -> Model
cleanup devices readings model =
    { model
        | overrides =
            Dict.filter
                (\id on ->
                    case List.filter (\d -> d.id == id) devices |> List.head of
                        Just d ->
                            (deviceToggle d.kind (Dict.get id readings |> Maybe.withDefault Dict.empty) |> Maybe.andThen .isOn) /= Just on

                        Nothing ->
                            False
                )
                model.overrides
    }


type Msg
    = SetFilter String
    | Open String
    | CloseDialog
    | Switch String Bool (List Command)
    | RunAction String Action
    | Confirmed ( String, Bool )
    | CommandDone String String (Maybe Bool) (Result Http.Error D.Value)
    | ClearOk String
    | RefreshSnapshot Time.Posix
    | ShowSettings String
    | SettingsMsg Controls.Msg
    | HistoryMsg DH.Msg
    | NoOp


command : String -> List Command -> (Result Http.Error D.Value -> msg) -> Cmd msg
command deviceId cmds toMsg =
    Api.sendJson "POST"
        ("/api/devices/" ++ deviceId ++ "/command")
        (E.object [ ( "commands", E.list (\( c, val ) -> E.object [ ( "code", E.string c ), ( "value", val ) ]) cmds ) ])
        D.value
        toMsg


update : Shared -> Msg -> Model -> ( Model, Cmd Msg )
update shared msg model =
    case msg of
        SetFilter f ->
            ( { model | filter = f }, Cmd.none )

        Open id ->
            -- The History chart opens on the device's power flow and loads today's readings.
            let
                historyMetrics =
                    DH.metricsOf (readsOf shared.readings id)
            in
            if List.isEmpty historyMetrics then
                ( openDevice shared id model, Cmd.none )

            else
                let
                    ( h, cmd ) =
                        DH.init shared id historyMetrics Nothing

                    m =
                        openDevice shared id model
                in
                ( { m | dialog = m.dialog |> Maybe.map (\d -> { d | history = Just h }) }, Cmd.map HistoryMsg cmd )

        HistoryMsg sub ->
            case model.dialog |> Maybe.andThen (\d -> d.history |> Maybe.map (Tuple.pair d)) of
                Just ( d, h ) ->
                    let
                        ( h2, cmd ) =
                            DH.update shared sub h
                    in
                    ( { model | dialog = Just { d | history = Just h2 } }, Cmd.map HistoryMsg cmd )

                Nothing ->
                    ( model, Cmd.none )

        CloseDialog ->
            ( { model | dialog = Nothing }, Cmd.none )

        Switch id to cmds ->
            ( { model | busy = Dict.insert id "toggle" model.busy, errors = Dict.remove id model.errors }
            , command id cmds (CommandDone id "toggle" (Just to))
            )

        RunAction id action ->
            case action.confirm of
                Just txt ->
                    let
                        cid =
                            "efd-" ++ String.fromInt (model.seq + 1)
                    in
                    ( { model | seq = model.seq + 1, pending = Just ( cid, id, action ) }, Ports.confirmDialog ( cid, txt ) )

                Nothing ->
                    ( { model | busy = Dict.insert id action.key model.busy, errors = Dict.remove id model.errors }
                    , command id action.commands (CommandDone id action.key Nothing)
                    )

        Confirmed ( cid, yes ) ->
            case model.pending of
                Just ( pid, id, action ) ->
                    if pid == cid then
                        if yes then
                            ( { model | pending = Nothing, busy = Dict.insert id action.key model.busy, errors = Dict.remove id model.errors }
                            , command id action.commands (CommandDone id action.key Nothing)
                            )

                        else
                            ( { model | pending = Nothing }, Cmd.none )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        CommandDone id key to res ->
            case res of
                Ok _ ->
                    ( { model
                        | busy = Dict.remove id model.busy
                        , overrides =
                            case to of
                                Just on ->
                                    Dict.insert id on model.overrides

                                Nothing ->
                                    model.overrides
                        , dialog = model.dialog |> Maybe.map (\d -> { d | okKey = Just key })
                      }
                    , Process.sleep 2500 |> Task.perform (\_ -> ClearOk key)
                    )

                Err e ->
                    ( { model
                        | busy = Dict.remove id model.busy
                        , errors =
                            Dict.insert id
                                (case Api.errorMessage e of
                                    "" ->
                                        "Command failed"

                                    m ->
                                        m
                                )
                                model.errors
                      }
                    , Cmd.none
                    )

        ClearOk key ->
            ( { model
                | dialog =
                    model.dialog
                        |> Maybe.map
                            (\d ->
                                if d.okKey == Just key then
                                    { d | okKey = Nothing }

                                else
                                    d
                            )
              }
            , Cmd.none
            )

        RefreshSnapshot p ->
            ( { model | dialog = model.dialog |> Maybe.map (\d -> { d | snapTs = Time.posixToMillis p }) }, Cmd.none )

        ShowSettings kind ->
            case model.dialog of
                Just d ->
                    let
                        ( cm, cc ) =
                            Controls.init
                                (if kind == "eco" then
                                    Controls.EcoKind

                                 else
                                    Controls.SrneKind
                                )
                                d.id
                                True
                    in
                    ( { model | dialog = Just { d | settings = Just cm } }, Cmd.map SettingsMsg cc )

                Nothing ->
                    ( model, Cmd.none )

        SettingsMsg sub ->
            case model.dialog of
                Just d ->
                    case d.settings of
                        Just cm ->
                            let
                                ( cm2, cc, close ) =
                                    Controls.update shared sub cm
                            in
                            ( { model
                                | dialog =
                                    Just
                                        { d
                                            | settings =
                                                if close then
                                                    Nothing

                                                else
                                                    Just cm2
                                        }
                              }
                            , Cmd.map SettingsMsg cc
                            )

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


subscriptions : List Device -> Model -> Sub Msg
subscriptions devices model =
    case model.dialog of
        Just d ->
            Sub.batch
                [ Browser.Events.onKeyDown
                    (D.field "key" D.string
                        |> D.andThen
                            (\k ->
                                if k == "Escape" then
                                    D.succeed CloseDialog

                                else
                                    D.fail "other"
                            )
                    )
                , Ports.confirmAnswer Confirmed
                , case List.filter (\x -> x.id == d.id) devices |> List.head of
                    Just dev ->
                        if hasSnapshot dev.kind then
                            Time.every 10000 RefreshSnapshot

                        else
                            Sub.none

                    Nothing ->
                        Sub.none
                , case d.settings of
                    Just cm ->
                        Sub.map SettingsMsg (Controls.subscriptions cm)

                    Nothing ->
                        Sub.none
                ]

        Nothing ->
            if model.pending /= Nothing then
                Ports.confirmAnswer Confirmed

            else
                Sub.none



-- Views


ago : Int -> Int -> String
ago ts now =
    let
        mins =
            round (toFloat (now - ts) / 60000)
    in
    if mins < 60 then
        String.fromInt mins ++ " min ago"

    else
        let
            h =
                round (toFloat mins / 60)
        in
        if h < 48 then
            String.fromInt h ++ " h ago"

        else
            String.fromInt (round (toFloat h / 24)) ++ " d ago"


readsOf : Readings -> String -> Reads
readsOf readings id =
    Dict.get id readings |> Maybe.withDefault Dict.empty


effectiveOverride : Model -> Device -> Reads -> Maybe Bool
effectiveOverride model d r =
    case Dict.get d.id model.overrides of
        Just o ->
            if (deviceToggle d.kind r |> Maybe.andThen .isOn) == Just o then
                Nothing

            else
                Just o

        Nothing ->
            Nothing


rank : String -> Int
rank s =
    case s of
        "on" ->
            0

        "idle" ->
            1

        "off" ->
            2

        _ ->
            3


viewPanel : Shared -> List Device -> Readings -> Model -> Html Msg
viewPanel shared devices readings model =
    let
        now =
            shared.now

        rows =
            devices
                |> List.map
                    (\d ->
                        let
                            r =
                                readsOf readings d.id

                            ( status, _ ) =
                                deviceStatus d.kind r now (effectiveOverride model d r)
                        in
                        { d = d
                        , status = status
                        , power =
                            if status == "nodata" then
                                0

                            else
                                devicePower r
                        }
                    )
                |> List.sortWith
                    (\a b ->
                        case compare (rank a.status) (rank b.status) of
                            EQ ->
                                case compare b.power a.power of
                                    EQ ->
                                        compare (String.toLower a.d.name) (String.toLower b.d.name)

                                    o ->
                                        o

                            o ->
                                o
                    )

        count f =
            List.length (List.filter (\x -> x.status == f) rows)

        counts =
            [ ( "all", "All", List.length rows ), ( "on", "On", count "on" ), ( "off", "Off", count "off" ), ( "nodata", "No data", count "nodata" ) ]

        visible =
            if model.filter == "all" then
                rows

            else
                List.filter (\x -> x.status == model.filter) rows
    in
    div [ class "hdp", testid "home-devices" ]
        [ div [ class "hdp-header" ]
            [ div [ class "hdp-title" ] [ text "Devices" ]
            , div [ class "hdp-filters", attribute "role" "tablist" ]
                (List.map
                    (\( f, lbl, n ) ->
                        button
                            [ attribute "role" "tab"
                            , attribute "aria-selected"
                                (if model.filter == f then
                                    "true"

                                 else
                                    "false"
                                )
                            , testid ("home-devices-filter-" ++ f)
                            , class
                                (if model.filter == f then
                                    "hdp-filter hdp-filter-active"

                                 else
                                    "hdp-filter"
                                )
                            , onClick (SetFilter f)
                            ]
                            [ text (lbl ++ " "), span [ class "hdp-count" ] [ text (String.fromInt n) ] ]
                    )
                    counts
                )
            ]
        , if List.isEmpty visible then
            div [ class "hdp-empty" ] [ text "No devices here." ]

          else
            div [ class "hdp-grid" ] (List.map (\x -> tile now readings model x.d) visible)
        ]


tile : Int -> Readings -> Model -> Device -> Html Msg
tile now readings model d =
    let
        r =
            readsOf readings d.id

        override =
            effectiveOverride model d r

        ( status, txt ) =
            deviceStatus d.kind r now override

        last =
            lastReport r
    in
    div
        [ class ("hdp-tile hdp-" ++ status)
        , testid ("home-device-" ++ d.id)
        , attribute "data-status" status
        , attribute "role" "button"
        , tabindex 0
        , title d.name
        , onClick (Open d.id)
        , on "keydown"
            (D.field "key" D.string
                |> D.andThen
                    (\k ->
                        if k == "Enter" then
                            D.succeed (Open d.id)

                        else
                            D.fail "other"
                    )
            )
        ]
        [ span [ class "hdp-icon" ] [ text (getDeviceIcon d.name d.kind) ]
        , div [ class "hdp-body" ]
            ([ div [ class "hdp-name" ] [ text d.name ]
             , div [ class "hdp-meta" ]
                [ span [ class ("hdp-dot hdp-dot-" ++ status) ] []
                , text
                    (if status == "nodata" then
                        if last > 0 then
                            "No data · " ++ ago last now

                        else
                            "No data yet"

                     else
                        txt
                    )
                ]
             ]
                ++ (case Dict.get d.id model.errors of
                        Just e ->
                            [ div [ class "hdp-error", testid ("home-device-error-" ++ d.id) ] [ text e ] ]

                        Nothing ->
                            []
                   )
            )
        , deviceSwitch model d r
        ]


stop : msg -> List (Html.Attribute msg)
stop m =
    [ stopPropagationOn "keydown" (D.succeed ( NoOp |> always m, True ))
    , stopPropagationOn "pointerdown" (D.succeed ( m, True ))
    ]


deviceSwitch : Model -> Device -> Reads -> Html Msg
deviceSwitch model d r =
    case deviceToggle d.kind r of
        Just tg ->
            let
                isOn =
                    case effectiveOverride model d r of
                        Just o ->
                            o

                        Nothing ->
                            tg.isOn == Just True

                to =
                    not isOn
            in
            button
                ([ class
                    (if isOn then
                        "hdp-switch hdp-switch-on"

                     else
                        "hdp-switch"
                    )
                 , testid ("device-switch-" ++ d.id)
                 , attribute "role" "switch"
                 , attribute "aria-checked"
                    (if isOn then
                        "true"

                     else
                        "false"
                    )
                 , attribute "aria-label"
                    ((if isOn then
                        "Turn off "

                      else
                        "Turn on "
                     )
                        ++ tg.what
                        ++ " of "
                        ++ d.name
                    )
                 , disabled (Dict.member d.id model.busy)
                 , stopPropagationOn "click"
                    (D.succeed
                        ( Switch d.id
                            to
                            (if to then
                                tg.on

                             else
                                tg.off
                            )
                        , True
                        )
                    )
                 ]
                    ++ stop NoOp
                )
                [ span [ class "hdp-knob" ] [] ]

        Nothing ->
            text ""


viewDialog : Shared -> List Device -> Readings -> Model -> Html Msg
viewDialog shared devices readings model =
    case model.dialog |> Maybe.andThen (\dl -> List.filter (\d -> d.id == dl.id) devices |> List.head |> Maybe.map (Tuple.pair dl)) of
        Just ( dl, device ) ->
            let
                r =
                    readsOf readings device.id

                ( _, txt ) =
                    deviceStatus device.kind r shared.now (effectiveOverride model device r)

                last =
                    lastReport r

                metricsList =
                    Dict.toList r
                        |> (if device.kind == "felicity_inverter" then
                                List.sortWith
                                    (\( a, _ ) ( b, _ ) ->
                                        let
                                            tk k =
                                                if String.contains "temperature" k then
                                                    0

                                                else
                                                    1
                                        in
                                        case compare (tk a) (tk b) of
                                            EQ ->
                                                compare a b

                                            o ->
                                                o
                                    )

                            else
                                identity
                           )
            in
            div [ class "efh-popup-overlay", testid "efh-popup-overlay", onClick CloseDialog ]
                [ div
                    [ class "efh-popup dad"
                    , testid "efh-popup"
                    , attribute "role" "dialog"
                    , attribute "aria-label" device.name
                    , stopPropagationOn "click" (D.succeed ( NoOp, True ))
                    ]
                    ([ div [ class "efh-popup-header" ]
                        [ div [ style "display" "flex", style "align-items" "center", style "gap" "10px", style "min-width" "0" ]
                            [ span [ style "font-size" "28px" ] [ text (getDeviceIcon device.name device.kind) ]
                            , div [ style "min-width" "0" ]
                                [ div [ style "font-size" "16px", style "font-weight" "700" ] [ text device.name ]
                                , div [ style "font-size" "12px", style "color" "var(--text-secondary)", testid "device-dialog-status" ]
                                    [ text
                                        (deviceTypeLabel device.kind
                                            ++ " · "
                                            ++ txt
                                            ++ (if last > 0 then
                                                    " · " ++ LocalTime.timeStr "en" shared.zone last

                                                else
                                                    ""
                                               )
                                        )
                                    ]
                                ]
                            ]
                        , button [ class "efh-popup-close", testid "efh-popup-close", attribute "aria-label" "Close", onClick CloseDialog ] [ text "✕" ]
                        ]
                     , actionBar shared model dl device r
                     ]
                        ++ (case dl.history of
                                Just h ->
                                    [ Html.map HistoryMsg (DH.view shared prettyMetric (DH.metricsOf r) h) ]

                                Nothing ->
                                    []
                           )
                        ++ (if List.isEmpty metricsList then
                                []

                            else
                                [ div [ class "efh-popup-metrics" ]
                                    (List.map
                                        (\( key, rd ) ->
                                            div [ class "efh-popup-metric-row" ]
                                                [ span [ class "efh-popup-metric-label", attribute "data-metric" key ] [ text (prettyMetric key) ]
                                                , span [ class "efh-popup-metric-value" ]
                                                    [ text
                                                        ((if rd.value == toFloat (round rd.value) then
                                                            Fmt.jsNum rd.value

                                                          else
                                                            Fmt.toFixed 1 rd.value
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
                           )
                    )
                ]

        Nothing ->
            text ""


actionBar : Shared -> Model -> Dialog -> Device -> Reads -> Html Msg
actionBar shared model dl device r =
    let
        tg =
            deviceToggle device.kind r

        isOn =
            case effectiveOverride model device r of
                Just o ->
                    Just o

                Nothing ->
                    tg |> Maybe.andThen .isOn

        busyKey =
            Dict.get device.id model.busy

        extra =
            deviceActions device.kind r

        camera =
            hasSnapshot device.kind

        settingsKind =
            if device.kind == "ecoflow_delta" then
                Just "eco"

            else if device.kind == "srne_controller" then
                Just "srne"

            else
                Nothing

        labelPrinter =
            device.kind == "label_printer"

        nothing =
            tg == Nothing && List.isEmpty extra && not camera && not (hasSettingsPanel device.kind) && not labelPrinter

        ok key =
            if dl.okKey == Just key then
                span [ class "dab-ok" ] [ text " ✓" ]

            else
                text ""

        whatSuffix t =
            if t.what /= "power" then
                " " ++ t.what

            else
                ""
    in
    div [ class "dab", testid ("device-actions-" ++ device.id) ]
        (List.concat
            [ case tg of
                Just t ->
                    let
                        to =
                            not (isOn == Just True)
                    in
                    [ button
                        [ class
                            (if isOn == Just True then
                                "dab-power is-on"

                             else
                                "dab-power"
                            )
                        , testid ("device-power-" ++ device.id)
                        , disabled (busyKey /= Nothing)
                        , onClick
                            (Switch device.id
                                to
                                (if to then
                                    t.on

                                 else
                                    t.off
                                )
                            )
                        ]
                        [ text
                            (if busyKey == Just "toggle" then
                                "Sending…"

                             else if isOn == Just True then
                                "Turn off" ++ whatSuffix t

                             else
                                "Turn on" ++ whatSuffix t
                            )
                        , ok "toggle"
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
                            button [ class "dab-btn", testid ("device-action-" ++ act.key ++ "-" ++ device.id), disabled (busyKey /= Nothing), onClick (RunAction device.id act) ]
                                [ text
                                    (if busyKey == Just act.key then
                                        "Sending…"

                                     else
                                        act.label
                                    )
                                , ok act.key
                                ]
                        )
                        extra
                    )
                ]
            , case Dict.get device.id model.errors of
                Just e ->
                    [ div [ class "dab-error", attribute "role" "alert", testid ("device-action-error-" ++ device.id) ] [ text e ] ]

                Nothing ->
                    []
            , if camera then
                [ div [ class "dab-camera" ]
                    [ img [ class "dab-snapshot", testid ("device-snapshot-" ++ device.id), src ("/api/cameras/" ++ device.id ++ "/snapshot.jpg?t=" ++ String.fromInt dl.snapTs), alt (device.name ++ " snapshot") ] []
                    , div [ class "dab-row" ]
                        [ button [ class "dab-btn", onClick (RefreshSnapshot (Time.millisToPosix shared.now)) ] [ text "↻ Refresh" ]
                        , a [ class "dab-btn", href ("/api/cameras/" ++ device.id ++ "/snapshot.jpg"), target "_blank", rel "noreferrer" ] [ text "📷 Snapshot" ]
                        ]
                    ]
                ]

              else
                []
            , case settingsKind of
                Just k ->
                    case dl.settings of
                        Just cm ->
                            [ div [ class "dab-settings" ] [ Html.map SettingsMsg (Controls.view shared cm) ] ]

                        Nothing ->
                            [ button [ class "dab-btn", testid ("device-settings-" ++ device.id), onClick (ShowSettings k) ] [ text "⚙ Settings" ] ]

                Nothing ->
                    []
            , if nothing then
                [ div [ class "dab-none" ] [ text "Read-only device — no actions." ] ]

              else
                []
            ]
        )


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
