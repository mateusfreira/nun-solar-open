module Ui.CentralDevices exposing
    ( Action
    , Command
    , Reads
    , Toggle
    , deviceActions
    , deviceIcon
    , deviceStatus
    , deviceToggle
    , deviceTypeLabel
    , encodeCommands
    , formatWatts
    , hasSnapshot
    , lastReport
    )

{-| What a user can do with each device type, its one-line status and its icon
(port of assistant-core device-status.ts and utils/device-icons.ts), for the
Central pages (Device Map popover + dialog).
-}

import Api exposing (Reading)
import Bitwise
import Dict exposing (Dict)
import Json.Encode as E
import Ui.CentralFmt exposing (rnd, toFixed)


type alias Reads =
    Dict String Reading


type alias Command =
    { code : String, value : E.Value }


encodeCommands : List Command -> E.Value
encodeCommands cmds =
    E.object [ ( "commands", E.list (\c -> E.object [ ( "code", E.string c.code ), ( "value", c.value ) ]) cmds ) ]


boolCmd : String -> Bool -> Command
boolCmd code b =
    { code = code, value = E.bool b }


v : Reads -> String -> Maybe Float
v r m =
    Dict.get m r |> Maybe.map .value


hasSnapshot : String -> Bool
hasSnapshot t =
    t == "intelbras_camera" || t == "onvif_camera" || t == "bambu_printer"


isCamera : String -> Bool
isCamera t =
    List.member t [ "intelbras_camera", "nest_camera", "onvif_camera" ]


type alias Toggle =
    { isOn : Maybe Bool
    , on : List Command
    , off : List Command
    , what : String
    }


{-| The main on/off of a device, when it has one.
-}
deviceToggle : String -> Reads -> Maybe Toggle
deviceToggle t r =
    let
        mk metric isOnF code what =
            Just { isOn = v r metric |> Maybe.map isOnF, on = [ boolCmd code True ], off = [ boolCmd code False ], what = what }
    in
    if (t == "tuya_plug" || t == "tuya_switch") && (t == "tuya_plug" || v r "switch_state" /= Nothing) then
        mk "switch_state" (\s -> s == 1) "switch_1" "power"

    else if t == "tcl_ac" then
        -- Dropped off its cloud (ac_online = 0): a command cannot reach it, so there is nothing to switch.
        if v r "ac_online" == Just 0 then
            Nothing

        else
            mk "ac_power" (\s -> s == 1) "power" "power"

    else if t == "bambu_printer" then
        mk "chamber_light" (\s -> s == 1) "light" "light"

    else if t == "srne_controller" then
        mk "load_state" (\s -> s /= 0) "load" "load output"

    else
        Nothing


type alias Action =
    { key : String
    , label : String
    , commands : List Command
    , confirm : Maybe String
    }


{-| Extra one-shot actions beyond the main toggle.
-}
deviceActions : String -> Reads -> List Action
deviceActions t r =
    if t == "byd_car" then
        [ { key = "lock", label = "🔒 Lock", commands = [ boolCmd "lock" True ], confirm = Nothing }
        , { key = "unlock", label = "🔓 Unlock", commands = [ boolCmd "unlock" True ], confirm = Just "Unlock the car?" }
        ]

    else if t == "bambu_printer" then
        let
            st =
                v r "printer_state"

            is l =
                List.any (\x -> st == Just x) l
        in
        (if is [ 1, 5 ] then
            [ { key = "pause", label = "⏸ Pause", commands = [ boolCmd "pause" True ], confirm = Nothing } ]

         else
            []
        )
            ++ (if is [ 2 ] then
                    [ { key = "resume", label = "▶ Resume", commands = [ boolCmd "resume" True ], confirm = Nothing } ]

                else
                    []
               )
            ++ (if is [ 1, 2, 5 ] then
                    [ { key = "stop", label = "⏹ Stop", commands = [ boolCmd "stop" True ], confirm = Just "Stop the print? It cannot be resumed." } ]

                else
                    []
               )

    else if t == "tcl_ac" then
        case
            if v r "ac_online" == Just 0 then
                Nothing

            else
                v r "ac_set_temp"
        of
            Nothing ->
                []

            Just set ->
                (if set > 16 then
                    [ { key = "temp-down", label = "− " ++ Ui.CentralFmt.jsNum (set - 1) ++ "°", commands = [ { code = "temp", value = E.float (set - 1) } ], confirm = Nothing } ]

                 else
                    []
                )
                    ++ (if set < 31 then
                            [ { key = "temp-up", label = "+ " ++ Ui.CentralFmt.jsNum (set + 1) ++ "°", commands = [ { code = "temp", value = E.float (set + 1) } ], confirm = Nothing } ]

                        else
                            []
                       )

    else
        []


{-| Cloud-polled Tuya devices report every 30 min, so "no data" means nothing for longer than that.
-}
statusStaleMs : Int
statusStaleMs =
    45 * 60000


lastReport : Reads -> Int
lastReport r =
    Dict.values r |> List.map .timestamp |> List.maximum |> Maybe.withDefault 0 |> max 0


devicePower : Reads -> Float
devicePower r =
    [ "power_consumption", "ac_output_power", "output_power", "load_power", "current_power" ]
        |> List.filterMap (v r)
        |> List.head
        |> Maybe.withDefault 0


formatWatts : Float -> String
formatWatts w =
    if abs w >= 1000 then
        toFixed 1 (w / 1000) ++ " kW"

    else
        rnd w ++ " W"


joinParts : String -> List (Maybe String) -> String
joinParts sep parts =
    parts |> List.filterMap identity |> String.join sep


orText : String -> String -> String
orText fallback s =
    if s == "" then
        fallback

    else
        s


{-| One status (on/off/idle/nodata) + short human summary per device type.
-}
deviceStatus : String -> Reads -> Int -> Maybe Bool -> { status : String, text : String }
deviceStatus t r now switchOverride =
    let
        last =
            lastReport r

        val =
            v r

        res s txt =
            { status = s, text = txt }
    in
    if t == "label_printer" then
        res "idle" "Bluetooth — print from this browser"

    else if last == 0 || now - last > statusStaleMs then
        res "nodata" "No data"

    else if t == "server" then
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
        res
            (if ac == Just 0 then
                "off"

             else
                "on"
            )
            (joinParts " · " [ val "battery_level" |> Maybe.map (\p -> "Battery " ++ rnd p ++ "%"), power ] |> orText "Server")

    else if isCamera t then
        if val "camera_online" == Just 0 then
            res "off" "Offline"

        else
            res "idle" ("Online" ++ (val "egg_count" |> Maybe.map (\e -> " · " ++ Ui.CentralFmt.jsNum e ++ " eggs") |> Maybe.withDefault ""))

    else if t == "tcl_ac" then
        let
            on =
                Maybe.withDefault (val "ac_power" == Just 1) switchOverride

            room =
                val "ac_room_temp" |> Maybe.map (\x -> " · room " ++ rnd x ++ "°C") |> Maybe.withDefault ""

            mode =
                val "ac_mode" |> Maybe.andThen (\m -> List.drop (round m) [ "Auto", "Cool", "Dry", "Fan", "Heat" ] |> List.head)
        in
        if val "ac_online" == Just 0 then
            -- its last power/temperature values are old, so they are not shown
            res "off" "Offline"

        else if not on then
            res "off" ("Off" ++ room)

        else
            res "on" (Maybe.withDefault "On" mode ++ (val "ac_set_temp" |> Maybe.map (\s -> " " ++ Ui.CentralFmt.jsNum s ++ "°C") |> Maybe.withDefault "") ++ room)

    else if t == "felicity_inverter" then
        let
            out =
                val "ac_output_power"
        in
        res
            (case out of
                Just o ->
                    if o >= 5 then
                        "on"

                    else
                        "idle"

                Nothing ->
                    "idle"
            )
            (joinParts " · " [ Maybe.map formatWatts out, val "inverter_stage_temperature" |> Maybe.map (\s -> "stage " ++ rnd s ++ "°C") ] |> orText "Inverter")

    else if t == "bambu_printer" then
        bambuStatus val

    else if t == "byd_car" then
        res "idle" (joinParts " · " [ val "car_soc" |> Maybe.map (\s -> rnd s ++ "%"), val "car_range" |> Maybe.map (\x -> rnd x ++ " km") ] |> orText "Car")

    else if t == "srne_controller" then
        srneStatus val switchOverride

    else if t == "jbd_bms" || t == "battery_bank" || t == "unipower_bms" then
        let
            pct =
                val "battery_soc"
                    |> Maybe.map
                        (\s ->
                            (if t == "battery_bank" then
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
            res "off" (joinParts " · " [ Just "⚠ BMS protection tripped", pct ])

        else
            let
                moving =
                    amps |> Maybe.map (\a -> abs a >= 0.3) |> Maybe.withDefault False

                flow =
                    case ( moving, amps ) of
                        ( True, Just a ) ->
                            if a > 0 then
                                Just ("charging " ++ toFixed 1 a ++ " A")

                            else
                                Just (toFixed 1 (abs a) ++ " A out")

                        _ ->
                            Nothing
            in
            res
                (if moving then
                    "on"

                 else
                    "idle"
                )
                (joinParts " · " [ pct, val "battery_voltage" |> Maybe.map (\b -> toFixed 2 b ++ " V"), flow ] |> orText "Battery")

    else if t == "ecoflow_delta" || t == "lifepo4_battery" then
        let
            out =
                Ui.CentralFmt.maybeOr (val "ac_output_power") (val "output_power")

            active =
                out |> Maybe.map (\o -> o >= 5) |> Maybe.withDefault False
        in
        res
            (if active then
                "on"

             else
                "idle"
            )
            (joinParts " · "
                [ val "battery_soc" |> Maybe.map (\s -> rnd s ++ "%")
                , if active then
                    Maybe.map formatWatts out

                  else
                    Nothing
                ]
                |> orText "Battery"
            )

    else if t == "virtual" then
        case val "temperature" of
            Just temp ->
                res "idle" (rnd temp ++ "°C" ++ (val "rain_prob_next_6h" |> Maybe.map (\p -> " · rain " ++ rnd p ++ "%") |> Maybe.withDefault ""))

            Nothing ->
                case val "expected_kwh_today" of
                    Just k ->
                        res "idle" (toFixed 1 k ++ " kWh expected")

                    Nothing ->
                        res "idle" "Virtual"

    else if t == "tuya_sensor" || (String.startsWith "tuya_" t && val "switch_state" == Nothing && t /= "tuya_plug") then
        case val "water_level" of
            Just l ->
                res "idle" ("Level " ++ rnd l ++ "%")

            Nothing ->
                case val "water_ph" of
                    Just ph ->
                        res "idle" ("pH " ++ toFixed 1 ph ++ (val "water_temperature" |> Maybe.map (\w -> " · " ++ toFixed 0 w ++ "°C") |> Maybe.withDefault ""))

                    Nothing ->
                        res "idle" "Sensor"

    else
        let
            sw =
                Ui.CentralFmt.maybeOr (val "switch_state" |> Maybe.map (\s -> s == 1)) switchOverride

            p =
                devicePower r
        in
        case sw of
            Just False ->
                res "off" "Off"

            Just True ->
                res "on"
                    ("On"
                        ++ (if p >= 5 || p > 0 then
                                " · " ++ formatWatts p

                            else
                                ""
                           )
                    )

            Nothing ->
                if p >= 5 then
                    res "on" (formatWatts p)

                else
                    res "idle" "Idle"


bambuStatus : (String -> Maybe Float) -> { status : String, text : String }
bambuStatus val =
    let
        res s txt =
            { status = s, text = txt }

        st =
            val "printer_state"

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
                ( Just l, Just tot ) ->
                    if tot /= 0 then
                        Just ("layer " ++ Ui.CentralFmt.jsNum l ++ "/" ++ Ui.CentralFmt.jsNum tot)

                    else
                        Nothing

                _ ->
                    Nothing
    in
    if val "printer_online" == Just 0 then
        res "off" "Offline"

    else if st == Just 1 then
        res "on" (joinParts " " [ Just "Printing", pct |> Maybe.map (\p -> rnd p ++ "%") ] ++ String.concat (List.map (\x -> " · " ++ x) (List.filterMap identity [ leftTxt, layerTxt ])))

    else if st == Just 5 then
        res "on" "Preparing"

    else if st == Just 2 then
        res "idle" ("Paused" ++ (pct |> Maybe.map (\p -> " at " ++ rnd p ++ "%") |> Maybe.withDefault ""))

    else if st == Just 3 then
        res "idle" "Finished"

    else if st == Just 4 then
        res "off" ("Failed" ++ (val "printer_error" |> Maybe.andThen (\e -> if e /= 0 then Just (" · error " ++ String.toUpper (toHex (round e))) else Nothing) |> Maybe.withDefault ""))

    else
        res "idle" ("Idle" ++ (val "nozzle_temp" |> Maybe.map (\n -> " · nozzle " ++ rnd n ++ "°C") |> Maybe.withDefault ""))


toHex : Int -> String
toHex n =
    let
        digit d =
            String.slice d (d + 1) "0123456789abcdef"

        go x acc =
            if x < 16 then
                digit x ++ acc

            else
                go (x // 16) (digit (modBy 16 x) ++ acc)
    in
    go n ""


srneStatus : (String -> Maybe Float) -> Maybe Bool -> { status : String, text : String }
srneStatus val switchOverride =
    let
        res s txt =
            { status = s, text = txt }

        bv =
            val "battery_voltage"

        faults =
            val "fault_bits" |> Maybe.withDefault 0 |> round

        sys =
            val "system_voltage_detected"

        bvLow =
            bv |> Maybe.map (\b -> b < 10) |> Maybe.withDefault False

        mismatch =
            case ( sys, bv ) of
                ( Just s, Just b ) ->
                    s > 0 && b > s * 1.5

                _ ->
                    False
    in
    if bvLow then
        res "off" ("⚠ Battery disconnected (" ++ toFixed 1 (Maybe.withDefault 0 bv) ++ " V)")

    else if mismatch then
        res "off" ("⚠ Running as " ++ Ui.CentralFmt.jsNum (Maybe.withDefault 0 sys) ++ " V on a " ++ toFixed 1 (Maybe.withDefault 0 bv) ++ " V bank (lock to 24 V)")

    else if Bitwise.and (Bitwise.shiftRightZfBy 26 faults) 1 == 1 && (bv |> Maybe.map (\b -> b < 26) |> Maybe.withDefault True) then
        res "off" "⚠ Stuck — not charging (restart it)"

    else
        let
            on =
                Ui.CentralFmt.maybeOr (val "load_state" |> Maybe.map (\l -> l /= 0)) switchOverride

            parts =
                joinParts " · "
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
        res
            (case on of
                Just True ->
                    "on"

                Just False ->
                    "off"

                Nothing ->
                    "idle"
            )
            (orText "Charger" parts)


typeFirst : String -> Maybe String
typeFirst t =
    Dict.get t
        (Dict.fromList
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
        )


nameIcons : List ( List Atom, String )
nameIcons =
    [ ( "\\bac\\b|air.?con|ar.?condicionado", "❄️" )
    , ( "aquec|heat(er)?|warm", "🔥" )
    , ( "fan\\b|ventil", "🌀" )
    , ( "fridge|refrigerat|freezer|geladeira", "❄️" )
    , ( "n[ií]vel|tanque|water level|cistern|tank", "💧" )
    , ( "\\bph\\b|tester|quality|qualidade", "🧪" )
    , ( "bomba|bamba|pump", "🌀" )
    , ( "pool|swim|piscina", "🏊" )
    , ( "irrigat|sprinkl|garden|jardim", "🌱" )
    , ( "lavar|wash|laundry|lava-?lou", "🧺" )
    , ( "dryer|secadora", "🌬️" )
    , ( "oven|stove|forno|fog[aã]o", "🍳" )
    , ( "coffee|kettle|caf[eé]", "☕" )
    , ( "churras|grill|bbq", "🍖" )
    , ( "\\bled\\b|luz|luzes|light|lamp|l[aâ]mp|bulb|refletor|ilumin", "💡" )
    , ( "starlink|wi-?fi|network|rede|router|internet", "📶" )
    , ( "\\btv\\b|television|monitor|screen", "📺" )
    , ( "speaker|sound|music", "🔊" )
    , ( "charger|carreg|\\bev\\b", "🔌" )
    , ( "medidor|meter|consumo|consumption", "📊" )
    , ( "inverter|inversor", "⚡" )
    , ( "battery|bater|ecoflow", "🔋" )
    , ( "forecast|previs", "🔆" )
    , ( "solar|panel|\\bpv\\b", "☀️" )
    , ( "weather|clima|tempo", "🌤️" )
    , ( "sensor|temp(erature)?|humid", "🌡️" )
    , ( "motion|presen", "👀" )
    , ( "smoke|gas|alarm|siren", "🚨" )
    , ( "camera|c[aâ]mera|\\bcam\\b", "📷" )
    , ( "gate|garage|door|lock|port[aã]o", "🚪" )
    , ( "robot|vacuum", "🤖" )
    ]
        |> List.map (\( p, icon ) -> ( parsePattern (String.replace "(er)?" "" (String.replace "(erature)?" "" p)), icon ))


{-| One icon per device: telling types first, then the name, then a type fallback.
-}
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
            case List.filter (\( pat, _ ) -> containsPattern pat n) nameIcons |> List.head of
                Just ( _, icon ) ->
                    icon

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
    Dict.get t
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
        |> Maybe.withDefault (String.replace "_" " " t)



{- A tiny regex subset for the icon patterns above: literals, `.`, `[...]`,
   `?` (optional atom), `\\b` (word boundary) and `|` alternatives (top level). -}


type Atom
    = Lit Char Bool -- char, optional
    | AnyChar Bool
    | Class (List Char) Bool
    | Boundary
    | Alt


parsePattern : String -> List Atom
parsePattern p =
    let
        go chars acc =
            case chars of
                [] ->
                    List.reverse acc

                '\\' :: 'b' :: rest ->
                    go rest (Boundary :: acc)

                '|' :: rest ->
                    go rest (Alt :: acc)

                '?' :: rest ->
                    case acc of
                        (Lit c _) :: more ->
                            go rest (Lit c True :: more)

                        (AnyChar _) :: more ->
                            go rest (AnyChar True :: more)

                        (Class cs _) :: more ->
                            go rest (Class cs True :: more)

                        _ ->
                            go rest acc

                '.' :: rest ->
                    go rest (AnyChar False :: acc)

                '[' :: rest ->
                    let
                        inside =
                            takeWhile (\c -> c /= ']') rest
                    in
                    go (List.drop (List.length inside + 1) rest) (Class inside False :: acc)

                c :: rest ->
                    go rest (Lit c False :: acc)
    in
    go (String.toList p) []


takeWhile : (a -> Bool) -> List a -> List a
takeWhile f l =
    case l of
        x :: xs ->
            if f x then
                x :: takeWhile f xs

            else
                []

        [] ->
            []


splitAlts : List Atom -> List (List Atom)
splitAlts atoms =
    List.foldr
        (\a acc ->
            case ( a, acc ) of
                ( Alt, _ ) ->
                    [] :: acc

                ( _, cur :: rest ) ->
                    (a :: cur) :: rest

                ( _, [] ) ->
                    [ [ a ] ]
        )
        [ [] ]
        atoms


isWord : Char -> Bool
isWord c =
    Char.isAlphaNum c && Char.toCode c < 128 || c == '_'


containsPattern : List Atom -> String -> Bool
containsPattern atoms s =
    let
        chars =
            String.toList s

        starts prev rest =
            case rest of
                [] ->
                    [ ( prev, [] ) ]

                c :: more ->
                    ( prev, rest ) :: starts (Just c) more
    in
    splitAlts atoms
        |> List.any (\alt -> List.any (\( prev, rest ) -> matchHere alt prev rest) (starts Nothing chars))


matchHere : List Atom -> Maybe Char -> List Char -> Bool
matchHere atoms prev input =
    case atoms of
        [] ->
            True

        Boundary :: more ->
            let
                a =
                    prev |> Maybe.map isWord |> Maybe.withDefault False

                b =
                    List.head input |> Maybe.map isWord |> Maybe.withDefault False
            in
            a /= b && matchHere more prev input

        Alt :: more ->
            matchHere more prev input

        atom :: more ->
            let
                ( test, optional ) =
                    case atom of
                        Lit c o ->
                            ( \x -> x == c, o )

                        AnyChar o ->
                            ( \_ -> True, o )

                        Class cs o ->
                            ( \x -> List.member x cs, o )

                        _ ->
                            ( \_ -> False, False )

                consumed =
                    case input of
                        x :: xs ->
                            test x && matchHere more (Just x) xs

                        [] ->
                            False
            in
            consumed || (optional && matchHere more prev input)
