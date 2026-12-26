module Pages.Devices.Form exposing
    ( Form
    , applyPreset
    , buildConnectionInfo
    , defaultPaybackOrder
    , deviceTypeLabel
    , deviceTypes
    , empty
    , fromDevice
    , get
    , isJbdAddress
    , jsParseFloat
    , jsParseInt
    , metadataPayload
    , payload
    , set
    , splitList
    , unipowerHostInvalid
    , validate
    )

{-| The manual device form (React DeviceManager: EMPTY_FORM, buildConnectionInfo,
formFromDevice, the checks in save()). Pure, so it is unit tested.
-}

import Api exposing (Device)
import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import Pages.Devices.BatteryPresets as Presets


deviceTypes : List ( String, String )
deviceTypes =
    [ ( "felicity_inverter", "Felicity Inverter" )
    , ( "ecoflow_delta", "EcoFlow Delta" )
    , ( "srne_controller", "SRNE Charge Controller" )
    , ( "tuya_switch", "Tuya Switch" )
    , ( "tuya_plug", "Tuya Plug" )
    , ( "tuya_sensor", "Tuya Sensor" )
    , ( "lifepo4_battery", "LiFePO4 Battery" )
    , ( "intelbras_camera", "Intelbras / ONVIF Camera" )
    , ( "bambu_printer", "Bambu Lab 3D Printer" )
    , ( "label_printer", "Label printer (Bluetooth)" )
    , ( "jbd_bms", "Bluetooth battery (XiaoXiang / JBD BMS)" )
    , ( "unipower_bms", "Unipower battery bank (RS485)" )
    , ( "battery_bank", "Battery bank (estimated from its batteries)" )
    , ( "server", "Server (homelab laptop)" )
    ]


deviceTypeLabel : String -> String
deviceTypeLabel t =
    List.filter (\( v, _ ) -> v == t) deviceTypes |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault t


type alias Form =
    { fields : Dict String String
    , enabled : Bool
    , roleBattery : Bool
    , vsoc : List ( String, String )
    , paybackEnabled : Bool
    }


defaults : Dict String String
defaults =
    Dict.fromList
        [ ( "name", "" )
        , ( "type", "felicity_inverter" )
        , ( "felicity_connectionType", "modbus_tcp" )
        , ( "felicity_host", "" )
        , ( "felicity_port", "502" )
        , ( "felicity_serialPort", "" )
        , ( "felicity_baudRate", "2400" )
        , ( "felicity_slaveId", "1" )
        , ( "felicity_loggerSerial", "" )
        , ( "felicity_cloudUserName", "" )
        , ( "felicity_cloudPassword", "" )
        , ( "felicity_cloudStationId", "" )
        , ( "ecoflow_serialNumber", "" )
        , ( "srne_username", "" )
        , ( "srne_password", "" )
        , ( "srne_clientId", "" )
        , ( "onvif_host", "" )
        , ( "onvif_port", "80" )
        , ( "onvif_username", "admin" )
        , ( "onvif_password", "" )
        , ( "onvif_profile", "sub" )
        , ( "bambu_host", "" )
        , ( "bambu_serial", "" )
        , ( "bambu_accessCode", "" )
        , ( "jbd_address", "" )
        , ( "jbd_name", "" )
        , ( "unipower_host", "" )
        , ( "unipower_port", "7020" )
        , ( "unipower_slaveId", "1" )
        , ( "label_name", "9525#" )
        , ( "label_model", "WP9525" )
        , ( "label_widthMm", "14" )
        , ( "label_heightMm", "40" )
        , ( "label_dpi", "203" )
        , ( "server_host", "" )
        , ( "server_bridges", "" )
        , ( "server_ips", "" )
        , ( "server_source", "push" )
        , ( "tuya_mode", "tuya_cloud" )
        , ( "tuya_deviceId", "" )
        , ( "tuya_localKey", "" )
        , ( "tuya_ip", "" )
        , ( "tuya_port", "" )
        , ( "tuya_protocolVersion", "3.3" )
        , ( "tuya_switchCode", "" )
        , ( "role_linkedInverterId", "" )
        , ( "role_batteryPresetId", "" )
        , ( "role_capacityKwh", "" )
        , ( "role_capacityAh", "" )
        , ( "role_socFullVoltage", "" )
        , ( "role_socEmptyVoltage", "" )
        , ( "payback_price", "" )
        , ( "payback_date", "" )
        , ( "payback_order", "" )
        ]


empty : Form
empty =
    { fields = defaults, enabled = True, roleBattery = False, vsoc = [], paybackEnabled = False }


get : String -> Form -> String
get k f =
    Dict.get k f.fields |> Maybe.withDefault ""


set : String -> String -> Form -> Form
set k v f =
    { f | fields = Dict.insert k v f.fields }



-- JavaScript number parsing


leadingNumber : Bool -> String -> String
leadingNumber allowDot s =
    let
        trimmed =
            String.trimLeft s

        ( sign, rest ) =
            case String.uncons trimmed of
                Just ( '-', r ) ->
                    ( "-", r )

                Just ( '+', r ) ->
                    ( "", r )

                _ ->
                    ( "", trimmed )

        go chars seenDot acc =
            case chars of
                c :: cs ->
                    if Char.isDigit c then
                        go cs seenDot (acc ++ String.fromChar c)

                    else if c == '.' && allowDot && not seenDot then
                        go cs True (acc ++ ".")

                    else
                        acc

                [] ->
                    acc

        digits =
            go (String.toList rest) False ""
    in
    if String.any Char.isDigit digits then
        sign ++ digits

    else
        ""


{-| parseInt(x): a number, or null for NaN.
-}
jsParseInt : String -> Maybe Int
jsParseInt s =
    String.toInt (leadingNumber False s)


jsParseFloat : String -> Maybe Float
jsParseFloat s =
    let
        n =
            leadingNumber True s

        fixedN =
            if String.endsWith "." n then
                String.dropRight 1 n

            else
                n
    in
    String.toFloat
        (if String.startsWith "." fixedN || String.startsWith "-." fixedN then
            String.replace "." "0." fixedN

         else
            fixedN
        )


intOrNull : String -> E.Value
intOrNull s =
    jsParseInt s |> Maybe.map E.int |> Maybe.withDefault E.null


{-| `x.split(/[\s,]+/).map(trim).filter(Boolean)` -}
splitList : String -> List String
splitList s =
    s
        |> String.map
            (\c ->
                if c == ',' || c == '\t' || c == '\n' || c == '\u{000D}' then
                    ' '

                else
                    c
            )
        |> String.words
        |> List.filter ((/=) "")


obj : List ( String, Maybe E.Value ) -> E.Value
obj pairs =
    E.object (List.filterMap (\( k, v ) -> Maybe.map (Tuple.pair k) v) pairs)


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s


buildConnectionInfo : Form -> E.Value
buildConnectionInfo f =
    let
        g k =
            get k f

        str =
            E.string

        t =
            g "type"
    in
    if t == "felicity_inverter" then
        let
            ct =
                g "felicity_connectionType"
        in
        if ct == "fsolar_cloud" then
            E.object
                [ ( "type", str "fsolar_cloud" )
                , ( "slaveId", E.int 1 )
                , ( "cloudUserName", str (g "felicity_cloudUserName") )
                , ( "cloudPassword", str (g "felicity_cloudPassword") )
                , ( "cloudStationId", str (g "felicity_cloudStationId") )
                ]

        else
            let
                base =
                    [ ( "type", str ct ), ( "slaveId", intOrNull (g "felicity_slaveId") ) ]
            in
            if ct == "solarman_v5" then
                E.object (base ++ [ ( "host", str (g "felicity_host") ), ( "port", intOrNull (g "felicity_port") ), ( "loggerSerial", intOrNull (g "felicity_loggerSerial") ) ])

            else if ct == "modbus_tcp" then
                E.object (base ++ [ ( "host", str (g "felicity_host") ), ( "port", intOrNull (g "felicity_port") ) ])

            else
                E.object (base ++ [ ( "serialPort", str (g "felicity_serialPort") ), ( "baudRate", intOrNull (g "felicity_baudRate") ) ])

    else if t == "ecoflow_delta" then
        E.object [ ( "type", str "ecoflow_api" ), ( "serialNumber", str (g "ecoflow_serialNumber") ) ]

    else if t == "srne_controller" then
        E.object
            [ ( "type", str "srne_cloud" )
            , ( "username", str (String.trim (g "srne_username")) )
            , ( "password", str (g "srne_password") )
            , ( "clientId", str (String.trim (g "srne_clientId")) )
            ]

    else if t == "intelbras_camera" then
        obj
            [ ( "type", Just (str "onvif") )
            , ( "host", Just (str (String.trim (g "onvif_host"))) )
            , ( "port", Just (E.int (jsParseInt (g "onvif_port") |> Maybe.andThen (\p -> if p == 0 then Nothing else Just p) |> Maybe.withDefault 80)) )
            , ( "username", Just (str (nonEmpty (String.trim (g "onvif_username")) |> Maybe.withDefault "admin")) )
            , ( "profile", Just (str (g "onvif_profile")) )
            , ( "password", nonEmpty (g "onvif_password") |> Maybe.map str )
            ]

    else if t == "bambu_printer" then
        obj
            [ ( "type", Just (str "bambu_lan") )
            , ( "host", Just (str (String.trim (g "bambu_host"))) )
            , ( "serial", Just (str (String.toUpper (String.trim (g "bambu_serial")))) )
            , ( "accessCode", nonEmpty (g "bambu_accessCode") |> Maybe.map (String.trim >> str) )
            ]

    else if t == "server" then
        E.object
            [ ( "type", str "server" )
            , ( "host", str (String.trim (g "server_host")) )
            , ( "source", str (g "server_source") )
            , ( "ips", E.list str (splitList (g "server_ips")) )
            , ( "bridges", E.list str (splitList (g "server_bridges")) )
            ]

    else if t == "jbd_bms" then
        obj
            [ ( "type", Just (str "jbd_ble") )
            , ( "address", Just (str (String.replace "-" ":" (String.toUpper (String.trim (g "jbd_address"))))) )
            , ( "name", nonEmpty (String.trim (g "jbd_name")) |> Maybe.map str )
            ]

    else if t == "unipower_bms" then
        let
            intIn lo hi fallback x =
                jsParseInt (String.trim x)
                    |> Maybe.andThen
                        (\n ->
                            if n >= lo && n <= hi then
                                Just n

                            else
                                Nothing
                        )
                    |> Maybe.withDefault fallback
        in
        E.object
            [ ( "type", str "unipower_rs485" )
            , ( "host", str (String.trim (g "unipower_host")) )
            , ( "port", E.int (intIn 1 65535 7020 (g "unipower_port")) )
            , ( "slaveId", E.int (intIn 1 247 1 (g "unipower_slaveId")) )
            ]

    else if t == "battery_bank" then
        E.object [ ( "type", str "virtual" ) ]

    else if t == "label_printer" then
        let
            positive x =
                if String.trim x /= "" then
                    String.toFloat (String.trim x) |> Maybe.andThen (\n -> if n > 0 then Just n else Nothing)

                else
                    Nothing

            numVal n =
                if toFloat (round n) == n then
                    E.int (round n)

                else
                    E.float n
        in
        obj
            [ ( "type", Just (str "ble") )
            , ( "name", Just (str (String.trim (g "label_name"))) )
            , ( "model", Just (str (nonEmpty (String.trim (g "label_model")) |> Maybe.withDefault "WP9525")) )
            , ( "labelWidthMm", positive (g "label_widthMm") |> Maybe.map numVal )
            , ( "labelHeightMm", positive (g "label_heightMm") |> Maybe.map numVal )
            , ( "dpi", positive (g "label_dpi") |> Maybe.map numVal )
            ]

    else
        let
            mode =
                g "tuya_mode"
        in
        if mode == "tuya_local" then
            obj
                [ ( "type", Just (str mode) )
                , ( "deviceId", Just (str (g "tuya_deviceId")) )
                , ( "localKey", Just (str (g "tuya_localKey")) )
                , ( "ip", Just (str (g "tuya_ip")) )
                , ( "port"
                  , if String.trim (g "tuya_port") /= "" then
                        Just (intOrNull (g "tuya_port"))

                    else
                        Nothing
                  )
                , ( "protocolVersion", Just (str (g "tuya_protocolVersion")) )
                ]

        else
            E.object [ ( "type", str mode ), ( "deviceId", str (g "tuya_deviceId") ) ]


{-| A JSON value as it shows in a text field (`String(x)`).
-}
valueText : D.Value -> Maybe String
valueText v =
    case D.decodeValue D.string v of
        Ok s ->
            Just s

        Err _ ->
            case D.decodeValue D.float v of
                Ok n ->
                    Just (String.fromFloat n)

                Err _ ->
                    case D.decodeValue D.bool v of
                        Ok b ->
                            Just
                                (if b then
                                    "true"

                                 else
                                    "false"
                                )

                        Err _ ->
                            Nothing


fromDevice : Device -> Form
fromDevice d =
    let
        c k =
            D.decodeValue (D.field k D.value) d.connectionInfo |> Result.toMaybe |> Maybe.andThen valueText

        cOr k fallback =
            c k |> Maybe.withDefault fallback

        m k =
            D.decodeValue (D.field k D.value) d.metadata |> Result.toMaybe |> Maybe.andThen valueText

        cList k =
            D.decodeValue (D.field k (D.list D.string)) d.connectionInfo |> Result.withDefault [] |> String.join ", "

        base =
            set "type" d.kind (set "name" d.name { empty | enabled = d.enabled })

        withRole f =
            if m "role" == Just "battery" then
                { f
                    | roleBattery = True
                    , vsoc =
                        D.decodeValue (D.field "voltageSocMap" (D.list (D.map2 Tuple.pair (D.field "voltage" D.float) (D.field "soc" D.float)))) d.metadata
                            |> Result.map (List.map (\( v, s ) -> ( String.fromFloat v, String.fromFloat s )))
                            |> Result.withDefault []
                }
                    |> set "role_linkedInverterId" (m "linkedInverterId" |> Maybe.withDefault "")
                    |> set "role_batteryPresetId" (m "batteryPresetId" |> Maybe.withDefault "")
                    |> set "role_capacityKwh" (m "capacityKwh" |> Maybe.withDefault "")
                    |> set "role_capacityAh" (m "capacityAh" |> Maybe.withDefault "")
                    |> set "role_socFullVoltage" (m "socFullVoltage" |> Maybe.withDefault "")
                    |> set "role_socEmptyVoltage" (m "socEmptyVoltage" |> Maybe.withDefault "")

            else
                f

        pb k =
            D.decodeValue (D.at [ "payback", k ] D.value) d.metadata |> Result.toMaybe |> Maybe.andThen valueText

        withPayback f =
            { f | paybackEnabled = D.decodeValue (D.at [ "payback", "enabled" ] D.bool) d.metadata == Ok True }
                |> set "payback_price" (pb "price" |> Maybe.andThen (\v -> if v == "0" then Nothing else Just v) |> Maybe.withDefault "")
                |> set "payback_date" (pb "purchaseDate" |> Maybe.withDefault "")
                |> set "payback_order" (pb "order" |> Maybe.withDefault "")

        f0 =
            withPayback (withRole base)

        ct =
            cOr "type" ""
    in
    case d.kind of
        "felicity_inverter" ->
            f0
                |> set "felicity_connectionType" ct
                |> set "felicity_host" (cOr "host" "")
                |> set "felicity_port"
                    (cOr "port"
                        (if ct == "solarman_v5" then
                            "8899"

                         else
                            "502"
                        )
                    )
                |> set "felicity_serialPort" (cOr "serialPort" "")
                |> set "felicity_baudRate" (cOr "baudRate" "2400")
                |> set "felicity_slaveId" (cOr "slaveId" "1")
                |> set "felicity_loggerSerial" (cOr "loggerSerial" "")
                |> set "felicity_cloudUserName" (cOr "cloudUserName" "")
                |> set "felicity_cloudPassword" (cOr "cloudPassword" "")
                |> set "felicity_cloudStationId" (cOr "cloudStationId" "")

        "ecoflow_delta" ->
            f0 |> set "ecoflow_serialNumber" (cOr "serialNumber" "")

        "srne_controller" ->
            f0
                |> set "srne_username" (cOr "username" "")
                |> set "srne_password" (cOr "password" "")
                |> set "srne_clientId" (cOr "clientId" "")

        "intelbras_camera" ->
            f0
                |> set "onvif_host" (cOr "host" "")
                |> set "onvif_port" (cOr "port" "80")
                |> set "onvif_username" (cOr "username" "admin")
                |> set "onvif_password" ""
                |> set "onvif_profile"
                    (if c "profile" == Just "main" then
                        "main"

                     else
                        "sub"
                    )

        "bambu_printer" ->
            f0
                |> set "bambu_host" (cOr "host" "")
                |> set "bambu_serial" (cOr "serial" "")
                |> set "bambu_accessCode" ""

        "server" ->
            f0
                |> set "server_host" (cOr "host" d.name)
                |> set "server_bridges" (cList "bridges")
                |> set "server_ips" (cList "ips")
                |> set "server_source"
                    (if c "source" == Just "local" then
                        "local"

                     else
                        "push"
                    )

        "jbd_bms" ->
            f0
                |> set "jbd_address" (cOr "address" "")
                |> set "jbd_name" (cOr "name" "")

        "unipower_bms" ->
            f0
                |> set "unipower_host" (cOr "host" "")
                |> set "unipower_port" (cOr "port" "7020")
                |> set "unipower_slaveId" (cOr "slaveId" "1")

        "battery_bank" ->
            f0

        "label_printer" ->
            f0
                |> set "label_name" (cOr "name" "")
                |> set "label_model" (cOr "model" "WP9525")
                |> set "label_widthMm" (cOr "labelWidthMm" "")
                |> set "label_heightMm" (cOr "labelHeightMm" "")
                |> set "label_dpi" (cOr "dpi" "")

        _ ->
            f0
                |> set "tuya_mode" (cOr "type" "tuya_cloud")
                |> set "tuya_deviceId" (cOr "deviceId" "")
                |> set "tuya_localKey" (cOr "localKey" "")
                |> set "tuya_ip" (cOr "ip" "")
                |> set "tuya_port" (cOr "port" "")
                |> set "tuya_protocolVersion" (cOr "protocolVersion" "3.3")
                -- Shown only: which button of a multi-switch this device is. The server keeps it on save.
                |> set "tuya_switchCode" (cOr "switchCode" "")


{-| A preset fills the map, the capacities and the anchors.
-}
applyPreset : String -> Form -> Form
applyPreset presetId f =
    let
        f1 =
            set "role_batteryPresetId" presetId f
    in
    case Presets.find presetId of
        Just p ->
            { f1 | vsoc = List.map (\( v, s ) -> ( String.fromFloat v, String.fromFloat s )) p.voltageSocMap }
                |> set "role_capacityKwh" (String.fromFloat p.capacityKwh)
                |> set "role_capacityAh" (String.fromFloat p.capacityAh)
                |> set "role_socFullVoltage" (String.fromFloat p.socFullVoltage)
                |> set "role_socEmptyVoltage" (String.fromFloat p.socEmptyVoltage)

        Nothing ->
            f1


isHexPair : String -> Bool
isHexPair s =
    String.length s == 2 && String.all Char.isHexDigit s


{-| `/^[0-9A-Fa-f]{2}([:-][0-9A-Fa-f]{2}){5}$/`
-}
isJbdAddress : String -> Bool
isJbdAddress s =
    String.length s
        == 17
        && (List.range 0 5 |> List.all (\i -> isHexPair (String.slice (i * 3) (i * 3 + 2) s)))
        && (List.range 0 4 |> List.all (\i -> List.member (String.slice (i * 3 + 2) (i * 3 + 3) s) [ ":", "-" ]))


{-| Stands for the translated "devices.unipower.hostInvalid" (the page swaps it in).
-}
unipowerHostInvalid : String
unipowerHostInvalid =
    "devices.unipower.hostInvalid"


{-| The first problem with the form, as the original words it (Nothing = save).
`isNew`: adding, not editing. The two translated messages: "devices.jbd.addressInvalid"
and "devices.payback.needs" (a device counted for payback needs a price and a purchase date).
-}
validate : Bool -> { jbdInvalid : String, paybackNeeds : String } -> Form -> Maybe String
validate isNew msgs f =
    let
        g k =
            get k f

        blank k =
            String.trim (g k) == ""

        t =
            g "type"

        ct =
            g "felicity_connectionType"

        inRange lo hi x =
            case
                if String.all Char.isDigit (String.trim x) then
                    String.toInt (String.trim x)

                else
                    Nothing
            of
                Just n ->
                    n >= lo && n <= hi

                Nothing ->
                    False

        checks =
            [ ( blank "name", "Name is required" )
            , ( t == "felicity_inverter" && ct == "solarman_v5" && blank "felicity_host", "Dongle IP is required for Solarman V5" )
            , ( t == "felicity_inverter" && ct == "solarman_v5" && blank "felicity_loggerSerial", "Logger serial number is required (from dongle sticker)" )
            , ( t == "felicity_inverter" && ct == "modbus_tcp" && blank "felicity_host", "Host IP is required for Modbus TCP" )
            , ( t == "felicity_inverter" && ct == "modbus_rtu" && blank "felicity_serialPort", "Serial port is required for Modbus RTU" )
            , ( t == "srne_controller" && (blank "srne_username" || g "srne_password" == "" || blank "srne_clientId"), "SRNE account email, password and Client ID are required" )
            , ( t == "ecoflow_delta" && blank "ecoflow_serialNumber", "Serial number is required" )
            , ( t == "intelbras_camera" && blank "onvif_host", "Camera IP is required" )
            , ( t == "intelbras_camera" && isNew && g "onvif_password" == "", "Camera password is required" )
            , ( t == "bambu_printer" && (blank "bambu_host" || blank "bambu_serial"), "Printer IP and serial number are required" )
            , ( t == "bambu_printer" && isNew && blank "bambu_accessCode", "LAN access code is required" )
            , ( t == "server" && blank "server_host", "Server host name is required (the name it reports with)" )
            , ( t == "label_printer" && blank "label_name", "Bluetooth name is required" )
            , ( t == "jbd_bms" && not (isJbdAddress (String.trim (g "jbd_address"))), msgs.jbdInvalid )
            , ( f.paybackEnabled && (not ((jsParseFloat (g "payback_price") |> Maybe.withDefault 0) > 0) || g "payback_date" == ""), msgs.paybackNeeds )
            , ( t == "unipower_bms" && blank "unipower_host", unipowerHostInvalid )
            , ( t == "unipower_bms" && not (inRange 1 65535 (g "unipower_port") && inRange 1 247 (g "unipower_slaveId")), "Port must be 1–65535 and battery ID 1–247" )
            , ( String.startsWith "tuya_" t && blank "tuya_deviceId", "Tuya Device ID is required" )
            ]
    in
    checks |> List.filter Tuple.first |> List.head |> Maybe.map Tuple.second


{-| A blank payback order becomes the next free position: the highest order any
device has, plus one.
-}
defaultPaybackOrder : List Device -> Form -> Form
defaultPaybackOrder devices f =
    if get "payback_order" f /= "" then
        f

    else
        let
            highest =
                devices
                    |> List.filterMap (\d -> D.decodeValue (D.at [ "payback", "order" ] D.float) d.metadata |> Result.toMaybe)
                    |> List.foldl max 0
        in
        set "payback_order" (String.fromInt (floor highest + 1)) f


{-| The metadata sent on save: what the device had, with the battery-role keys
set (or dropped when the role is off, as `undefined` is in JSON), and
`payback` rewritten when the form has anything for it (else left as it was).
-}
metadataPayload : D.Value -> Form -> E.Value
metadataPayload existing f =
    let
        g k =
            get k f

        role =
            f.roleBattery

        numOf k =
            if role && g k /= "" then
                jsParseFloat (g k) |> Maybe.map E.float |> Maybe.withDefault E.null |> Just

            else
                Nothing

        strOf k =
            if role && g k /= "" then
                Just (E.string (g k))

            else
                Nothing

        vsoc =
            if role && not (List.isEmpty f.vsoc) then
                f.vsoc
                    |> List.filter (\( v, s ) -> String.trim v /= "" && String.trim s /= "")
                    |> List.map (\( v, s ) -> ( jsParseFloat v |> Maybe.withDefault 0, jsParseFloat s |> Maybe.withDefault 0 ))
                    |> List.sortBy Tuple.first
                    |> E.list (\( v, s ) -> E.object [ ( "voltage", E.float v ), ( "soc", E.float s ) ])
                    |> Just

            else
                Nothing

        roleKeys =
            [ ( "role"
              , if role then
                    Just (E.string "battery")

                else
                    Nothing
              )
            , ( "linkedInverterId", strOf "role_linkedInverterId" )
            , ( "batteryPresetId", strOf "role_batteryPresetId" )
            , ( "capacityKwh", numOf "role_capacityKwh" )
            , ( "capacityAh", numOf "role_capacityAh" )
            , ( "socFullVoltage", numOf "role_socFullVoltage" )
            , ( "socEmptyVoltage", numOf "role_socEmptyVoltage" )
            , ( "voltageSocMap", vsoc )
            ]

        writesPayback =
            f.paybackEnabled || g "payback_price" /= "" || g "payback_date" /= ""

        payback =
            if writesPayback then
                Just
                    (E.object
                        [ ( "enabled", E.bool f.paybackEnabled )
                        , ( "price", E.float (jsParseFloat (g "payback_price") |> Maybe.withDefault 0) )
                        , ( "purchaseDate", E.string (g "payback_date") )
                        , ( "order", E.int (jsParseInt (g "payback_order") |> Maybe.withDefault 0) )
                        ]
                    )

            else
                Nothing

        names =
            List.map Tuple.first roleKeys
                ++ (if writesPayback then
                        [ "payback" ]

                    else
                        []
                   )

        kept =
            D.decodeValue (D.keyValuePairs D.value) existing
                |> Result.withDefault []
                |> List.filter (\( k, _ ) -> not (List.member k names))
                |> List.reverse
    in
    E.object (kept ++ List.filterMap (\( k, v ) -> Maybe.map (Tuple.pair k) v) (roleKeys ++ [ ( "payback", payback ) ]))


{-| The body of POST /api/devices or PUT /api/devices/:id.
-}
payload : Bool -> D.Value -> Form -> E.Value
payload isNew existingMeta f =
    let
        t =
            get "type" f
    in
    E.object
        ((if isNew && t == "server" then
            [ ( "id", E.string ("server-" ++ String.trim (get "server_host" f)) ) ]

          else
            []
         )
            ++ [ ( "name", E.string (get "name" f) )
               , ( "type", E.string t )
               , ( "enabled", E.bool f.enabled )
               , ( "connectionInfo", buildConnectionInfo f )
               , ( "metadata", metadataPayload existingMeta f )
               ]
        )
