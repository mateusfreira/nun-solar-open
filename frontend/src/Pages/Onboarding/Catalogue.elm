module Pages.Onboarding.Catalogue exposing
    ( Field
    , FieldKind(..)
    , Flow(..)
    , Link
    , PromptMode(..)
    , PromptText
    , Provider
    , agentPrompt
    , all
    , defaults
    , find
    , groups
    , missingFields
    , ordered
    )

{-| One descriptor per connector (packages/shared/src/onboarding/catalogue.ts)
and the prompt a person hands to their own AI (agent-prompt.ts). Wording lives
in the locale files under `onboarding.<id>.*`.
-}

import Dict exposing (Dict)


type Flow
    = Account
    | Lan
    | Handoff
    | Bridge
    | Local
    | Nearby


type FieldKind
    = Email
    | Secret
    | TextField
    | Select
    | Host


type alias Field =
    { key : String
    , kind : FieldKind
    , required : Bool
    , placeholder : Maybe String
    , options : List String
    , defaultValue : Maybe String
    }


type alias Link =
    { label : String, url : String }


type alias Provider =
    { id : String
    , group : String
    , deviceTypes : List String
    , brand : String
    , flow : Flow
    , fields : List Field
    , needs : Int
    , howToSteps : Int
    , links : List Link
    , firstDataSeconds : Int
    , canScan : Bool
    }


field : String -> FieldKind -> Bool -> Field
field key kind required =
    { key = key, kind = kind, required = required, placeholder = Nothing, options = [], defaultValue = Nothing }


withPlaceholder : String -> Field -> Field
withPlaceholder p f =
    { f | placeholder = Just p }


withDefault : String -> Field -> Field
withDefault d f =
    { f | defaultValue = Just d }


withOptions : List String -> Field -> Field
withOptions o f =
    { f | options = o }


provider : String -> String -> List String -> String -> Flow -> List Field -> ( Int, Int ) -> List Link -> Int -> Provider
provider id group types brand flow fields ( needs, howTo ) links firstData =
    { id = id
    , group = group
    , deviceTypes = types
    , brand = brand
    , flow = flow
    , fields = fields
    , needs = needs
    , howToSteps = howTo
    , links = links
    , firstDataSeconds = firstData
    , canScan = False
    }


all : List Provider
all =
    [ provider "felicity"
        "solar"
        [ "felicity_inverter" ]
        "Felicity Solar"
        Account
        [ field "username" Email True |> withPlaceholder "you@example.com", field "password" Secret True ]
        ( 2, 3 )
        []
        75
    , provider "ecoflow"
        "solar"
        [ "ecoflow_delta" ]
        "EcoFlow"
        Account
        [ field "accessKey" TextField True
        , field "secretKey" Secret True
        , field "region" Select True |> withOptions [ "global", "eu", "us" ] |> withDefault "global"
        ]
        ( 2, 4 )
        [ { label = "EcoFlow Developer Platform", url = "https://developer.ecoflow.com" } ]
        20
    , provider "srne"
        "solar"
        [ "srne_controller" ]
        "SRNE"
        Account
        [ field "username" Email True |> withPlaceholder "you@example.com"
        , field "password" Secret True
        , field "clientId" TextField True |> withPlaceholder "WIFI-XXXXXXXX"
        ]
        ( 2, 3 )
        []
        45
    , provider "jbd" "solar" [ "jbd_bms" ] "XiaoXiang" Nearby [] ( 2, 3 ) [] 20
    , provider "tuya"
        "home"
        [ "tuya_switch", "tuya_plug", "tuya_sensor" ]
        "Tuya"
        Account
        [ field "accessKey" TextField True
        , field "secretKey" Secret True
        , field "region" Select True |> withOptions [ "us", "us-e", "eu", "eu-w", "cn", "in" ] |> withDefault "us"
        ]
        ( 3, 5 )
        [ { label = "Tuya Developer Platform", url = "https://platform.tuya.com" } ]
        75
    , provider "tcl"
        "home"
        [ "tcl_ac" ]
        "TCL"
        Account
        [ field "username" Email True |> withPlaceholder "you@example.com", field "password" Secret True ]
        ( 2, 3 )
        []
        75
    , let
        p =
            provider "intelbras"
                "cameras"
                [ "intelbras_camera" ]
                "Intelbras"
                Lan
                [ field "host" Host True |> withPlaceholder "192.168.1.40"
                , field "username" TextField True |> withDefault "admin"
                , field "password" Secret True
                , field "port" TextField False |> withDefault "80"
                ]
                ( 2, 3 )
                []
                45
      in
      { p | canScan = True }
    , provider "nest"
        "cameras"
        [ "nest_camera" ]
        "Google Nest"
        Handoff
        []
        ( 2, 3 )
        [ { label = "Google Device Access console", url = "https://console.nest.google.com/device-access" } ]
        60
    , provider "bambu"
        "more"
        [ "bambu_printer" ]
        "Bambu Lab"
        Lan
        [ field "host" Host True |> withPlaceholder "192.168.1.60", field "serial" TextField True, field "accessCode" Secret True ]
        ( 3, 3 )
        []
        20
    , provider "byd"
        "more"
        [ "byd_car" ]
        "BYD"
        Bridge
        [ field "bridgeUrl" TextField True |> withPlaceholder "http://<bridge address>:<port>", field "bridgeToken" Secret True ]
        ( 2, 3 )
        []
        120
    , provider "label_printer"
        "more"
        [ "label_printer" ]
        "Label printer"
        Local
        [ field "name" TextField True |> withPlaceholder "9525#0952525475839", field "model" TextField False |> withDefault "WP9525" ]
        ( 2, 3 )
        []
        0
    ]


groups : List String
groups =
    [ "solar", "home", "cameras", "more" ]


find : String -> Maybe Provider
find id =
    List.filter (\p -> p.id == id) all |> List.head


{-| Catalogue order, known ids only, no duplicates.
-}
ordered : List String -> List String
ordered ids =
    all |> List.map .id |> List.filter (\id -> List.member id ids)


defaults : Provider -> Dict String String
defaults p =
    p.fields |> List.map (\f -> ( f.key, Maybe.withDefault "" f.defaultValue )) |> Dict.fromList


{-| Missing or empty required fields, given what was typed.
-}
missingFields : Provider -> Dict String String -> List String
missingFields p values =
    p.fields
        |> List.filter
            (\f ->
                f.required
                    && (String.trim
                            (case Dict.get f.key values of
                                Just v ->
                                    v

                                Nothing ->
                                    Maybe.withDefault "" f.defaultValue
                            )
                            == ""
                       )
            )
        |> List.map .key



-- AGENT PROMPT


type PromptMode
    = Api
    | Guide


type alias PromptText =
    { needs : List String
    , howTo : List String
    , fieldLabels : Dict String String
    }


errorCodes : String
errorCodes =
    "bad_credentials | unreachable | timeout | quota | invalid_input | not_configured | failed"


credentialExample : Provider -> Dict String String -> String
credentialExample p labels =
    let
        entries =
            p.fields
                |> List.map
                    (\f ->
                        let
                            label =
                                Dict.get f.key labels |> Maybe.withDefault f.key

                            v =
                                if f.kind == Select && not (List.isEmpty f.options) then
                                    String.join "|" f.options

                                else
                                    "<" ++ label ++ ">"
                        in
                        "\"" ++ f.key ++ "\": \"" ++ v ++ "\""
                    )
    in
    "{\"credentials\": {" ++ String.join ", " entries ++ "}}"


trimSlashes : String -> String
trimSlashes s =
    if String.endsWith "/" s then
        trimSlashes (String.dropRight 1 s)

    else
        s


{-| The text a person hands to their own AI assistant. Never holds a credential.
-}
agentPrompt : { provider : Provider, baseUrl : String, mode : PromptMode, replyLanguage : String, text : PromptText } -> String
agentPrompt input =
    let
        p =
            input.provider

        baseUrl =
            trimSlashes input.baseUrl

        api =
            baseUrl ++ "/api/onboarding"

        intro =
            [ "You are helping me connect my " ++ p.brand ++ " equipment to NunSolar, my home energy dashboard, which runs at " ++ baseUrl ++ "."
            , "Answer me in " ++ input.replyLanguage ++ "."
            , ""
            , "## What you need from me"
            ]
                ++ List.map (\n -> "- " ++ n) input.text.needs
                ++ [ "", "## How to get it" ]
                ++ List.indexedMap (\i s -> String.fromInt (i + 1) ++ ". " ++ s) input.text.howTo
                ++ (if List.isEmpty p.links then
                        []

                    else
                        [ "", "Official pages:" ] ++ List.map (\l -> "- " ++ l.label ++ ": " ++ l.url) p.links
                   )

        optional =
            p.fields |> List.filter (not << .required) |> List.map .key
    in
    if input.mode == Guide || p.flow == Handoff then
        String.join "\n"
            (intro
                ++ [ ""
                   , "## What to do"
                   , "Walk me through the steps above one at a time and wait for me after each one."
                   , "When I have everything, tell me to open " ++ baseUrl ++ "/devices/add?providers=" ++ p.id ++ " and enter the values in the " ++ p.brand ++ " step myself."
                   , ""
                   , "## Rules"
                   , "- Never ask me to paste a password or secret key into this chat; I will type those into NunSolar."
                   , "- If a step does not match what I see on screen, say so and ask me what I see instead of guessing."
                   ]
            )

    else
        String.join "\n"
            (intro
                ++ [ ""
                   , "## Connecting (NunSolar API)"
                   , "Everything is JSON over HTTP at " ++ api ++ ". Use only the endpoints below."
                   , ""
                   , "1. Verify and list what was found:"
                   , "   POST " ++ api ++ "/" ++ p.id ++ "/connect"
                   , "   " ++ credentialExample p input.text.fieldLabels
                   ]
                ++ (if List.isEmpty optional then
                        []

                    else
                        [ "   Optional fields, leave out when unknown: " ++ String.join ", " optional ++ "." ]
                   )
                ++ [ "   Success: {\"sessionId\": \"...\", \"account\": {\"label\": \"...\"}, \"devices\": [{\"key\": \"...\", \"name\": \"...\", \"detail\": \"...\", \"alreadyAdded\": false}]}"
                   , "   Failure: {\"code\": \"" ++ errorCodes ++ "\", \"error\": \"plain explanation\", \"field\": \"which value is wrong\"}"
                   , "   On failure, explain the problem to me in plain words and help me fix it. Do not retry more than twice."
                   , ""
                   , "2. Show me the names that came back (skip the ones with \"alreadyAdded\": true), ask which I want, then add them:"
                   , "   POST " ++ api ++ "/" ++ p.id ++ "/devices"
                   , "   {\"sessionId\": \"<from step 1>\", \"devices\": [{\"key\": \"<key>\", \"name\": \"<name I picked>\"}]}"
                   , "   Answer: {\"results\": [{\"key\": \"...\", \"ok\": true, \"deviceId\": \"...\", \"name\": \"...\"}]}"
                   , ""
                   , "3. Confirm they are reporting:"
                   , "   GET " ++ api ++ "/status?ids=<deviceId>,<deviceId>"
                   , "   Answer: {\"devices\": [{\"id\": \"...\", \"name\": \"...\", \"state\": \"starting|waiting|live|retrying|failed|ready\", \"summary\": \"...\", \"error\": \"...\"}]}"
                   , "   Check every 5 seconds for up to " ++ String.fromInt (max 60 (p.firstDataSeconds * 2)) ++ " seconds, until each device is \"live\" (or \"ready\"). Then tell me each device's state and summary."
                   , ""
                   , "## Rules"
                   , "- Ask me for each value. Never guess or invent a credential."
                   , "- Send credentials only to " ++ baseUrl ++ ". Do not print them back to me, write them to a file, or include them in any other request."
                   , "- Do not call anything outside " ++ api ++ "."
                   , "- Do not add a device I did not confirm."
                   , "- If you cannot make HTTP requests to " ++ baseUrl ++ ", say so plainly. Then walk me through \"How to get it\" and tell me to enter the values at " ++ baseUrl ++ "/devices/add?providers=" ++ p.id ++ "."
                   ]
            )
