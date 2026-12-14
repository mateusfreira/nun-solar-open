module Pages.Rules.Types exposing
    ( Action
    , Cond(..)
    , EcoConfig
    , EcoPreset
    , Fallbacks(..)
    , Rule
    , TriggerResult
    , actionDecoder
    , actionSummary
    , conditionSummary
    , cooldownLabel
    , cooldownOptions
    , describeFailureBehavior
    , directionLabel
    , ecoPresetFor
    , ecoPresets
    , emptyAction
    , emptyChange
    , emptyCondition
    , emptyStale
    , encodeAction
    , encodeCond
    , fallbacks
    , flatten
    , jsString
    , payloadBool
    , payloadString
    , printerCommandLabel
    , printerCommands
    , retryLabel
    , retryOptions
    , ruleDecoder
    , setPayload
    , telegramStep
    , triggerDecoder
    , triggerToast
    , validateActions
    , withFallbacks
    )

{-| Rules as the API sends and takes them, and the pure helpers of the rules
page: summaries, the failure-handling explainer, validation.
-}

import Json.Decode as D
import Json.Encode as E
import Pages.Rules.Ac as Ac



-- CONDITIONS


type Cond
    = Single { deviceId : String, metricName : String, operator : String, value : Float }
    | Time { after : String, before : String }
    | Stale { deviceId : String, metricName : Maybe String, staleMinutes : Int }
    | Change { deviceId : String, metricName : String, direction : String, minDelta : Maybe Float }
    | Compound { logic : String, conditions : List Cond }


emptyCondition : Cond
emptyCondition =
    Single { deviceId = "", metricName = "", operator = ">", value = 0 }


emptyStale : Cond
emptyStale =
    Stale { deviceId = "", metricName = Nothing, staleMinutes = 60 }


emptyChange : Cond
emptyChange =
    Change { deviceId = "", metricName = "", direction = "any", minDelta = Nothing }


condDecoder : D.Decoder Cond
condDecoder =
    D.oneOf
        [ D.field "logic" D.string
            |> D.andThen
                (\logic ->
                    D.field "conditions" (D.list (D.lazy (\_ -> condDecoder)))
                        |> D.map (\cs -> Compound { logic = logic, conditions = cs })
                )
        , D.field "type" D.string
            |> D.andThen
                (\t ->
                    case t of
                        "time" ->
                            D.map2 (\a b -> Time { after = a, before = b })
                                (D.field "after" D.string)
                                (D.field "before" D.string)

                        "stale" ->
                            D.map3 (\d m s -> Stale { deviceId = d, metricName = m, staleMinutes = s })
                                (D.oneOf [ D.field "deviceId" D.string, D.succeed "" ])
                                (D.maybe (D.field "metricName" D.string))
                                (D.oneOf [ D.field "staleMinutes" D.int, D.field "staleMinutes" D.float |> D.map round, D.succeed 60 ])

                        "change" ->
                            D.map4 (\d m dir md -> Change { deviceId = d, metricName = m, direction = dir, minDelta = md })
                                (D.oneOf [ D.field "deviceId" D.string, D.succeed "" ])
                                (D.oneOf [ D.field "metricName" D.string, D.succeed "" ])
                                (D.oneOf [ D.field "direction" D.string, D.succeed "any" ])
                                (D.maybe (D.field "minDelta" D.float))

                        _ ->
                            D.fail "unknown condition type"
                )
        , D.map4 (\d m o v -> Single { deviceId = d, metricName = m, operator = o, value = v })
            (D.oneOf [ D.field "deviceId" D.string, D.succeed "" ])
            (D.oneOf [ D.field "metricName" D.string, D.succeed "" ])
            (D.oneOf [ D.field "operator" D.string, D.succeed ">" ])
            (D.oneOf [ D.field "value" D.float, D.succeed 0 ])
        ]


encodeCond : Cond -> E.Value
encodeCond c =
    case c of
        Single s ->
            E.object
                [ ( "deviceId", E.string s.deviceId )
                , ( "metricName", E.string s.metricName )
                , ( "operator", E.string s.operator )
                , ( "value", E.float s.value )
                ]

        Time t ->
            E.object [ ( "type", E.string "time" ), ( "after", E.string t.after ), ( "before", E.string t.before ) ]

        Stale s ->
            E.object
                ([ ( "type", E.string "stale" ), ( "deviceId", E.string s.deviceId ) ]
                    ++ (case s.metricName of
                            Just m ->
                                [ ( "metricName", E.string m ) ]

                            Nothing ->
                                []
                       )
                    ++ [ ( "staleMinutes", E.int s.staleMinutes ) ]
                )

        Change ch ->
            E.object
                ([ ( "type", E.string "change" )
                 , ( "deviceId", E.string ch.deviceId )
                 , ( "metricName", E.string ch.metricName )
                 , ( "direction", E.string ch.direction )
                 ]
                    ++ (case ch.minDelta of
                            Just d ->
                                [ ( "minDelta", E.float d ) ]

                            Nothing ->
                                []
                       )
                )

        Compound cc ->
            E.object [ ( "logic", E.string cc.logic ), ( "conditions", E.list encodeCond cc.conditions ) ]


{-| The flat conditions shown on a card / edited in the form (nested groups are not shown).
-}
flatten : Cond -> ( List Cond, String )
flatten c =
    case c of
        Compound cc ->
            ( List.filter (not << isCompound) cc.conditions, cc.logic )

        _ ->
            ( [ c ], "AND" )


isCompound : Cond -> Bool
isCompound c =
    case c of
        Compound _ ->
            True

        _ ->
            False


directionLabel : String -> String
directionLabel d =
    case d of
        "up" ->
            "went up"

        "down" ->
            "went down"

        _ ->
            "changed"


deviceNameOr : List { a | id : String, name : String } -> String -> String
deviceNameOr devices id =
    devices
        |> List.filter (\d -> d.id == id)
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault (String.left 8 id)


fmtNum : Float -> String
fmtNum =
    String.fromFloat


conditionSummary : List { a | id : String, name : String } -> Cond -> String
conditionSummary devices c =
    case c of
        Time t ->
            "Time " ++ t.after ++ "–" ++ t.before

        Stale s ->
            deviceNameOr devices s.deviceId
                ++ (s.metricName |> Maybe.map (\m -> "." ++ m) |> Maybe.withDefault "")
                ++ " no data "
                ++ String.fromInt s.staleMinutes
                ++ "m"

        Change ch ->
            deviceNameOr devices ch.deviceId
                ++ "."
                ++ ch.metricName
                ++ " "
                ++ directionLabel ch.direction
                ++ minDeltaText ch.minDelta

        Compound cc ->
            cc.conditions |> List.map (conditionSummary devices) |> String.join (" " ++ cc.logic ++ " ")

        Single s ->
            deviceNameOr devices s.deviceId ++ "." ++ s.metricName ++ " " ++ s.operator ++ " " ++ fmtNum s.value


minDeltaText : Maybe Float -> String
minDeltaText md =
    case md of
        Just d ->
            if d /= 0 then
                " by ≥ " ++ fmtNum d

            else
                ""

        Nothing ->
            ""



-- ACTIONS


type alias EcoConfig =
    { deviceId : String
    , moduleType : Int
    , operateType : String
    , params : List ( String, E.Value )
    }


type Fallbacks
    = Fallbacks (List Action)


type alias Action =
    { kind : String
    , targetDeviceId : Maybe String
    , payload : List ( String, E.Value )
    , config : Maybe EcoConfig
    , onFailure : Fallbacks
    }


fallbacks : Action -> List Action
fallbacks a =
    case a.onFailure of
        Fallbacks l ->
            l


withFallbacks : List Action -> Action -> Action
withFallbacks l a =
    { a | onFailure = Fallbacks l }


emptyAction : Action
emptyAction =
    { kind = "tuya_set_state"
    , targetDeviceId = Just ""
    , payload = [ ( "code", E.string "switch_1" ), ( "value", E.bool True ) ]
    , config = Nothing
    , onFailure = Fallbacks []
    }


telegramStep : Action
telegramStep =
    { kind = "telegram_message"
    , targetDeviceId = Nothing
    , payload = [ ( "message", E.string "" ), ( "chatId", E.string "" ) ]
    , config = Nothing
    , onFailure = Fallbacks []
    }


payloadValue : String -> Action -> Maybe E.Value
payloadValue key a =
    a.payload |> List.filter (\( k, _ ) -> k == key) |> List.head |> Maybe.map Tuple.second


{-| A payload field as text (like JS `String(x || '')`).
-}
payloadString : String -> Action -> String
payloadString key a =
    case payloadValue key a of
        Just v ->
            case D.decodeValue D.string v of
                Ok s ->
                    s

                Err _ ->
                    case D.decodeValue D.float v of
                        Ok f ->
                            if f == 0 then
                                ""

                            else
                                String.fromFloat f

                        Err _ ->
                            case D.decodeValue D.bool v of
                                Ok True ->
                                    "true"

                                _ ->
                                    ""

        Nothing ->
            ""


{-| `true` or `1`.
-}
payloadBool : String -> Action -> Bool
payloadBool key a =
    case payloadValue key a of
        Just v ->
            D.decodeValue D.bool v == Ok True || D.decodeValue D.float v == Ok 1

        Nothing ->
            False


setPayload : String -> Maybe E.Value -> Action -> Action
setPayload key value a =
    let
        rest =
            List.filter (\( k, _ ) -> k /= key) a.payload
    in
    case value of
        Just v ->
            if List.any (\( k, _ ) -> k == key) a.payload then
                { a | payload = List.map (\( k, old ) -> if k == key then ( k, v ) else ( k, old )) a.payload }

            else
                { a | payload = a.payload ++ [ ( key, v ) ] }

        Nothing ->
            { a | payload = rest }


pairsDecoder : D.Decoder (List ( String, E.Value ))
pairsDecoder =
    D.oneOf [ D.keyValuePairs D.value, D.succeed [] ]


ecoConfigDecoder : D.Decoder EcoConfig
ecoConfigDecoder =
    D.map4 EcoConfig
        (D.oneOf [ D.field "deviceId" D.string, D.succeed "" ])
        (D.oneOf [ D.field "moduleType" D.int, D.succeed 0 ])
        (D.oneOf [ D.field "operateType" D.string, D.succeed "" ])
        (D.oneOf [ D.field "params" pairsDecoder, D.succeed [] ])


actionDecoder : D.Decoder Action
actionDecoder =
    D.map5 Action
        (D.field "type" D.string)
        (D.maybe (D.field "targetDeviceId" D.string))
        (D.oneOf [ D.field "payload" pairsDecoder, D.succeed [] ])
        (D.maybe (D.field "config" ecoConfigDecoder))
        (D.oneOf [ D.field "onFailure" (D.list (D.lazy (\_ -> actionDecoder))) |> D.map Fallbacks, D.succeed (Fallbacks []) ])


encodeAction : Action -> E.Value
encodeAction a =
    E.object
        ([ ( "type", E.string a.kind ) ]
            ++ (case a.targetDeviceId of
                    Just t ->
                        [ ( "targetDeviceId", E.string t ) ]

                    Nothing ->
                        []
               )
            ++ [ ( "payload", E.object a.payload ) ]
            ++ (case a.config of
                    Just c ->
                        [ ( "config"
                          , E.object
                                [ ( "deviceId", E.string c.deviceId )
                                , ( "moduleType", E.int c.moduleType )
                                , ( "operateType", E.string c.operateType )
                                , ( "params", E.object c.params )
                                ]
                          )
                        ]

                    Nothing ->
                        []
               )
            ++ (case fallbacks a of
                    [] ->
                        []

                    l ->
                        [ ( "onFailure", E.list encodeAction l ) ]
               )
        )


printerCommands : List ( String, String )
printerCommands =
    [ ( "pause", "Pause print" )
    , ( "resume", "Resume print" )
    , ( "stop", "Stop print" )
    , ( "light_on", "Chamber light on" )
    , ( "light_off", "Chamber light off" )
    ]


printerCommandLabel : String -> String
printerCommandLabel c =
    printerCommands |> List.filter (\( v, _ ) -> v == c) |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault c


{-| DELTA 2 set commands: moduleType must match the module that owns the setting
(1=PD, 2=BMS, 5=MPPT); 255/-1 params mean "keep current value".
-}
type alias EcoPreset =
    { label : String
    , moduleType : Int
    , operateType : String
    , paramKey : String
    , isNumber : Bool
    , min : Int
    , max : Int
    , unit : String
    , extraParams : List ( String, E.Value )
    }


ecoPresets : List EcoPreset
ecoPresets =
    [ EcoPreset "Backup Reserve SOC%" 1 "watthConfig" "bpPowerSoc" True 5 100 "%" [ ( "isConfig", E.int 1 ), ( "minDsgSoc", E.int 0 ), ( "minChgSoc", E.int 0 ) ]
    , EcoPreset "AC Charge Speed (W)" 5 "acChgCfg" "chgWatts" True 200 1200 "W" [ ( "chgPauseFlag", E.int 255 ) ]
    , EcoPreset "AC Output On/Off" 5 "acOutCfg" "enabled" False 0 0 "" [ ( "xboost", E.int 255 ), ( "out_voltage", E.int -1 ), ( "out_freq", E.int 255 ) ]
    , EcoPreset "12V Car Output On/Off" 5 "mpptCar" "enabled" False 0 0 "" []
    , EcoPreset "USB Output On/Off" 1 "dcOutCfg" "enabled" False 0 0 "" []
    , EcoPreset "Max Charge Limit %" 2 "upsConfig" "maxChgSoc" True 50 100 "%" []
    , EcoPreset "Min Discharge Limit %" 2 "dsgCfg" "minDsgSoc" True 0 30 "%" []
    ]


ecoPresetFor : String -> Maybe EcoPreset
ecoPresetFor op =
    ecoPresets |> List.filter (\p -> p.operateType == op) |> List.head


ecoParamText : EcoConfig -> String
ecoParamText c =
    let
        key =
            ecoPresetFor c.operateType |> Maybe.map .paramKey |> Maybe.withDefault ""
    in
    c.params
        |> List.filter (\( k, _ ) -> k == key)
        |> List.head
        |> Maybe.map (\( _, v ) -> jsString v)
        |> Maybe.withDefault "?"


jsString : E.Value -> String
jsString v =
    case D.decodeValue D.string v of
        Ok s ->
            s

        Err _ ->
            case D.decodeValue D.float v of
                Ok f ->
                    String.fromFloat f

                Err _ ->
                    E.encode 0 v


actionSummary : List { a | id : String, name : String } -> Action -> String
actionSummary devices a =
    let
        dName =
            case a.targetDeviceId of
                Just t ->
                    if t == "" then
                        ""

                    else
                        deviceNameOr devices t

                Nothing ->
                    ""
    in
    case a.kind of
        "tuya_set_state" ->
            dName
                ++ " -> "
                ++ (if payloadBool "value" a then
                        "ON"

                    else
                        "OFF"
                   )

        "tcl_set_state" ->
            "❄️ " ++ dName ++ " -> " ++ Ac.summary (Ac.fromPayload a.payload)

        "bambu_command" ->
            "🖨️ " ++ dName ++ " -> " ++ printerCommandLabel (payloadString "command" a)

        "log_event" ->
            "Log: " ++ nonEmpty (payloadString "message" a) "event"

        "webhook" ->
            "Webhook: " ++ nonEmpty (payloadString "url" a) "..."

        "telegram_message" ->
            let
                msg =
                    payloadString "message" a
            in
            "Telegram: "
                ++ (if String.length msg > 40 then
                        String.left 40 msg ++ "..."

                    else
                        nonEmpty msg "..."
                   )
                ++ (if payloadString "photoDeviceId" a /= "" then
                        " 📷"

                    else
                        ""
                   )

        _ ->
            case ( a.kind, a.config ) of
                ( "ecoflow_set_quota", Just c ) ->
                    "EcoFlow: " ++ (ecoPresetFor c.operateType |> Maybe.map .label |> Maybe.withDefault c.operateType) ++ " = " ++ ecoParamText c

                _ ->
                    a.kind


nonEmpty : String -> String -> String
nonEmpty s fallback =
    if s == "" then
        fallback

    else
        s


{-| Every step (and its fallbacks) must be complete; the first problem, located by `where`.
-}
validateActions : List Action -> String -> Maybe String
validateActions list where_ =
    case list of
        [] ->
            Nothing

        a :: rest ->
            let
                own =
                    if (a.kind == "tuya_set_state" || a.kind == "bambu_command") && Maybe.withDefault "" a.targetDeviceId == "" then
                        Just (where_ ++ ": all device actions must have a target device")

                    else if a.kind == "tcl_set_state" && Maybe.withDefault "" a.targetDeviceId == "" then
                        Just (where_ ++ ": air conditioner actions must have an air conditioner selected")

                    else if a.kind == "ecoflow_set_quota" && (a.config |> Maybe.map .deviceId |> Maybe.withDefault "") == "" then
                        Just (where_ ++ ": all EcoFlow actions must have a device selected")

                    else if a.kind == "telegram_message" && payloadString "message" a == "" then
                        Just (where_ ++ ": Telegram actions must have a message")

                    else if not (List.isEmpty (fallbacks a)) then
                        validateActions (fallbacks a) (where_ ++ " → fallback")

                    else
                        Nothing
            in
            case own of
                Just e ->
                    Just e

                Nothing ->
                    validateActions rest where_



-- RULES


type alias Rule =
    { id : String
    , name : String
    , description : Maybe String
    , condition : Cond
    , actions : List Action
    , enabled : Bool
    , cooldownMs : Int
    , lastTriggered : Maybe Int
    , onFailure : List Action
    , onFailurePolicy : String
    , retryAfterMs : Int
    }


ruleDecoder : D.Decoder Rule
ruleDecoder =
    D.succeed Rule
        |> andMap (D.field "id" D.string)
        |> andMap (D.oneOf [ D.field "name" D.string, D.succeed "" ])
        |> andMap (D.maybe (D.field "description" D.string) |> D.map (Maybe.andThen (\s -> if s == "" then Nothing else Just s)))
        |> andMap (D.oneOf [ D.field "condition" condDecoder, D.succeed emptyCondition ])
        |> andMap (D.oneOf [ D.field "actions" (D.list actionDecoder), D.succeed [] ])
        |> andMap (D.oneOf [ D.field "enabled" D.bool, D.succeed True ])
        |> andMap (D.oneOf [ D.field "cooldownMs" D.int, D.succeed 0 ])
        |> andMap (D.oneOf [ D.field "lastTriggered" (D.nullable D.int), D.succeed Nothing ])
        |> andMap (D.oneOf [ D.field "onFailure" (D.list actionDecoder), D.succeed [] ])
        |> andMap (D.oneOf [ D.field "onFailurePolicy" D.string, D.succeed "stop" ])
        |> andMap (D.oneOf [ D.field "retryAfterMs" D.int, D.succeed 300000 ])


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


cooldownOptions : List ( Int, String )
cooldownOptions =
    [ ( 0, "No cooldown" )
    , ( 30000, "30 seconds" )
    , ( 60000, "1 minute" )
    , ( 300000, "5 minutes" )
    , ( 600000, "10 minutes" )
    , ( 1800000, "30 minutes" )
    , ( 3600000, "1 hour" )
    , ( 21600000, "6 hours" )
    , ( 43200000, "12 hours" )
    , ( 86400000, "24 hours" )
    ]


cooldownLabel : Int -> String
cooldownLabel ms =
    cooldownOptions
        |> List.filter (\( v, _ ) -> v == ms)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault (String.fromInt ms ++ "ms")


retryOptions : List ( Int, String )
retryOptions =
    [ ( 60000, "1 min" ), ( 300000, "5 min" ), ( 900000, "15 min" ), ( 1800000, "30 min" ) ]


retryLabel : Int -> String
retryLabel ms =
    retryOptions
        |> List.filter (\( v, _ ) -> v == ms)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault (String.fromInt (round (toFloat ms / 60000)) ++ " min")


plural : Int -> String
plural n =
    if n > 1 then
        "s"

    else
        ""


{-| Plain-language statement of exactly what the engine will do, shown in the form.
-}
describeFailureBehavior : String -> Int -> Int -> Int -> String
describeFailureBehavior policy retryMs ruleFallbackCount stepFallbackCount =
    let
        first =
            if policy == "stop" then
                "If a step fails, the rule STOPS — the steps after it do not run"

            else
                "If a step fails, the rule CONTINUES with the steps after it"

        own =
            if stepFallbackCount > 0 then
                "that step's own " ++ String.fromInt stepFallbackCount ++ " fallback step" ++ plural stepFallbackCount ++ " run first"

            else
                "no per-step fallback is configured"

        ruleLevel =
            if ruleFallbackCount > 0 then
                "then the " ++ String.fromInt ruleFallbackCount ++ " \"if any step fails\" step" ++ plural ruleFallbackCount ++ " below run"

            else
                "no \"if any step fails\" steps are configured"
    in
    first
        ++ "; "
        ++ own
        ++ "; "
        ++ ruleLevel
        ++ "; the rule retries in "
        ++ retryLabel retryMs
        ++ " instead of waiting the full cooldown. "
        ++ "Notifications placed after a step that was skipped (device already in the desired state) are not sent."



-- FORCE-TRIGGER


type alias TriggerResult =
    { success : Bool
    , results : List { kind : String, ok : Bool, error : Maybe String }
    }


triggerDecoder : D.Decoder TriggerResult
triggerDecoder =
    D.map2 TriggerResult
        (D.oneOf [ D.field "success" D.bool, D.succeed False ])
        (D.oneOf
            [ D.field "results"
                (D.list
                    (D.map3 (\k o e -> { kind = k, ok = o, error = e })
                        (D.field "type" D.string)
                        (D.oneOf [ D.field "ok" D.bool, D.succeed False ])
                        (D.maybe (D.field "error" D.string))
                    )
                )
            , D.succeed []
            ]
        )


{-| ( success?, text ) of the toast after a force-trigger.
-}
triggerToast : String -> TriggerResult -> ( Bool, String )
triggerToast ruleName r =
    if r.success then
        ( True, "Rule \"" ++ ruleName ++ "\" triggered successfully. Executed: " ++ String.join ", " (List.map .kind r.results) )

    else
        ( False
        , "Rule \""
            ++ ruleName
            ++ "\" had errors — "
            ++ (r.results
                    |> List.filter (not << .ok)
                    |> List.map (\x -> x.kind ++ ": " ++ Maybe.withDefault "undefined" x.error)
                    |> String.join "; "
               )
        )
