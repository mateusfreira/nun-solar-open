module Pages.Safety.Model exposing
    ( AlarmStart
    , Cond
    , GasState
    , Level(..)
    , Overall
    , Rule
    , SmokeState
    , TempRow
    , alarmStarts
    , alertsOn
    , buildGasRule
    , buildLimitRule
    , buildSmokeRule
    , fmtAgo
    , gasAlertKinds
    , gasCooldown
    , gasCondition
    , gasRule
    , gasSilentMinutes
    , gasState
    , gasGauge
    , gasWarnLel
    , hottest
    , isGasDetector
    , isSmokeDetector
    , levelName
    , levelRank
    , limitRule
    , overall
    , ruleDecoder
    , smokeAlertKinds
    , smokeCondition
    , smokeCooldown
    , smokeRule
    , smokeSilentMinutes
    , smokeState
    , tempGroups
    , tempBarWidth
    , tempKind
    , tempLevel
    , tempRows
    , worst
    )

{-| The Safety page (/safety): smoke and gas detectors and every temperature
NunSolar reads, with the alert rules that watch them. Pure functions: the page
only draws. Same thresholds, conditions and cooldowns as the original
dashboard's safety-model.ts.
-}

import Api exposing (Device, Readings)
import Dict
import Json.Decode as D
import Json.Encode as E
import Regex


hour : Int
hour =
    3600000


{-| The smoke detector sends a battery report every 8 hours: no report for 10 hours means it went quiet.
-}
smokeSilentMinutes : Int
smokeSilentMinutes =
    600


{-| Any gas at all (% of the lower explosive limit) is worth a warning; the detector itself sirens higher up.
-}
gasWarnLel : Float
gasWarnLel =
    5


{-| The online flag is read hourly: none for 3 hours means NunSolar is no longer watching the detector.
-}
gasSilentMinutes : Int
gasSilentMinutes =
    180



-- RULES


{-| The parts of a rule condition the page compares (a missing field is Nothing).
-}
type alias Cond =
    { kind : Maybe String
    , logic : Bool
    , deviceId : Maybe String
    , metricName : Maybe String
    , operator : Maybe String
    , direction : Maybe String
    , value : Maybe Float
    }


type alias Rule =
    { id : String
    , name : String
    , enabled : Bool
    , condition : Cond
    }


condDecoder : D.Decoder Cond
condDecoder =
    let
        opt k =
            D.maybe (D.field k D.string)
    in
    D.map7 Cond
        (opt "type")
        (D.oneOf [ D.field "logic" D.value |> D.map (\_ -> True), D.succeed False ])
        (opt "deviceId")
        (opt "metricName")
        (opt "operator")
        (opt "direction")
        (D.maybe (D.field "value" (D.oneOf [ D.float, D.string |> D.andThen (\s -> String.toFloat s |> Maybe.map D.succeed |> Maybe.withDefault (D.fail "nan")) ])))


ruleDecoder : D.Decoder Rule
ruleDecoder =
    D.map4 Rule
        (D.field "id" D.string)
        (D.oneOf [ D.field "name" D.string, D.succeed "" ])
        (D.oneOf [ D.field "enabled" D.bool, D.succeed True ])
        (D.oneOf [ D.field "condition" condDecoder, D.succeed (Cond Nothing False Nothing Nothing Nothing Nothing Nothing) ])


sameCondition : Cond -> Cond -> Bool
sameCondition a b =
    a.kind == b.kind && a.deviceId == b.deviceId && a.metricName == b.metricName && a.operator == b.operator && a.direction == b.direction


{-| A condition as stored (JSON) and as compared (Cond).
-}
type alias Condition =
    ( E.Value, Cond )


threshold : String -> String -> String -> Float -> Condition
threshold deviceId metric op v =
    ( E.object [ ( "deviceId", E.string deviceId ), ( "metricName", E.string metric ), ( "operator", E.string op ), ( "value", E.float v ) ]
    , Cond Nothing False (Just deviceId) (Just metric) (Just op) Nothing (Just v)
    )


change : String -> String -> String -> Condition
change deviceId metric direction =
    ( E.object [ ( "type", E.string "change" ), ( "deviceId", E.string deviceId ), ( "metricName", E.string metric ), ( "direction", E.string direction ) ]
    , Cond (Just "change") False (Just deviceId) (Just metric) Nothing (Just direction) Nothing
    )


stale : String -> String -> Int -> Condition
stale deviceId metric minutes =
    ( E.object [ ( "type", E.string "stale" ), ( "deviceId", E.string deviceId ), ( "metricName", E.string metric ), ( "staleMinutes", E.int minutes ) ]
    , Cond (Just "stale") False (Just deviceId) (Just metric) Nothing Nothing Nothing
    )


smokeAlertKinds : List String
smokeAlertKinds =
    [ "smoke", "battery", "tamper", "fault", "silent" ]


{-| The condition each smoke alert watches. `smoke` fires on every new alarm, even one already over.
-}
smokeCondition : String -> String -> Condition
smokeCondition kind deviceId =
    case kind of
        "smoke" ->
            change deviceId "smoke_last_alarm_at" "up"

        "battery" ->
            threshold deviceId "smoke_battery" "==" 1

        "tamper" ->
            change deviceId "smoke_tamper" "any"

        "fault" ->
            threshold deviceId "smoke_fault" ">" 0

        _ ->
            stale deviceId "smoke_battery" smokeSilentMinutes


{-| None for smoke (each alarm is its own change), long ones for the slow problems.
-}
smokeCooldown : String -> Int
smokeCooldown kind =
    case kind of
        "battery" ->
            24 * hour

        "fault" ->
            6 * hour

        "silent" ->
            12 * hour

        _ ->
            0


findRule : List Rule -> Condition -> Maybe Rule
findRule rules ( _, want ) =
    rules |> List.filter (\r -> sameCondition r.condition want) |> List.head


smokeRule : List Rule -> String -> String -> Maybe Rule
smokeRule rules kind deviceId =
    findRule rules (smokeCondition kind deviceId)


gasAlertKinds : List String
gasAlertKinds =
    [ "gas", "co", "level", "fault", "selfTest", "offline", "silent" ]


{-| The condition each gas alert watches. `gas` and `co` fire on every new alarm, even one already over.
-}
gasCondition : String -> String -> Condition
gasCondition kind deviceId =
    case kind of
        "gas" ->
            change deviceId "gas_last_alarm_at" "up"

        "co" ->
            change deviceId "co_last_alarm_at" "up"

        "level" ->
            threshold deviceId "gas_level" ">=" gasWarnLel

        "fault" ->
            threshold deviceId "gas_fault" ">" 0

        "selfTest" ->
            threshold deviceId "gas_self_test" "==" 0

        "offline" ->
            threshold deviceId "gas_online" "==" 0

        _ ->
            stale deviceId "gas_online" gasSilentMinutes


gasCooldown : String -> Int
gasCooldown kind =
    case kind of
        "level" ->
            hour // 2

        "fault" ->
            6 * hour

        "selfTest" ->
            24 * hour

        "offline" ->
            3 * hour

        "silent" ->
            12 * hour

        _ ->
            0


gasRule : List Rule -> String -> String -> Maybe Rule
gasRule rules kind deviceId =
    findRule rules (gasCondition kind deviceId)


telegram : String -> E.Value
telegram message =
    E.list identity [ E.object [ ( "type", E.string "telegram_message" ), ( "payload", E.object [ ( "message", E.string message ), ( "chatId", E.string "" ) ] ) ] ]


ruleBody : { name : String, message : String } -> E.Value -> Int -> E.Value
ruleBody text condition cooldown =
    E.object
        [ ( "name", E.string text.name )
        , ( "enabled", E.bool True )
        , ( "condition", condition )
        , ( "actions", telegram text.message )
        , ( "cooldownMs", E.int cooldown )
        ]


buildSmokeRule : String -> String -> { name : String, message : String } -> E.Value
buildSmokeRule kind deviceId text =
    ruleBody text (Tuple.first (smokeCondition kind deviceId)) (smokeCooldown kind)


buildGasRule : String -> String -> { name : String, message : String } -> E.Value
buildGasRule kind deviceId text =
    ruleBody text (Tuple.first (gasCondition kind deviceId)) (gasCooldown kind)


buildLimitRule : TempRow -> Float -> { name : String, message : String } -> E.Value
buildLimitRule row limit text =
    ruleBody text (Tuple.first (threshold row.device.id row.metric ">" limit)) hour



-- DETECTORS


type Level
    = Alarm
    | Warn
    | Clear
    | Unknown


levelName : Level -> String
levelName l =
    case l of
        Alarm ->
            "alarm"

        Warn ->
            "warn"

        Clear ->
            "ok"

        Unknown ->
            "unknown"


category : Device -> Maybe String
category d =
    Api.connString "category" d


value : Readings -> Device -> String -> Maybe Float
value readings d k =
    Api.metric d.id k readings |> Maybe.map .value


newest : Readings -> Device -> List String -> Maybe Int
newest readings d metrics =
    metrics |> List.filterMap (\k -> Api.metric d.id k readings |> Maybe.map .timestamp) |> List.maximum


flag : Maybe Float -> Maybe Bool
flag =
    Maybe.map (\v -> v == 1)


isSmokeDetector : Readings -> Device -> Bool
isSmokeDetector readings d =
    category d == Just "ywbj" || Api.metric d.id "smoke_alarm" readings /= Nothing


type alias SmokeState =
    { device : Device
    , level : Level
    , alarm : Maybe Bool
    , battery : Maybe Float -- 1 low, 2 middle, 3 high
    , tamper : Maybe Bool
    , fault : Maybe Float
    , lastReportAt : Maybe Int -- newest report from the detector (any event)
    , silent : Bool
    , lastAlarmAt : Maybe Float
    , problems : List String -- i18n keys
    }


smokeState : Readings -> Int -> Device -> SmokeState
smokeState readings now d =
    let
        v =
            value readings d

        lastReportAt =
            newest readings d [ "smoke_alarm", "smoke_tamper", "smoke_battery", "smoke_fault" ]

        silent =
            case lastReportAt of
                Nothing ->
                    True

                Just t ->
                    now - t > smokeSilentMinutes * 60000

        alarm =
            flag (v "smoke_alarm")

        battery =
            v "smoke_battery"

        fault =
            v "smoke_fault"

        problems =
            List.filterMap identity
                [ if battery == Just 1 then
                    Just "safety.smoke.problem.battery"

                  else
                    Nothing
                , if truthy fault then
                    Just "safety.smoke.problem.fault"

                  else
                    Nothing
                , if silent && lastReportAt /= Nothing then
                    Just "safety.smoke.problem.silent"

                  else
                    Nothing
                ]

        level =
            if alarm == Just True then
                Alarm

            else if lastReportAt == Nothing then
                Unknown

            else if not (List.isEmpty problems) then
                Warn

            else
                Clear
    in
    { device = d
    , level = level
    , alarm = alarm
    , battery = battery
    , tamper = flag (v "smoke_tamper")
    , fault = fault
    , lastReportAt = lastReportAt
    , silent = silent
    , lastAlarmAt = v "smoke_last_alarm_at"
    , problems = problems
    }


{-| A JavaScript truthy number: present and not 0.
-}
truthy : Maybe Float -> Bool
truthy m =
    case m of
        Just x ->
            x /= 0 && not (isNaN x)

        Nothing ->
            False


isGasDetector : Readings -> Device -> Bool
isGasDetector readings d =
    category d == Just "rqbj" || Api.metric d.id "gas_alarm" readings /= Nothing


type alias GasState =
    { device : Device
    , level : Level
    , gasAlarm : Maybe Bool
    , coAlarm : Maybe Bool
    , gasLevel : Maybe Float -- %LEL
    , coValue : Maybe Float -- raw co_value DP (its unit is unconfirmed)
    , fault : Maybe Float
    , selfTest : Maybe Float -- 1 passed, 0 failed, 0.5 running
    , preheat : Bool
    , online : Maybe Bool
    , onlineAt : Maybe Int
    , lastReportAt : Maybe Int
    , silent : Bool
    , lastGasAlarmAt : Maybe Float
    , lastCoAlarmAt : Maybe Float
    , problems : List String
    }


gasState : Readings -> Int -> Device -> GasState
gasState readings now d =
    let
        v =
            value readings d

        lastReportAt =
            newest readings d [ "gas_alarm", "gas_level", "co_alarm", "co_value", "gas_fault", "gas_self_test", "gas_preheat", "gas_online" ]

        onlineAt =
            Api.metric d.id "gas_online" readings |> Maybe.map .timestamp

        silent =
            case onlineAt of
                Just t ->
                    now - t > gasSilentMinutes * 60000

                Nothing ->
                    False

        gasAlarm =
            flag (v "gas_alarm")

        coAlarm =
            flag (v "co_alarm")

        gasLevel =
            v "gas_level"

        fault =
            v "gas_fault"

        selfTest =
            v "gas_self_test"

        preheat =
            v "gas_preheat" == Just 1

        online =
            flag (v "gas_online")

        when c key =
            if c then
                Just key

            else
                Nothing

        problems =
            List.filterMap identity
                [ when (gasAlarm /= Just True && Maybe.withDefault 0 gasLevel > 0) "safety.gas.problem.level"
                , when (online == Just False) "safety.gas.problem.offline"
                , when silent "safety.gas.problem.silent"
                , when (truthy fault) "safety.gas.problem.fault"
                , when (selfTest == Just 0) "safety.gas.problem.selfTest"
                , when preheat "safety.gas.problem.preheat"
                ]

        level =
            if gasAlarm == Just True || coAlarm == Just True then
                Alarm

            else if lastReportAt == Nothing then
                Unknown

            else if not (List.isEmpty problems) then
                Warn

            else
                Clear
    in
    { device = d
    , level = level
    , gasAlarm = gasAlarm
    , coAlarm = coAlarm
    , gasLevel = gasLevel
    , coValue = v "co_value"
    , fault = fault
    , selfTest = selfTest
    , preheat = preheat
    , online = online
    , onlineAt = onlineAt
    , lastReportAt = lastReportAt
    , silent = silent
    , lastGasAlarmAt = v "gas_last_alarm_at"
    , lastCoAlarmAt = v "co_last_alarm_at"
    , problems = problems
    }



-- TEMPERATURES


tempGroups : List String
tempGroups =
    [ "batteries", "power", "rooms", "other" ]


matches : String -> String -> Bool
matches pattern s =
    case Regex.fromString pattern of
        Just re ->
            Regex.contains re s

        Nothing ->
            False


{-| Which metrics are temperatures worth watching: (group, label key, suggested limit).
Set-points and printer nozzle/bed are left out.
-}
tempKind : String -> Maybe ( String, String, Float )
tempKind metric =
    if matches "^battery_temperature(_\\d+)?$" metric then
        Just ( "batteries", "safety.temp.kind.battery", 45 )

    else if matches "^inverter_stage_temperature(_\\d+)?$" metric then
        Just ( "power", "safety.temp.kind.stage", 65 )

    else if matches "^inverter_temperature(_\\d+)?$" metric then
        Just ( "power", "safety.temp.kind.inverter", 60 )

    else if metric == "ac_room_temp" then
        Just ( "rooms", "safety.temp.kind.room", 35 )

    else if metric == "temperature" then
        Just ( "rooms", "safety.temp.kind.outside", 38 )

    else if metric == "water_temperature" then
        Just ( "other", "safety.temp.kind.water", 32 )

    else if metric == "chamber_temp" then
        Just ( "other", "safety.temp.kind.chamber", 60 )

    else
        Nothing


type alias TempRow =
    { key : String
    , device : Device
    , metric : String
    , unit : Maybe Int -- number suffix of a per-unit metric (inverter_temperature_2 → 2)
    , group : String
    , label : String
    , value : Float
    , at : Int
    , stale : Bool
    , suggested : Float
    , rule : Maybe Rule
    , limit : Maybe Float
    , level : String -- hot | near | ok | stale
    }


{-| An alert rule on exactly this device + metric, "above X".
-}
limitRule : List Rule -> String -> String -> Maybe Rule
limitRule rules deviceId metric =
    rules
        |> List.filter
            (\r ->
                let
                    c =
                        r.condition
                in
                c.kind == Nothing && not c.logic && c.deviceId == Just deviceId && c.metricName == Just metric && (c.operator == Just ">" || c.operator == Just ">=")
            )
        |> List.head


unitSuffix : String -> Maybe Int
unitSuffix metric =
    case String.split "_" metric |> List.reverse of
        last :: _ :: _ ->
            String.toInt last

        _ ->
            Nothing


tempRows : List Device -> Readings -> List Rule -> Int -> List TempRow
tempRows devices readings rules now =
    let
        rowsOf d =
            Dict.get d.id readings
                |> Maybe.withDefault Dict.empty
                |> Dict.toList
                |> List.filterMap
                    (\( metric, r ) ->
                        tempKind metric
                            |> Maybe.map
                                (\( group, label, suggested ) ->
                                    let
                                        rule =
                                            limitRule rules d.id metric

                                        limit =
                                            rule |> Maybe.andThen (\x -> if x.enabled then x.condition.value else Nothing)

                                        isStale =
                                            now - r.timestamp > 2 * hour

                                        against =
                                            Maybe.withDefault suggested limit

                                        level =
                                            if isStale then
                                                "stale"

                                            else if r.value > against then
                                                "hot"

                                            else if r.value > against - 5 then
                                                "near"

                                            else
                                                "ok"
                                    in
                                    { key = d.id ++ ":" ++ metric
                                    , device = d
                                    , metric = metric
                                    , unit = unitSuffix metric
                                    , group = group
                                    , label = label
                                    , value = r.value
                                    , at = r.timestamp
                                    , stale = isStale
                                    , suggested = suggested
                                    , rule = rule
                                    , limit = limit
                                    , level = level
                                    }
                                )
                    )

        groupIndex g =
            List.indexedMap Tuple.pair tempGroups |> List.filter (\( _, x ) -> x == g) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault 9
    in
    devices
        |> List.filter .enabled
        |> List.concatMap rowsOf
        |> List.sortWith
            (\a b ->
                case compare (groupIndex a.group) (groupIndex b.group) of
                    EQ ->
                        case compare (String.toLower a.device.name) (String.toLower b.device.name) of
                            EQ ->
                                compare a.metric b.metric

                            o ->
                                o

                    o ->
                        o
            )



-- SUMMARY


type alias Overall =
    { level : Level -- Alarm, Warn or Clear
    , smoke : List SmokeState
    , gas : List GasState
    , hot : List TempRow
    , warn : Int
    }


overall : List SmokeState -> List TempRow -> List GasState -> Overall
overall smoke temps gas =
    let
        hot =
            List.filter (\r -> r.level == "hot") temps

        alarms =
            List.filter (\s -> s.level == Alarm) smoke

        gasAlarms =
            List.filter (\g -> g.level == Alarm) gas

        needsCare l =
            l == Warn || l == Unknown

        warn =
            List.length (List.filter (.level >> needsCare) smoke) + List.length (List.filter (.level >> needsCare) gas)

        level =
            if not (List.isEmpty alarms && List.isEmpty gasAlarms && List.isEmpty hot) then
                Alarm

            else if warn > 0 then
                Warn

            else
                Clear
    in
    { level = level, smoke = alarms, gas = gasAlarms, hot = hot, warn = warn }



-- HISTORY


type alias AlarmStart =
    { at : Int, metric : String }


{-| When each alarm started (the metric going to 1), from rows in any order, oldest first.
-}
alarmStarts : String -> List ( Int, Float ) -> List AlarmStart
alarmStarts metric rows =
    rows
        |> List.sortBy Tuple.first
        |> List.foldl
            (\( at, v ) ( prev, acc ) ->
                if v == 1 && prev /= 1 then
                    ( v, { at = at, metric = metric } :: acc )

                else
                    ( v, acc )
            )
            ( 0, [] )
        |> Tuple.second
        |> List.reverse


{-| `fmtAgo` of the original: "45 s", "20 min", "2 h".
-}
fmtAgo : Int -> String
fmtAgo ms =
    let
        s =
            max 0 (round (toFloat ms / 1000))

        mins =
            round (toFloat s / 60)
    in
    if s < 90 then
        String.fromInt s ++ " s"

    else if mins < 90 then
        String.fromInt mins ++ " min"

    else
        String.fromInt (round (toFloat mins / 60)) ++ " h"



-- STATUS HERO


{-| How bad a level is: alarm 3, warn 2, unknown 1, ok 0.
-}
levelRank : Level -> Int
levelRank l =
    case l of
        Alarm ->
            3

        Warn ->
            2

        Unknown ->
            1

        Clear ->
            0


{-| The worst item (the first one among equals): the detector a hero tile shows.
-}
worst : (a -> Level) -> List a -> Maybe a
worst levelOf =
    List.foldl
        (\x acc ->
            case acc of
                Nothing ->
                    Just x

                Just a ->
                    if levelRank (levelOf x) > levelRank (levelOf a) then
                        Just x

                    else
                        acc
        )
        Nothing


{-| The temperatures tile: alarm when one is above its limit, warn when one is near it, unknown with none.
-}
tempLevel : List TempRow -> Level
tempLevel temps =
    if List.any (\r -> r.level == "hot") temps then
        Alarm

    else if List.any (\r -> r.level == "near") temps then
        Warn

    else if List.isEmpty temps then
        Unknown

    else
        Clear


{-| The hottest fresh reading (the first one among equals).
-}
hottest : List TempRow -> Maybe TempRow
hottest =
    List.filter (not << .stale)
        >> List.foldl
            (\r acc ->
                case acc of
                    Just a ->
                        if r.value > a.value then
                            Just r

                        else
                            acc

                    Nothing ->
                        Just r
            )
            Nothing


{-| How many of the alerts are on.
-}
alertsOn : List (Maybe Rule) -> Int
alertsOn =
    List.filter (Maybe.map .enabled >> Maybe.withDefault False) >> List.length


{-| The gas meter: (fill % of a 0–20 % LEL bar, tone class) — full above 20 %.
-}
gasGauge : GasState -> ( Float, String )
gasGauge g =
    let
        pct =
            clamp 0 100 (Maybe.withDefault 0 g.gasLevel)

        tone =
            if g.gasAlarm == Just True then
                " is-alarm"

            else if pct >= gasWarnLel then
                " is-warn"

            else if pct > 0 then
                " is-some"

            else
                ""
    in
    ( min 100 (pct / 20 * 100), tone )


{-| Width (%) of a temperature's bar against its limit (or the suggested one), at least 2.
-}
tempBarWidth : TempRow -> Float
tempBarWidth row =
    max 2 (min 100 (row.value / Maybe.withDefault row.suggested row.limit * 100))
