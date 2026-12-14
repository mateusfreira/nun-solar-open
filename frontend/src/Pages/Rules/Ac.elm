module Pages.Rules.Ac exposing
    ( Settings
    , defaultCooldownMs
    , fanLabel
    , fans
    , fromPayload
    , minCooldownMs
    , modeLabel
    , modes
    , summary
    , tempMax
    , tempMin
    , toPayload
    )

{-| A TCL air conditioner as a rule step (`tcl_set_state`): the editor's
settings (power, optional setpoint / mode / fan) and the payload the rule
engine sends through the TCL cloud (`{ commands: [{ code, value }] }`, the same
codes as POST /api/devices/:id/command).
-}

import Json.Decode as D
import Json.Encode as E


type alias Settings =
    { power : Bool
    , temp : Maybe Int
    , mode : Maybe String
    , fan : Maybe String
    }


tempMin : Int
tempMin =
    16


tempMax : Int
tempMax =
    31


{-| ac\_mode order (TCL workMode 0-4).
-}
modes : List String
modes =
    [ "auto", "cool", "dehumidify", "fan", "heat" ]


fans : List String
fans =
    [ "auto", "low", "mid", "high", "turbo" ]


{-| A compressor must rest between starts: rules driving an AC should not fire more often than this.
-}
minCooldownMs : Int
minCooldownMs =
    600000


{-| What the editor proposes when an AC step is added to a rule with a shorter cooldown.
-}
defaultCooldownMs : Int
defaultCooldownMs =
    1800000


clamp_ : Float -> Int
clamp_ f =
    clamp tempMin tempMax (round f)


modeLabel : String -> String
modeLabel m =
    case m of
        "auto" ->
            "Auto"

        "cool" ->
            "Cool"

        "dehumidify" ->
            "Dry"

        "fan" ->
            "Fan"

        "heat" ->
            "Heat"

        _ ->
            m


fanLabel : String -> String
fanLabel f =
    case f of
        "auto" ->
            "Auto"

        "low" ->
            "Low"

        "mid" ->
            "Medium"

        "high" ->
            "High"

        "turbo" ->
            "Turbo"

        _ ->
            f


type Val
    = Num Float
    | Txt String
    | Flag Bool


valDecoder : D.Decoder Val
valDecoder =
    D.oneOf [ D.map Flag D.bool, D.map Num D.float, D.map Txt D.string ]


toNum : Val -> Maybe Float
toNum v =
    case v of
        Num f ->
            Just f

        Txt s ->
            String.toFloat (String.trim s)

        Flag b ->
            Just
                (if b then
                    1

                 else
                    0
                )


truthy : Val -> Bool
truthy v =
    case v of
        Flag b ->
            b

        Num f ->
            f == 1

        Txt s ->
            List.member (String.toLower s) [ "1", "true", "on" ]


nth : Int -> List String -> Maybe String
nth i l =
    List.head (List.drop i l)


asMode : Val -> Maybe String
asMode v =
    case v of
        Txt s ->
            case String.toInt s of
                Just i ->
                    nth i modes

                Nothing ->
                    if List.member (String.toLower s) modes then
                        Just (String.toLower s)

                    else
                        Nothing

        Num f ->
            nth (round f) modes

        Flag _ ->
            Nothing


fanOfInt : Int -> Maybe String
fanOfInt i =
    case i of
        0 ->
            Just "auto"

        1 ->
            Just "low"

        2 ->
            Just "low"

        3 ->
            Just "mid"

        4 ->
            Just "mid"

        5 ->
            Just "high"

        6 ->
            Just "turbo"

        _ ->
            Nothing


asFan : Val -> Maybe String
asFan v =
    case v of
        Txt s ->
            case String.toInt s of
                Just i ->
                    fanOfInt i

                Nothing ->
                    let
                        l =
                            String.toLower s
                    in
                    if l == "medium" then
                        Just "mid"

                    else if List.member l fans then
                        Just l

                    else
                        Nothing

        Num f ->
            fanOfInt (round f)

        Flag _ ->
            Nothing


commandDecoder : D.Decoder ( String, Val )
commandDecoder =
    D.map2 Tuple.pair (D.field "code" D.string) (D.oneOf [ D.field "value" valDecoder, D.succeed (Txt "") ])


commandsOf : List ( String, E.Value ) -> List ( String, Val )
commandsOf payload =
    let
        get k =
            payload |> List.filter (\( key, _ ) -> key == k) |> List.head |> Maybe.map Tuple.second
    in
    case get "commands" |> Maybe.map (D.decodeValue (D.list commandDecoder)) of
        Just (Ok l) ->
            l

        _ ->
            case get "code" |> Maybe.map (D.decodeValue D.string) of
                Just (Ok code) ->
                    [ ( code
                      , get "value"
                            |> Maybe.map (D.decodeValue valDecoder >> Result.withDefault (Txt ""))
                            |> Maybe.withDefault (Txt "")
                      )
                    ]

                _ ->
                    []


{-| Read a stored payload (commands array or a single code/value) back into settings.
-}
fromPayload : List ( String, E.Value ) -> Settings
fromPayload payload =
    let
        step ( code, v ) s =
            let
                c =
                    String.toLower code
            in
            if List.member c [ "power", "powerswitch", "switch", "switch_1", "on", "ac_power" ] then
                { s | power = truthy v }

            else if List.member c [ "temp", "temperature", "target_temp", "targettemperature", "set_temp", "settemp", "ac_set_temp" ] then
                case toNum v of
                    Just f ->
                        { s | temp = Just (clamp_ f) }

                    Nothing ->
                        s

            else if List.member c [ "mode", "workmode", "ac_mode" ] then
                { s | mode = asMode v }

            else if List.member c [ "fan", "fanspeed", "fan_speed", "windspeed", "ac_fan" ] then
                { s | fan = asFan v }

            else
                s

        settings =
            List.foldl step { power = True, temp = Nothing, mode = Nothing, fan = Nothing } (commandsOf payload)
    in
    if settings.power then
        settings

    else
        { power = False, temp = Nothing, mode = Nothing, fan = Nothing }


{-| Settings → the payload stored on the rule. Turning off sends only the power command.
-}
toPayload : Settings -> List ( String, E.Value )
toPayload s =
    let
        cmd code v =
            E.object [ ( "code", E.string code ), ( "value", v ) ]

        rest =
            if s.power then
                List.filterMap identity
                    [ Maybe.map (cmd "mode" << E.string) s.mode
                    , Maybe.map (cmd "temp" << E.int << clamp tempMin tempMax) s.temp
                    , Maybe.map (cmd "fan" << E.string) s.fan
                    ]

            else
                []
    in
    [ ( "commands", E.list identity (cmd "power" (E.bool s.power) :: rest) ) ]


{-| "ON · Cool · 24°C · fan Auto" or "OFF".
-}
summary : Settings -> String
summary s =
    if not s.power then
        "OFF"

    else
        [ Just "ON"
        , Maybe.map modeLabel s.mode
        , Maybe.map (\t -> String.fromInt t ++ "°C") s.temp
        , Maybe.map (\f -> "fan " ++ fanLabel f) s.fan
        ]
            |> List.filterMap identity
            |> String.join " · "
