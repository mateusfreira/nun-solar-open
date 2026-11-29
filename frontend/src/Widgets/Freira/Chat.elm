module Widgets.Freira.Chat exposing
    ( Confirm
    , Conversation
    , DeviceRef
    , Tool
    , Turn
    , badgeText
    , conversationDecoder
    , deviceOf
    , encodeConversation
    , historyOf
    , interrupted
    , newConversation
    , updateTurn
    )

{-| The current Freira conversation — only one, no list of past chats — kept
in sessionStorage so a reload in the same tab doesn't lose it (React
freira/chat-store.ts).
-}

import Json.Decode as D
import Json.Encode as E


type alias Tool =
    { tool : String, args : D.Value, result : D.Value }


type alias Confirm =
    { tool : String, summary : String, confirmToken : String, state : String }


type alias Turn =
    { id : String
    , role : String
    , text : String
    , status : String
    , thinking : Maybe String
    , tier : Maybe Int
    , ms : Maybe Int
    , model : Maybe String
    , lang : Maybe String
    , tools : List Tool
    , confirm : Maybe Confirm
    , voice : Bool
    , at : Int
    }


type alias DeviceRef =
    { id : String, name : String }


type alias Conversation =
    { id : String, turns : List Turn, lastDevice : Maybe DeviceRef }


newConversation : String -> Conversation
newConversation id =
    { id = id, turns = [], lastDevice = Nothing }


maxTurns : Int
maxTurns =
    60


updateTurn : String -> (Turn -> Turn) -> Conversation -> Conversation
updateTurn id f c =
    { c
        | turns =
            List.map
                (\t ->
                    if t.id == id then
                        f t

                    else
                        t
                )
                c.turns
    }


{-| Prior turns as model history (text only).
-}
historyOf : List Turn -> List ( String, String )
historyOf turns =
    let
        done =
            List.filter (\t -> t.status == "done" && t.text /= "") turns
    in
    done
        |> List.drop (List.length done - 8)
        |> List.map
            (\t ->
                ( if t.role == "user" then
                    "user"

                  else
                    "assistant"
                , t.text
                )
            )


{-| The device a tool result talked about, if any (for follow-ups).
-}
deviceOf : D.Value -> Maybe DeviceRef
deviceOf result =
    D.decodeValue
        (D.field "device"
            (D.map2 DeviceRef
                (D.field "id" (D.oneOf [ D.string, D.map String.fromInt D.int ]))
                (D.oneOf [ D.field "name" D.string, D.succeed "" ])
            )
        )
        result
        |> Result.toMaybe
        |> Maybe.andThen
            (\d ->
                if d.id == "" then
                    Nothing

                else
                    Just d
            )


{-| A reload mid-answer leaves pending turns: close them.
-}
interrupted : Conversation -> Conversation
interrupted c =
    { c
        | turns =
            List.map
                (\t ->
                    if t.status == "done" || t.status == "error" then
                        t

                    else
                        { t
                            | status = "error"
                            , text =
                                if t.text == "" then
                                    "(interrompido)"

                                else
                                    t.text
                        }
                )
                c.turns
    }


{-| "⚡ instant · 12 ms" / "🖥 local model · 24.1 s"
-}
badgeText : Turn -> Bool -> String
badgeText turn pt =
    let
        l a b =
            if pt then
                a

            else
                b

        ms =
            Maybe.withDefault 0 turn.ms

        time =
            if ms < 1000 then
                String.fromInt ms ++ " ms"

            else
                let
                    tenths =
                        round (toFloat ms / 100)
                in
                String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths) ++ " s"
    in
    case turn.tier of
        Just 1 ->
            "⚡ " ++ l "instantâneo" "instant" ++ " · " ++ time

        Just 2 ->
            "🧠 " ++ l "navegador" "browser" ++ " · " ++ time

        _ ->
            if Maybe.withDefault "" turn.model |> String.startsWith "claude" then
                "☁ Claude · " ++ time

            else
                "🖥 " ++ l "modelo local" "local model" ++ " · " ++ time



-- JSON (sessionStorage)


maybeField : String -> (a -> E.Value) -> Maybe a -> List ( String, E.Value )
maybeField k enc v =
    case v of
        Just x ->
            [ ( k, enc x ) ]

        Nothing ->
            []


encodeTurn : Turn -> E.Value
encodeTurn t =
    E.object
        ([ ( "id", E.string t.id )
         , ( "role", E.string t.role )
         , ( "text", E.string t.text )
         , ( "status", E.string t.status )
         , ( "tools", E.list (\x -> E.object [ ( "tool", E.string x.tool ), ( "args", x.args ), ( "result", x.result ) ]) t.tools )
         , ( "voice", E.bool t.voice )
         , ( "at", E.int t.at )
         ]
            ++ maybeField "thinking" E.string t.thinking
            ++ maybeField "tier" E.int t.tier
            ++ maybeField "ms" E.int t.ms
            ++ maybeField "model" E.string t.model
            ++ maybeField "lang" E.string t.lang
            ++ maybeField "confirm"
                (\c -> E.object [ ( "tool", E.string c.tool ), ( "summary", E.string c.summary ), ( "confirmToken", E.string c.confirmToken ), ( "state", E.string c.state ) ])
                t.confirm
        )


encodeConversation : Conversation -> E.Value
encodeConversation c =
    E.object
        ([ ( "id", E.string c.id )
         , ( "turns", E.list encodeTurn (List.drop (List.length c.turns - maxTurns) c.turns) )
         ]
            ++ maybeField "lastDevice" (\d -> E.object [ ( "id", E.string d.id ), ( "name", E.string d.name ) ]) c.lastDevice
        )


opt : String -> D.Decoder a -> D.Decoder (Maybe a)
opt k dec =
    D.oneOf [ D.field k (D.nullable dec), D.succeed Nothing ]


turnDecoder : D.Decoder Turn
turnDecoder =
    D.succeed Turn
        |> andMap (D.field "id" D.string)
        |> andMap (D.oneOf [ D.field "role" D.string, D.succeed "freira" ])
        |> andMap (D.oneOf [ D.field "text" D.string, D.succeed "" ])
        |> andMap (D.oneOf [ D.field "status" D.string, D.succeed "done" ])
        |> andMap (opt "thinking" D.string)
        |> andMap (opt "tier" D.int)
        |> andMap (opt "ms" D.int)
        |> andMap (opt "model" D.string)
        |> andMap (opt "lang" D.string)
        |> andMap
            (D.oneOf
                [ D.field "tools"
                    (D.list
                        (D.map3 Tool
                            (D.field "tool" D.string)
                            (D.oneOf [ D.field "args" D.value, D.succeed (E.object []) ])
                            (D.oneOf [ D.field "result" D.value, D.succeed E.null ])
                        )
                    )
                , D.succeed []
                ]
            )
        |> andMap
            (opt "confirm"
                (D.map4 Confirm
                    (D.field "tool" D.string)
                    (D.field "summary" D.string)
                    (D.field "confirmToken" D.string)
                    (D.oneOf [ D.field "state" D.string, D.succeed "pending" ])
                )
            )
        |> andMap (D.oneOf [ D.field "voice" D.bool, D.succeed False ])
        |> andMap (D.oneOf [ D.field "at" D.int, D.succeed 0 ])


andMap : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMap =
    D.map2 (|>)


conversationDecoder : D.Decoder Conversation
conversationDecoder =
    D.map3 Conversation
        (D.field "id" D.string)
        (D.field "turns" (D.list turnDecoder))
        (opt "lastDevice" (D.map2 DeviceRef (D.field "id" D.string) (D.oneOf [ D.field "name" D.string, D.succeed "" ])))
