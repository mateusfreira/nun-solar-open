module Pages.Settings.TelegramStatus exposing (Bot, RecentChat, Status, chatName, decoder, get, parseIds)

{-| GET /api/telegram/status: the bot, the allowed chats and the last chats
that wrote to the bot.
-}

import Api
import Http
import Json.Decode as D


type alias Bot =
    { enabled : Bool
    , running : Bool
    , username : Maybe String
    , conflict : Bool
    , lastError : Maybe String
    }


type alias RecentChat =
    { id : String
    , kind : String
    , name : String
    , username : Maybe String
    , lastAt : Int
    , fromId : Maybe String
    , fromName : Maybe String
    , left : Bool
    }


type alias Status =
    { configured : Bool
    , defaultChatId : Maybe String
    , allowedChatIds : List String
    , bot : Maybe Bot
    , recentChats : List RecentChat
    }


idDecoder : D.Decoder String
idDecoder =
    D.oneOf [ D.string, D.int |> D.map String.fromInt, D.float |> D.map String.fromFloat ]


opt : String -> D.Decoder a -> D.Decoder (Maybe a)
opt name d =
    D.oneOf [ D.field name (D.nullable d), D.succeed Nothing ]


boolOr : String -> Bool -> D.Decoder Bool
boolOr name dflt =
    D.oneOf [ D.field name D.bool, D.succeed dflt ]


decoder : D.Decoder Status
decoder =
    D.map5 Status
        (boolOr "configured" False)
        (opt "defaultChatId" idDecoder)
        (D.oneOf [ D.field "allowedChatIds" (D.list idDecoder), D.succeed [] ])
        (opt "bot"
            (D.map5 Bot
                (boolOr "enabled" False)
                (boolOr "running" False)
                (opt "username" D.string)
                (boolOr "conflict" False)
                (opt "lastError" D.string)
            )
        )
        (D.oneOf
            [ D.field "recentChats"
                (D.list
                    (D.map8 RecentChat
                        (D.field "id" idDecoder)
                        (D.oneOf [ D.field "type" D.string, D.succeed "private" ])
                        (D.oneOf [ D.field "name" D.string, D.succeed "" ])
                        (opt "username" D.string)
                        (D.oneOf [ D.field "lastAt" D.int, D.succeed 0 ])
                        (opt "fromId" idDecoder)
                        (opt "fromName" D.string)
                        (boolOr "left" False)
                    )
                )
            , D.succeed []
            ]
        )


get : (Result Http.Error Status -> msg) -> Cmd msg
get =
    Api.getJson "/api/telegram/status" decoder


{-| "111, 222;333" → ["111","222","333"]: numeric ids only, no duplicates, in order.
-}
parseIds : String -> List String
parseIds v =
    let
        isId s =
            case String.uncons s of
                Just ( '-', rest ) ->
                    rest /= "" && String.all Char.isDigit rest

                _ ->
                    s /= "" && String.all Char.isDigit s
    in
    v
        |> String.map
            (\c ->
                if c == ',' || c == ';' || c == '\t' || c == '\n' || c == '\u{000D}' then
                    ' '

                else
                    c
            )
        |> String.words
        |> List.filter isId
        |> List.foldl
            (\x acc ->
                if List.member x acc then
                    acc

                else
                    acc ++ [ x ]
            )
            []


chatName : Maybe Status -> String -> Maybe String
chatName status id =
    status
        |> Maybe.map .recentChats
        |> Maybe.withDefault []
        |> List.filter (\c -> c.id == id)
        |> List.head
        |> Maybe.map .name
