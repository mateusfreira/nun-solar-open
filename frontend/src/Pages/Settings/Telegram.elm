module Pages.Settings.Telegram exposing (Model, Msg, init, timeAgo, update, view)

{-| Settings → Telegram extras: bot status, the allowed chats as removable
chips, "last chats that wrote to the bot" with one-click Allow, the group
sender allow-list, and the send panel. Edits go into the page's unsaved
values (returned by `update`); Save applies them.
-}

import Dict exposing (Dict)
import Html exposing (Html, button, code, div, span, strong, text)
import Html.Attributes as A exposing (class, style, type_)
import Html.Events exposing (onClick)
import Http
import Pages.Settings.TelegramSendPanel as Panel
import Pages.Settings.TelegramStatus as TS exposing (Status)
import Shared exposing (Shared, testid)


type alias Model =
    { status : Maybe Status
    , showSend : Bool
    , panel : Maybe Panel.Model
    }


type Msg
    = GotStatus (Result Http.Error Status)
    | Refresh
    | AllowChat String
    | RemoveChat String
    | AllowUser String
    | RemoveUser String
    | ToggleSend
    | PanelMsg Panel.Msg


init : ( Model, Cmd Msg )
init =
    ( { status = Nothing, showSend = False, panel = Nothing }, TS.get GotStatus )


get : String -> Dict String String -> String
get key values =
    Dict.get key values |> Maybe.withDefault ""


unique : List String -> List String
unique =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []


{-| The settings changes to apply to the page's values.
-}
update : Shared -> Dict String String -> Msg -> Model -> ( Model, Cmd Msg, List ( String, String ) )
update shared values msg model =
    let
        listed =
            TS.parseIds (get "telegram_allowed_chat_ids" values)

        users =
            TS.parseIds (get "telegram_allowed_user_ids" values)

        chats ids =
            [ ( "telegram_allowed_chat_ids", String.join "," ids ) ]

        people ids =
            [ ( "telegram_allowed_user_ids", String.join "," ids ) ]
    in
    case msg of
        GotStatus (Ok s) ->
            ( { model | status = Just s }, Cmd.none, [] )

        GotStatus (Err _) ->
            ( { model | status = Nothing }, Cmd.none, [] )

        Refresh ->
            ( model, TS.get GotStatus, [] )

        AllowChat id ->
            ( model, Cmd.none, chats (unique (listed ++ [ id ])) )

        RemoveChat id ->
            ( model, Cmd.none, chats (List.filter ((/=) id) listed) )

        AllowUser id ->
            ( model, Cmd.none, people (unique (users ++ [ id ])) )

        RemoveUser id ->
            ( model, Cmd.none, people (List.filter ((/=) id) users) )

        ToggleSend ->
            if model.showSend then
                ( { model | showSend = False }, Cmd.none, [] )

            else
                case model.panel of
                    Just _ ->
                        ( { model | showSend = True }, Cmd.none, [] )

                    Nothing ->
                        let
                            ( p, cmd ) =
                                Panel.init Nothing
                        in
                        ( { model | showSend = True, panel = Just p }, Cmd.map PanelMsg cmd, [] )

        PanelMsg pm ->
            case model.panel of
                Just p ->
                    let
                        ( p2, cmd ) =
                            Panel.update shared pm p
                    in
                    ( { model | panel = Just p2 }, Cmd.map PanelMsg cmd, [] )

                Nothing ->
                    ( model, Cmd.none, [] )


timeAgo : Int -> Int -> String
timeAgo now ts =
    let
        minutes =
            round (toFloat (now - ts) / 60000)

        h =
            round (toFloat minutes / 60)
    in
    if minutes < 1 then
        "just now"

    else if minutes < 60 then
        String.fromInt minutes ++ " min ago"

    else if h < 48 then
        String.fromInt h ++ " h ago"

    else
        String.fromInt (round (toFloat h / 24)) ++ " d ago"


chip : String -> String -> Maybe String -> msg -> Html msg
chip prefix id label onRemove =
    span
        [ testid (prefix ++ "-" ++ id)
        , style "display" "inline-flex"
        , style "align-items" "center"
        , style "gap" "4px"
        , style "font-size" "12px"
        , style "padding" "3px 8px"
        , style "border-radius" "999px"
        , style "background" "rgba(59,130,246,0.12)"
        , style "color" "var(--text-primary)"
        ]
        [ text
            (case label of
                Just l ->
                    l ++ " · " ++ id

                Nothing ->
                    id
            )
        , button
            [ type_ "button"
            , A.attribute "aria-label" ("Remove " ++ id)
            , testid (prefix ++ "-remove-" ++ id)
            , onClick onRemove
            , style "border" "none"
            , style "background" "none"
            , style "cursor" "pointer"
            , style "color" "var(--text-secondary)"
            , style "padding" "0"
            , style "font-size" "13px"
            ]
            [ text "×" ]
        ]


subTitle : String -> Html msg
subTitle s =
    div [ style "font-size" "12px", style "font-weight" "600", style "color" "var(--text-secondary)", style "margin-bottom" "4px" ] [ text s ]


view : Shared -> Dict String String -> Model -> Html Msg
view shared values model =
    let
        listed =
            TS.parseIds (get "telegram_allowed_chat_ids" values)

        users =
            TS.parseIds (get "telegram_allowed_user_ids" values)

        recent =
            model.status |> Maybe.map .recentChats |> Maybe.withDefault []

        bot =
            model.status |> Maybe.andThen .bot
    in
    div
        [ testid "telegram-settings"
        , style "margin-top" "12px"
        , style "border-top" "1px solid var(--border)"
        , style "padding-top" "10px"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "10px"
        ]
        [ div [ testid "telegram-bot-status", style "font-size" "12px", style "color" "var(--text-secondary)" ]
            ([ text "Inbound bot: " ]
                ++ (case bot of
                        Nothing ->
                            [ text "unknown" ]

                        Just b ->
                            (if b.running then
                                strong
                                    [ style "color"
                                        (if b.conflict then
                                            "#f59e0b"

                                         else
                                            "#22c55e"
                                        )
                                    ]
                                    [ text
                                        (if b.conflict then
                                            "conflict — another instance is polling this bot"

                                         else
                                            "running" ++ (b.username |> Maybe.map (\u -> " as @" ++ u) |> Maybe.withDefault "")
                                        )
                                    ]

                             else
                                strong []
                                    [ text
                                        (if b.enabled then
                                            "stopped"

                                         else
                                            "off"
                                        )
                                    ]
                            )
                                :: (case b.lastError of
                                        Just e ->
                                            if not b.conflict then
                                                [ span [] [ text (" · " ++ e) ] ]

                                            else
                                                []

                                        Nothing ->
                                            []
                                   )
                   )
            )
        , div []
            [ subTitle "Allowed chats"
            , div [ style "display" "flex", style "flex-wrap" "wrap", style "gap" "6px" ]
                (List.map (\id -> chip "telegram-allowed-chat" id (TS.chatName model.status id) (RemoveChat id)) listed
                    ++ (if List.isEmpty listed then
                            [ span [ style "font-size" "12px", style "color" "var(--text-secondary)" ] [ text "None — the bot answers nobody." ] ]

                        else
                            []
                       )
                )
            ]
        , if List.isEmpty users then
            text ""

          else
            div []
                [ subTitle "Allowed people in groups"
                , div [ style "display" "flex", style "flex-wrap" "wrap", style "gap" "6px" ]
                    (List.map
                        (\id ->
                            chip "telegram-allowed-user"
                                id
                                (recent |> List.filter (\c -> c.fromId == Just id) |> List.head |> Maybe.andThen .fromName)
                                (RemoveUser id)
                        )
                        users
                    )
                ]
        , div [ testid "telegram-recent-chats" ]
            ([ div [ style "display" "flex", style "align-items" "center", style "gap" "8px", style "margin-bottom" "4px" ]
                [ span [ style "font-size" "12px", style "font-weight" "600", style "color" "var(--text-secondary)" ] [ text "Last chats that wrote to the bot" ]
                , button [ type_ "button", class "dm-btn dm-btn-sm", onClick Refresh, style "font-size" "11px", style "padding" "2px 8px" ] [ text "↻" ]
                ]
             ]
                ++ (if List.isEmpty recent then
                        [ div [ style "font-size" "11px", style "color" "var(--text-secondary)" ]
                            [ text "Nobody yet. Ask the person to open the bot in Telegram and send any message, then refresh — their chat appears here." ]
                        ]

                    else
                        []
                   )
                ++ List.map
                    (\c ->
                        let
                            isGroup =
                                c.kind /= "private"
                        in
                        div
                            [ testid ("telegram-recent-" ++ c.id)
                            , style "display" "flex"
                            , style "align-items" "center"
                            , style "gap" "8px"
                            , style "font-size" "12px"
                            , style "padding" "4px 0"
                            , style "border-bottom" "1px solid var(--border)"
                            ]
                            ([ span [ style "flex" "1", style "min-width" "0", style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ]
                                [ strong [] [ text c.name ]
                                , text ((c.username |> Maybe.map (\u -> " @" ++ u) |> Maybe.withDefault "") ++ " · ")
                                , code [] [ text c.id ]
                                , text
                                    (" · "
                                        ++ (if isGroup then
                                                c.kind

                                            else
                                                "private"
                                           )
                                        ++ (case ( isGroup, c.fromName ) of
                                                ( True, Just n ) ->
                                                    " · last: " ++ n ++ " (" ++ Maybe.withDefault "" c.fromId ++ ")"

                                                _ ->
                                                    ""
                                           )
                                    )
                                , span [ style "color" "var(--text-secondary)" ]
                                    [ text
                                        (" · "
                                            ++ timeAgo shared.now c.lastAt
                                            ++ (if c.left then
                                                    " · bot left (not allowed)"

                                                else
                                                    ""
                                               )
                                        )
                                    ]
                                ]
                             , if List.member c.id listed then
                                span [ style "color" "#22c55e", style "font-weight" "600" ] [ text "allowed" ]

                               else
                                button [ type_ "button", class "dm-btn dm-btn-sm", testid ("telegram-allow-" ++ c.id), onClick (AllowChat c.id) ] [ text "Allow" ]
                             ]
                                ++ (case c.fromId of
                                        Just fid ->
                                            if isGroup && not (List.member fid users) then
                                                [ button [ type_ "button", class "dm-btn dm-btn-sm", testid ("telegram-allow-user-" ++ fid), onClick (AllowUser fid) ]
                                                    [ text ("Allow " ++ Maybe.withDefault "sender" c.fromName) ]
                                                ]

                                            else
                                                []

                                        Nothing ->
                                            []
                                   )
                            )
                    )
                    recent
            )
        , div []
            [ button [ type_ "button", class "dm-btn dm-btn-sm", testid "telegram-send-toggle", onClick ToggleSend ]
                [ text
                    ((if model.showSend then
                        "▾"

                      else
                        "▸"
                     )
                        ++ " Send a message"
                    )
                ]
            , case ( model.showSend, model.panel ) of
                ( True, Just p ) ->
                    div [ style "margin-top" "8px" ] [ Html.map PanelMsg (Panel.view shared p) ]

                _ ->
                    text ""
            ]
        ]
