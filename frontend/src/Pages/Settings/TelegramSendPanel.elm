module Pages.Settings.TelegramSendPanel exposing (Model, Msg, init, update, view)

{-| Send a Telegram message from NunSolar: text, an attached image (file picker,
paste or drag & drop, with preview) or a camera's current picture, to the
default chat or one of the allowed chats. `init (Just cameraId)` preselects a
camera (the camera device dialog).
-}

import Api exposing (Device)
import File exposing (File)
import File.Select
import Html exposing (Html, button, div, img, input, option, select, span, text, textarea)
import Html.Attributes as A exposing (class, style, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.Settings.TelegramStatus as TS exposing (Status)
import Process
import Shared exposing (Shared, testid)
import Task


imageTypes : List String
imageTypes =
    [ "image/jpeg", "image/png", "image/webp" ]


snapshotTypes : List String
snapshotTypes =
    [ "intelbras_camera", "onvif_camera", "bambu_printer" ]


type alias Model =
    { status : Maybe Status
    , initialCameraId : Maybe String
    , text : String
    , image : Maybe { dataUrl : String, name : String }
    , cameraId : String
    , chatId : String
    , dragging : Bool
    , sending : Bool
    , toast : Maybe ( Bool, String )
    , toastSeq : Int
    , snapshotTs : Int
    }


type Msg
    = GotStatus (Result Http.Error Status)
    | SetText String
    | Attach (Maybe File)
    | PickFile
    | GotDataUrl String String
    | RemoveImage
    | SetCamera String
    | SetChat String
    | DragOver
    | DragLeave
    | Send
    | Sent (Result Http.Error Bool)
    | ToastTimeout Int


init : Maybe String -> ( Model, Cmd Msg )
init initialCameraId =
    ( { status = Nothing
      , initialCameraId = initialCameraId
      , text = ""
      , image = Nothing
      , cameraId = Maybe.withDefault "" initialCameraId
      , chatId = ""
      , dragging = False
      , sending = False
      , toast = Nothing
      , toastSeq = 0
      , snapshotTs = 0
      }
    , TS.get GotStatus
    )


showToast : Bool -> String -> Model -> ( Model, Cmd Msg )
showToast ok msg model =
    let
        seq =
            model.toastSeq + 1
    in
    ( { model | toast = Just ( ok, msg ), toastSeq = seq }, Process.sleep 5000 |> Task.perform (\_ -> ToastTimeout seq) )


canSend : Model -> Bool
canSend model =
    not model.sending
        && (String.trim model.text /= "" || model.image /= Nothing || model.cameraId /= "")
        && (model.status |> Maybe.map .configured) /= Just False


update : Shared -> Msg -> Model -> ( Model, Cmd Msg )
update shared msg model =
    case msg of
        GotStatus (Ok s) ->
            ( { model
                | status = Just s
                , chatId =
                    case s.defaultChatId of
                        Just c ->
                            c

                        Nothing ->
                            List.head s.allowedChatIds |> Maybe.withDefault ""
              }
            , Cmd.none
            )

        GotStatus (Err _) ->
            ( { model | status = Nothing }, Cmd.none )

        SetText s ->
            ( { model | text = s }, Cmd.none )

        PickFile ->
            ( model, File.Select.file imageTypes (Attach << Just) )

        Attach Nothing ->
            ( { model | dragging = False }, Cmd.none )

        Attach (Just file) ->
            let
                m =
                    { model | dragging = False }
            in
            if not (List.member (File.mime file) imageTypes) then
                showToast False "Only JPEG, PNG or WebP images." m

            else if File.size file > 10 * 1024 * 1024 then
                showToast False "Image is larger than 10 MB." m

            else
                ( m
                , File.toUrl file
                    |> Task.perform
                        (GotDataUrl
                            (if File.name file == "" then
                                "pasted image"

                             else
                                File.name file
                            )
                        )
                )

        GotDataUrl name url ->
            ( { model | image = Just { dataUrl = url, name = name }, cameraId = "" }, Cmd.none )

        RemoveImage ->
            ( { model | image = Nothing }, Cmd.none )

        SetCamera id ->
            ( { model
                | cameraId = id
                , image =
                    if id /= "" then
                        Nothing

                    else
                        model.image
                , snapshotTs = shared.now
              }
            , Cmd.none
            )

        SetChat id ->
            ( { model | chatId = id }, Cmd.none )

        DragOver ->
            ( { model | dragging = True }, Cmd.none )

        DragLeave ->
            ( { model | dragging = False }, Cmd.none )

        Send ->
            if not (canSend model) then
                ( model, Cmd.none )

            else
                let
                    trimmed =
                        String.trim model.text

                    defaultChat =
                        model.status |> Maybe.andThen .defaultChatId

                    body =
                        E.object
                            ((if trimmed /= "" then
                                [ ( "text", E.string trimmed ) ]

                              else
                                []
                             )
                                ++ (case model.image of
                                        Just i ->
                                            [ ( "imageBase64", E.string i.dataUrl ) ]

                                        Nothing ->
                                            if model.cameraId /= "" then
                                                [ ( "cameraDeviceId", E.string model.cameraId ) ]

                                            else
                                                []
                                   )
                                ++ (if model.chatId /= "" && Just model.chatId /= defaultChat then
                                        [ ( "chatId", E.string model.chatId ) ]

                                    else
                                        []
                                   )
                            )
                in
                ( { model | sending = True }
                , Api.sendJson "POST" "/api/telegram/send" body (D.oneOf [ D.field "photo" D.bool, D.succeed False ]) Sent
                )

        Sent (Ok photo) ->
            showToast True
                ("Sent to Telegram"
                    ++ (if photo then
                            " (with photo)"

                        else
                            ""
                       )
                    ++ "."
                )
                { model
                    | sending = False
                    , text = ""
                    , image = Nothing
                    , cameraId =
                        if model.initialCameraId == Nothing then
                            ""

                        else
                            model.cameraId
                }

        Sent (Err e) ->
            showToast False ("Telegram send failed: " ++ Api.errorMessage e) { model | sending = False }

        ToastTimeout seq ->
            if seq == model.toastSeq then
                ( { model | toast = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )


firstImage : D.Decoder File
firstImage =
    D.list File.decoder
        |> D.andThen
            (\files ->
                case List.filter (\f -> String.startsWith "image/" (File.mime f)) files of
                    f :: _ ->
                        D.succeed f

                    [] ->
                        D.fail "no image"
            )


view : Shared -> Model -> Html Msg
view shared model =
    let
        cameras =
            List.filter (\d -> List.member d.kind snapshotTypes && d.enabled) shared.devices

        chats =
            model.status |> Maybe.map .allowedChatIds |> Maybe.withDefault []

        defaultChat =
            model.status |> Maybe.andThen .defaultChatId

        chatLabel id =
            let
                def =
                    if Just id == defaultChat then
                        " (default)"

                    else
                        ""
            in
            case TS.chatName model.status id of
                Just n ->
                    n ++ def

                Nothing ->
                    id ++ def

        onPaste =
            preventDefaultOn "paste"
                (D.at [ "clipboardData", "files" ] firstImage
                    |> D.map (\f -> ( Attach (Just f), True ))
                )

        onDrop =
            preventDefaultOn "drop"
                (D.oneOf
                    [ D.at [ "dataTransfer", "files" ] (D.list File.decoder) |> D.map (\fs -> ( Attach (List.head fs), True ))
                    , D.succeed ( Attach Nothing, True )
                    ]
                )

        onDragOver =
            preventDefaultOn "dragover" (D.succeed ( DragOver, True ))

        onKeyDown =
            on "keydown"
                (D.map3 (\k m c -> ( k, m || c ))
                    (D.field "key" D.string)
                    (D.oneOf [ D.field "metaKey" D.bool, D.succeed False ])
                    (D.oneOf [ D.field "ctrlKey" D.bool, D.succeed False ])
                    |> D.andThen
                        (\( k, mod ) ->
                            if k == "Enter" && mod && canSend model then
                                D.succeed Send

                            else
                                D.fail "ignore"
                        )
                )

        previewStyle =
            [ style "max-height" "96px", style "max-width" "160px", style "border-radius" "6px", style "border" "1px solid var(--border)" ]
    in
    div
        [ testid "telegram-send-panel"
        , onPaste
        , onDragOver
        , on "dragleave" (D.succeed DragLeave)
        , onDrop
        , style "border"
            ("1px dashed "
                ++ (if model.dragging then
                        "#3b82f6"

                    else
                        "var(--border)"
                   )
            )
        , style "border-radius" "8px"
        , style "padding" "12px"
        , style "background"
            (if model.dragging then
                "rgba(59,130,246,0.06)"

             else
                "var(--bg-primary)"
            )
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "8px"
        ]
        [ case model.status of
            Just s ->
                if not s.configured then
                    div [ style "font-size" "12px", style "color" "#f59e0b" ] [ text "Set the bot token and default chat first." ]

                else
                    text ""

            Nothing ->
                text ""
        , textarea
            [ testid "telegram-send-text"
            , class "dm-input"
            , A.rows 3
            , A.maxlength 4096
            , value model.text
            , A.placeholder "Message… (paste or drop an image here)"
            , onInput SetText
            , onKeyDown
            , style "font-size" "13px"
            , style "resize" "vertical"
            ]
            []
        , case model.image of
            Just i ->
                div [ style "display" "flex", style "align-items" "center", style "gap" "8px" ]
                    [ img ([ testid "telegram-image-preview", A.src i.dataUrl, A.alt i.name ] ++ previewStyle) []
                    , span [ style "font-size" "11px", style "color" "var(--text-secondary)", style "flex" "1", style "overflow" "hidden", style "text-overflow" "ellipsis" ] [ text i.name ]
                    , button [ class "dm-btn dm-btn-sm", testid "telegram-image-remove", onClick RemoveImage ] [ text "Remove" ]
                    ]

            Nothing ->
                if model.cameraId /= "" then
                    img ([ testid "telegram-camera-preview", A.src ("/api/cameras/" ++ model.cameraId ++ "/snapshot.jpg?t=" ++ String.fromInt model.snapshotTs), A.alt "camera snapshot" ] ++ previewStyle) []

                else
                    text ""
        , div [ style "display" "flex", style "flex-wrap" "wrap", style "gap" "6px", style "align-items" "center" ]
            ([ input
                [ testid "telegram-file-input"
                , type_ "file"
                , A.accept (String.join "," imageTypes)
                , style "display" "none"
                , on "change" (D.at [ "target", "files" ] (D.list File.decoder) |> D.map (Attach << List.head))
                ]
                []
             , button [ class "dm-btn dm-btn-sm", testid "telegram-attach", onClick PickFile ] [ text "📎 Attach image" ]
             ]
                ++ (if List.isEmpty cameras then
                        []

                    else
                        [ select
                            [ testid "telegram-camera-select", class "dm-input", value model.cameraId, onInput SetCamera, style "font-size" "12px", style "max-width" "220px" ]
                            (option [ value "", A.selected (model.cameraId == "") ] [ text "Anexar foto da câmera…" ]
                                :: List.map (\c -> option [ value c.id, A.selected (model.cameraId == c.id) ] [ text ("📷 " ++ c.name) ]) cameras
                            )
                        ]
                   )
                ++ (if List.length chats > 1 then
                        [ select [ testid "telegram-chat-select", class "dm-input", value model.chatId, onInput SetChat, style "font-size" "12px", style "max-width" "200px" ]
                            (List.map (\id -> option [ value id, A.selected (model.chatId == id) ] [ text (chatLabel id) ]) chats)
                        ]

                    else
                        []
                   )
                ++ [ span [ style "flex" "1" ] []
                   , button [ class "dm-btn dm-btn-sm dm-btn-primary", testid "telegram-send-btn", A.disabled (not (canSend model)), onClick Send, style "padding" "6px 16px" ]
                        [ text
                            (if model.sending then
                                "Sending…"

                             else
                                "Send"
                            )
                        ]
                   ]
            )
        , case model.toast of
            Just ( ok, msg ) ->
                div
                    [ testid "telegram-toast"
                    , A.attribute "role"
                        (if ok then
                            "status"

                         else
                            "alert"
                        )
                    , style "position" "fixed"
                    , style "right" "16px"
                    , style "bottom" "16px"
                    , style "z-index" "3000"
                    , style "padding" "10px 14px"
                    , style "border-radius" "8px"
                    , style "font-size" "13px"
                    , style "max-width" "360px"
                    , style "background"
                        (if ok then
                            "rgba(34,197,94,0.95)"

                         else
                            "rgba(239,68,68,0.95)"
                        )
                    , style "color" "#fff"
                    , style "box-shadow" "0 4px 16px rgba(0,0,0,0.25)"
                    ]
                    [ text msg ]

            Nothing ->
                text ""
        ]
