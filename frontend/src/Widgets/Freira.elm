module Widgets.Freira exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Freira, the house assistant, as a floating pop-up on every page (React
freira/FreiraProvider + FreiraWidget + voice/session). Collapsed: a small
round avatar bubble (draggable, position remembered). Expanded: a compact chat
window (drag by the header, minimize / close; a bottom sheet on phones)
showing only the current conversation — streaming markdown, inline device and
confirm cards, badges, Enter to send — plus hands-free voice mode inside the
same window and a small settings menu. ⌘/Ctrl-K toggles it; /freira opens the
home page with the window open.

Behind the `freira_enabled` setting (off by default); saving Settings turns it
on or off without a reload. The assistant connection (WebSocket
/api/assistant/ws), microphone, speech recognition and speech live in
js/islands/freira.js; the conversation, the voice state machine and
everything on screen are here.

-}

import Browser.Dom
import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, form, header, img, label, option, select, span, strong, text, textarea)
import Html.Attributes exposing (attribute, class, disabled, href, id, placeholder, rel, rows, selected, style, target, title, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Http
import I18n
import Json.Decode as D
import Json.Encode as E
import Ports
import Process
import Regex
import Set exposing (Set)
import Shared exposing (Effect(..), Event, Shared, testid)
import Svg
import Svg.Attributes as SA
import Task
import Time
import Widgets.Freira.Avatar as Avatar
import Widgets.Freira.Chat as Chat exposing (Conversation, Turn)
import Widgets.Freira.Machine as Machine exposing (Phase(..))
import Widgets.Freira.Markdown as Markdown
import Widgets.Freira.Recorder as Recorder
import Widgets.Freira.Speech as Speech exposing (Lang(..))


type alias Pos =
    { x : Float, y : Float }


type alias Size =
    { w : Float, h : Float }


type DragTarget
    = BubbleDrag
    | WindowDrag


type alias Drag =
    { target : DragTarget, sx : Float, sy : Float, from : Pos, moved : Bool }


type alias Voice =
    { machine : Machine.State
    , ready : Bool
    , loading : Maybe String
    , heard : String
    , caption : String
    , error : Maybe String
    , confirm : Maybe String
    , pendingConfirm : Maybe { turnId : String, summary : String }
    , replyId : Maybe String
    , replyTurn : Int
    , replyLang : Lang
    , heardLang : Maybe Lang
    , stream : Speech.SentenceStream
    , acked : Bool
    , ackText : String
    , ackGen : Int
    , spokeTurn : Int
    , confirmSpoken : Bool
    , audioStartedAt : Float
    , tts : String
    , stt : String
    }


type alias Model =
    { enabled : Bool
    , booted : Bool
    , open : Bool
    , openWhenEnabled : Bool
    , settingsOpen : Bool
    , text : String
    , conv : Conversation
    , turnConv : Dict String String
    , aborted : Set String
    , streamed : Set String
    , connected : Bool
    , seq : Int
    , store : Dict String String
    , skipTier1 : Bool
    , bubble : Maybe Pos
    , winPos : Maybe Pos
    , winSize : Size
    , drag : Maybe Drag
    , justDragged : Bool
    , recorder : Maybe Recorder.Model
    , voice : Maybe Voice
    , lastAck : Maybe ( Int, String )
    , now : Int

    -- Island messages that must arrive in order (one update's port commands do not keep theirs).
    , outbox : List E.Value
    }


type Msg
    = SettingsLoaded (Result Http.Error Bool)
    | RedirectHome
    | FromJs D.Value
    | Open
    | Toggle
    | Minimize
    | Close
    | Input String
    | Send
    | SendText String
    | NewChat
    | ToggleSettings
    | SetStore String String
    | OpenRecorder
    | CloseRecorder
    | RecorderMsg Recorder.Msg
    | VoiceOpen
    | VoiceEnd
    | VoicePause
    | VoiceResume
    | VoiceConfirm Bool
    | ConfirmCard String Bool
    | DragStart DragTarget Float Float
    | DragMove Float Float
    | DragEnd
    | BubbleClick
    | Escape Bool
    | Answered String (Result String D.Value)
    | AckFire Int Int Time.Posix
    | Tick Time.Posix
    | NoOp


bubbleSize : Float
bubbleSize =
    60


margin : Float
margin =
    16


mobileMax : Int
mobileMax =
    640


js : String -> List ( String, E.Value ) -> Cmd msg
js kind fields =
    Ports.js (E.object (( "kind", E.string kind ) :: fields))


init : Shared -> ( Model, Cmd Msg )
init s =
    let
        atFreira =
            String.toLower s.url.path == "/freira" || String.toLower s.url.path == "/freira/"
    in
    ( { enabled = False
      , booted = False
      , open = False
      , openWhenEnabled = atFreira
      , settingsOpen = False
      , text = ""
      , conv = Chat.newConversation ("c" ++ String.fromInt s.now)
      , turnConv = Dict.empty
      , aborted = Set.empty
      , streamed = Set.empty
      , connected = False
      , seq = 0
      , store = Dict.empty
      , skipTier1 = False
      , bubble = Nothing
      , winPos = Nothing
      , winSize = { w = 400, h = 580 }
      , drag = Nothing
      , justDragged = False
      , recorder = Nothing
      , voice = Nothing
      , lastAck = Nothing
      , now = s.now
      , outbox = []
      }
    , Cmd.batch
        [ Http.get { url = "/api/settings", expect = Http.expectJson SettingsLoaded flagDecoder }
        , js "freira.init" []
        , if atFreira then
            Task.perform (\_ -> RedirectHome) (Task.succeed ())

          else
            Cmd.none
        ]
    )


flagDecoder : D.Decoder Bool
flagDecoder =
    D.oneOf [ D.field "freira_enabled" (D.oneOf [ D.string, D.map String.fromInt D.int ]) |> D.map ((==) "1"), D.succeed False ]


uiLang : Shared -> Lang
uiLang s =
    if s.i18n.locale == I18n.PtBR then
        Pt

    else
        En


l : Lang -> String -> String -> String
l lang pt en =
    if lang == Pt then
        pt

    else
        en


newId : Model -> ( String, Model )
newId model =
    ( String.fromInt model.now ++ "-" ++ String.fromInt (model.seq + 1), { model | seq = model.seq + 1 } )


busy : Model -> Bool
busy model =
    List.any (\t -> t.role == "freira" && t.status /= "done" && t.status /= "error") model.conv.turns


saveCmd : Conversation -> Cmd msg
saveCmd c =
    js "freira.save"
        [ ( "conversation"
          , if List.isEmpty c.turns then
                E.null

            else
                Chat.encodeConversation c
          )
        ]


scrollDown : Cmd Msg
scrollDown =
    Browser.Dom.getViewportOf "freira-transcript"
        |> Task.andThen (\box -> Browser.Dom.setViewportOf "freira-transcript" 0 box.scene.height)
        |> Task.attempt (\_ -> NoOp)


focusInput : Shared -> Cmd Msg
focusInput s =
    if s.width <= mobileMax then
        Cmd.none

    else
        Process.sleep 30 |> Task.andThen (\_ -> Browser.Dom.focus "freira-input") |> Task.attempt (\_ -> NoOp)


{-| Update one turn of the current conversation (no-op if it was reset meanwhile).
-}
patch : String -> (Turn -> Turn) -> Model -> Model
patch turnId f model =
    if Dict.get turnId model.turnConv == Just model.conv.id then
        { model | conv = Chat.updateTurn turnId f model.conv }

    else
        model


type alias Out =
    ( Model, List (Cmd Msg), List Effect )


{-| An island message that keeps its place among the others of this update.
-}
queue : String -> List ( String, E.Value ) -> Out -> Out
queue kind fields ( m, cs, es ) =
    ( { m | outbox = m.outbox ++ [ E.object (( "kind", E.string kind ) :: fields) ] }, cs, es )


addCmd : Cmd Msg -> Out -> Out
addCmd c ( m, cs, es ) =
    ( m, cs ++ [ c ], es )



-- ASKING


{-| Ask something; returns the id of the reply turn.
-}
ask : Shared -> String -> { voice : Bool, lang : Maybe Lang } -> Model -> ( Model, String, Cmd Msg )
ask s raw how model =
    let
        q =
            String.trim raw

        ( id, m1 ) =
            newId model

        conv =
            m1.conv

        now =
            m1.now

        userTurn =
            { id = "u-" ++ id, role = "user", text = q, status = "done", thinking = Nothing, tier = Nothing, ms = Nothing, model = Nothing, lang = Nothing, tools = [], confirm = Nothing, voice = how.voice, at = now }

        replyTurn =
            { userTurn | id = id, role = "freira", text = "", status = "pending" }

        history =
            Chat.historyOf conv.turns

        lang =
            Maybe.withDefault (uiLang s) how.lang

        updated =
            { conv | turns = conv.turns ++ [ userTurn, replyTurn ] }

        payload =
            E.object
                ([ ( "type", E.string "ask" )
                 , ( "id", E.string id )
                 , ( "text", E.string q )
                 , ( "history", E.list (\( role, content ) -> E.object [ ( "role", E.string role ), ( "content", E.string content ) ]) history )
                 , ( "lang", E.string (Speech.langCode lang) )
                 , ( "skipTier1", E.bool m1.skipTier1 )
                 ]
                    ++ (case conv.lastDevice of
                            Just d ->
                                [ ( "lastDevice", E.object [ ( "id", E.string d.id ), ( "name", E.string d.name ) ] ) ]

                            Nothing ->
                                []
                       )
                )
    in
    ( { m1 | conv = updated, turnConv = m1.turnConv |> Dict.insert id conv.id |> Dict.insert ("u-" ++ id) conv.id }
    , id
    , Cmd.batch [ js "freira.ws.send" [ ( "msg", payload ) ], saveCmd updated, scrollDown ]
    )


{-| Answer a confirm card (tap or spoken "sim"). Returns the id of the reply turn when confirmed.
-}
confirm : Shared -> String -> Bool -> Bool -> Model -> ( Model, Maybe String, Cmd Msg )
confirm s turnId yes voice model =
    let
        turn =
            model.conv.turns |> List.filter (\t -> t.id == turnId) |> List.head

        pending =
            turn |> Maybe.andThen .confirm |> Maybe.andThen (\c -> if c.state == "pending" then Just c else Nothing)
    in
    case ( pending, Dict.get turnId model.turnConv == Just model.conv.id ) of
        ( Just c, True ) ->
            let
                m1 =
                    patch turnId (\t -> { t | confirm = Just { c | state = if yes then "sent" else "cancelled" } }) model
            in
            if not yes then
                ( m1, Nothing, saveCmd m1.conv )

            else
                let
                    ( id, m2 ) =
                        newId m1

                    conv =
                        m2.conv

                    reply =
                        { id = id, role = "freira", text = "", status = "pending", thinking = Nothing, tier = Nothing, ms = Nothing, model = Nothing, lang = Nothing, tools = [], confirm = Nothing, voice = voice, at = m2.now }

                    updated =
                        { conv | turns = conv.turns ++ [ reply ] }
                in
                ( { m2 | conv = updated, turnConv = Dict.insert id conv.id m2.turnConv }
                , Just id
                , Cmd.batch
                    [ js "freira.ws.send"
                        [ ( "msg"
                          , E.object
                                [ ( "type", E.string "confirm" )
                                , ( "id", E.string id )
                                , ( "tool", E.string c.tool )
                                , ( "confirmToken", E.string c.confirmToken )
                                , ( "lang", E.string (Speech.langCode (uiLang s)) )
                                ]
                          )
                        ]
                    , saveCmd updated
                    , scrollDown
                    ]
                )

        _ ->
            ( model, Nothing, Cmd.none )


{-| Drop a reply in flight (barge-in, pause): its events stop, and the server stops working on it.
-}
abort : String -> Model -> ( Model, Cmd Msg )
abort turnId model =
    let
        m1 =
            patch turnId
                (\t ->
                    if t.status == "done" || t.status == "error" then
                        t

                    else
                        { t
                            | status = "done"
                            , text =
                                if t.text == "" then
                                    "…"

                                else
                                    t.text ++ " …"
                        }
                )
                { model | aborted = Set.insert turnId model.aborted }
    in
    ( m1, Cmd.batch [ js "freira.ws.abort" [ ( "id", E.string turnId ) ], saveCmd m1.conv ] )


reset : Model -> ( Model, Cmd Msg )
reset model =
    let
        pending =
            model.conv.turns |> List.filter (\t -> t.status /= "done" && t.status /= "error") |> List.map .id

        ( id, m1 ) =
            newId model
    in
    ( { m1 | aborted = List.foldl Set.insert m1.aborted pending, conv = Chat.newConversation ("c" ++ id) }
    , Cmd.batch (saveCmd (Chat.newConversation id) :: List.map (\t -> js "freira.ws.abort" [ ( "id", E.string t ) ]) pending)
    )



-- SERVER EVENTS


str : String -> D.Value -> Maybe String
str k v =
    D.decodeValue (D.field k D.string) v |> Result.toMaybe


int : String -> D.Value -> Maybe Int
int k v =
    D.decodeValue (D.field k (D.oneOf [ D.int, D.map round D.float ])) v |> Result.toMaybe


pagePath : String -> String
pagePath page =
    case page of
        "energyflow" ->
            "/"

        "home" ->
            "/"

        "devicemap" ->
            "/device-map"

        "tvcast" ->
            "/tv-cast"

        "add-device" ->
            "/devices/add"

        _ ->
            "/" ++ page


onTool : Shared -> String -> String -> D.Value -> D.Value -> Out -> Out
onTool s turnId tool args result ( model, cmds, effects ) =
    if Set.member turnId model.aborted then
        ( model, cmds, effects )

    else
        let
            navigation =
                if tool == "navigate" then
                    case D.decodeValue (D.field "page" D.string) result of
                        Ok "freira" ->
                            ( True, [] )

                        Ok page ->
                            ( False, [ NavigateTo (pagePath page) ] )

                        Err _ ->
                            ( False, [] )

                else
                    ( False, [] )

            dev =
                Chat.deviceOf result

            m1 =
                patch turnId (\t -> { t | tools = t.tools ++ [ { tool = tool, args = args, result = result } ] }) model

            m2 =
                case dev of
                    Just d ->
                        if Dict.get turnId m1.turnConv == Just m1.conv.id then
                            let
                                c =
                                    m1.conv
                            in
                            { m1 | conv = { c | lastDevice = Just d } }

                        else
                            m1

                    Nothing ->
                        m1

            m3 =
                if Tuple.first navigation then
                    { m2 | open = True }

                else
                    m2

            needsConfirm =
                D.decodeValue (D.field "needsConfirm" D.bool) result |> Result.withDefault False

            base =
                ( m3, cmds, effects ++ Tuple.second navigation )
        in
        if needsConfirm then
            let
                summary =
                    str "summary" result |> Maybe.withDefault ""

                ( mc, cs, es ) =
                    base

                m4 =
                    patch turnId (\t -> { t | confirm = Just { tool = tool, summary = summary, confirmToken = str "confirmToken" result |> Maybe.withDefault "", state = "pending" } }) mc
            in
            voiceTurnEvent s turnId (TConfirm summary) ( m4, cs, es )

        else
            base


serverEvent : Shared -> D.Value -> Model -> Out
serverEvent s e model =
    case str "id" e of
        Nothing ->
            ( model, [], [] )

        Just id ->
            if Set.member id model.aborted then
                ( model, [], [] )

            else
                let
                    start =
                        ( model, [ scrollDown ], [] )
                in
                (case str "type" e |> Maybe.withDefault "" of
                    "intent" ->
                        voiceTurnEvent s id (TIntent (str "lang" e)) start

                    "status" ->
                        let
                            m =
                                patch id (\t -> { t | status = "thinking", text = "", thinking = str "text" e, tier = int "tier" e }) model
                        in
                        ( m, [ scrollDown ], [] )

                    "tool" ->
                        onTool s
                            id
                            (str "tool" e |> Maybe.withDefault "")
                            (D.decodeValue (D.field "args" D.value) e |> Result.withDefault (E.object []))
                            (D.decodeValue (D.field "result" D.value) e |> Result.withDefault E.null)
                            start

                    "token" ->
                        let
                            tok =
                                str "text" e |> Maybe.withDefault ""

                            m =
                                patch id
                                    (\t ->
                                        { t
                                            | status = "streaming"
                                            , text =
                                                if t.status == "streaming" then
                                                    t.text ++ tok

                                                else
                                                    tok
                                        }
                                    )
                                    { model | streamed = Set.insert id model.streamed }
                        in
                        voiceTurnEvent s id (TToken tok) ( m, [ scrollDown ], [] )

                    "answer" ->
                        ( patch id (\t -> { t | text = str "text" e |> Maybe.withDefault t.text, tier = int "tier" e, ms = int "ms" e, model = str "model" e }) model, [], [] )

                    "done" ->
                        let
                            reply =
                                str "reply" e

                            m =
                                patch id
                                    (\t ->
                                        { t
                                            | status = "done"
                                            , text = Maybe.withDefault t.text reply
                                            , tier = int "tier" e
                                            , ms = int "ms" e
                                            , model = str "model" e
                                            , lang =
                                                case str "lang" e of
                                                    Just lg ->
                                                        Just lg

                                                    Nothing ->
                                                        t.lang
                                        }
                                    )
                                    model
                        in
                        voiceTurnEvent s id (TDone (Maybe.withDefault "" reply) (str "lang" e) (Set.member id model.streamed)) ( m, [ scrollDown ], [] )

                    "error" ->
                        let
                            msg =
                                str "error" e |> Maybe.withDefault "Error"
                        in
                        voiceTurnEvent s id (TError msg) ( patch id (\t -> { t | status = "error", text = msg }) model, [ scrollDown ], [] )

                    _ ->
                        start
                )
                    |> (\( m, cs, es ) -> ( m, cs ++ [ saveCmd m.conv ], es ))


{-| The HTTP answer (when the socket is down): `{reply, tier, ms, model, lang, actions:[{tool, input, output}]}`.
-}
httpAnswer : Shared -> String -> Result String D.Value -> Model -> Out
httpAnswer s id result model =
    case result of
        Ok data ->
            let
                actions =
                    D.decodeValue (D.field "actions" (D.list D.value)) data |> Result.withDefault []

                withTools =
                    List.foldl
                        (\act acc ->
                            onTool s
                                id
                                (str "tool" act |> Maybe.withDefault "")
                                (D.decodeValue (D.field "input" D.value) act |> Result.withDefault (E.object []))
                                (D.decodeValue (D.field "output" D.value) act |> Result.withDefault E.null)
                                acc
                        )
                        ( model, [], [] )
                        actions

                ( m, cs, es ) =
                    withTools

                reply =
                    str "reply" data |> Maybe.withDefault ""

                m2 =
                    patch id (\t -> { t | status = "done", text = reply, tier = int "tier" data, ms = int "ms" data, model = str "model" data, lang = str "lang" data }) m
            in
            voiceTurnEvent s id (TDone reply (str "lang" data) False) ( m2, cs ++ [ saveCmd m2.conv, scrollDown ], es )

        Err err ->
            let
                msg =
                    l (uiLang s) "Servidor indisponível" "Server unreachable" ++ ": " ++ err

                m =
                    patch id (\t -> { t | status = "error", text = msg }) model
            in
            voiceTurnEvent s id (TError msg) ( m, [ saveCmd m.conv ], [] )


viaHttp : D.Value -> Cmd Msg
viaHttp msg =
    let
        id =
            str "id" msg |> Maybe.withDefault ""

        get k =
            D.decodeValue (D.field k D.value) msg |> Result.toMaybe

        body =
            if str "type" msg == Just "confirm" then
                E.object
                    [ ( "confirm", E.object [ ( "tool", Maybe.withDefault E.null (get "tool") ), ( "confirmToken", Maybe.withDefault E.null (get "confirmToken") ) ] )
                    , ( "lang", Maybe.withDefault E.null (get "lang") )
                    ]

            else
                E.object
                    (List.filterMap identity
                        [ get "text" |> Maybe.map (\v -> ( "message", v ))
                        , get "history" |> Maybe.map (\v -> ( "history", v ))
                        , get "lang" |> Maybe.map (\v -> ( "lang", v ))
                        , get "skipTier1" |> Maybe.map (\v -> ( "skipTier1", v ))
                        , get "lastDevice" |> Maybe.map (\v -> ( "lastDevice", v ))
                        ]
                    )
    in
    Http.request
        { method = "POST"
        , headers = []
        , url = "/api/assistant"
        , body = Http.jsonBody body
        , expect =
            Http.expectStringResponse (Answered id)
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ b ->
                            D.decodeString D.value b |> Result.mapError D.errorToString

                        Http.BadStatus_ meta b ->
                            Err (D.decodeString (D.field "error" D.string) b |> Result.withDefault ("/api/assistant: HTTP " ++ String.fromInt meta.statusCode))

                        Http.Timeout_ ->
                            Err "timeout"

                        Http.NetworkError_ ->
                            Err "Failed to fetch"

                        Http.BadUrl_ u ->
                            Err u
                )
        , timeout = Just 180000
        , tracker = Nothing
        }



-- VOICE SESSION (React voice/session.ts)


type TurnEvent
    = TIntent (Maybe String)
    | TToken String
    | TConfirm String
    | TDone String (Maybe String) Bool
    | TError String


newVoice : Voice
newVoice =
    { machine = Machine.initial
    , ready = False
    , loading = Nothing
    , heard = ""
    , caption = ""
    , error = Nothing
    , confirm = Nothing
    , pendingConfirm = Nothing
    , replyId = Nothing
    , replyTurn = 0
    , replyLang = Pt
    , heardLang = Nothing
    , stream = Speech.newStream
    , acked = False
    , ackText = ""
    , ackGen = 0
    , spokeTurn = -1
    , confirmSpoken = False
    , audioStartedAt = -1000000
    , tts = "…"
    , stt = "…"
    }


withVoice : (Voice -> Out -> Out) -> Out -> Out
withVoice f (( m, _, _ ) as out) =
    case m.voice of
        Just v ->
            f v out

        Nothing ->
            out


setVoice : Voice -> Out -> Out
setVoice v ( m, cs, es ) =
    ( { m | voice = Just v }, cs, es )


speechLang : Model -> String
speechLang model =
    case Dict.get "freira-lang" model.store of
        Just "pt" ->
            "pt"

        Just "en" ->
            "en"

        _ ->
            "auto"


dispatch : Shared -> Machine.Event -> Out -> Out
dispatch s ev =
    withVoice
        (\v out ->
            let
                ( state, effects ) =
                    Machine.reduce v.machine ev

                left =
                    v.machine.phase == Speaking && state.phase /= Speaking

                out1 =
                    setVoice { v | machine = state } out
                        |> (if left then
                                queue "freira.vad.speaking" [ ( "on", E.bool False ) ]

                            else
                                identity
                           )
            in
            List.foldl (runEffect s) out1 effects
        )


runEffect : Shared -> Machine.Effect -> Out -> Out
runEffect s ef =
    withVoice
        (\v ( m, cs, es ) ->
            case ef of
                Machine.Listen ->
                    queue "freira.vad.start" [] ( m, cs, es )

                Machine.StopListening ->
                    queue "freira.vad.pause" [] ( m, cs, es )

                Machine.StopTts ->
                    ( { m | voice = Just { v | caption = "" } }, cs, es )
                        |> queue "freira.tts.stop" []
                        |> queue "freira.vad.speaking" [ ( "on", E.bool False ) ]

                Machine.AbortReply ->
                    let
                        ( m1, c1 ) =
                            case v.replyId of
                                Just rid ->
                                    abort rid m

                                Nothing ->
                                    ( m, Cmd.none )
                    in
                    ( { m1 | voice = Just { v | replyId = Nothing, stream = Speech.newStream } }, cs ++ [ c1 ], es )

                Machine.Transcribe ->
                    queue "freira.stt.transcribe"
                        [ ( "lang", E.string (speechLang m) )
                        , ( "hint", E.string (Speech.langCode (Maybe.withDefault (uiLang s) v.heardLang)) )
                        ]
                        ( m, cs, es )

                Machine.Ask text turn ->
                    voiceAsk s text turn ( m, cs, es ) |> armAck turn

                Machine.Speak text ->
                    queue "freira.tts.enqueue" [ ( "text", E.string text ), ( "lang", E.string (Speech.langCode v.replyLang) ) ] ( m, cs, es )
        )


armAck : Int -> Out -> Out
armAck turn =
    withVoice
        (\v out ->
            let
                gen =
                    v.ackGen + 1
            in
            setVoice { v | ackGen = gen } out
                |> addCmd (Process.sleep (toFloat Speech.ackDelayMs) |> Task.andThen (\_ -> Time.now) |> Task.perform (AckFire gen turn))
        )


{-| The only acknowledgement: if this turn is still silent 2.5 s after the question went out (and
none was said within the cooldown), one short line.
-}
ackFire : Shared -> Int -> Int -> Int -> Out -> Out
ackFire s gen turn now =
    withVoice
        (\v ( m, cs, es ) ->
            if gen /= v.ackGen || v.acked || v.machine.turn /= turn || v.replyTurn /= turn || v.machine.phase /= Thinking || v.replyId == Nothing then
                ( m, cs, es )

            else if not (Speech.shouldAcknowledge { now = now, askedAt = now - Speech.ackDelayMs, spoke = v.spokeTurn == turn, lastAckAt = Maybe.map Tuple.first m.lastAck }) then
                ( m, cs, es )

            else
                let
                    text =
                        Speech.acknowledgement v.replyLang (toFloat (modBy 1000 now) / 1000) (Maybe.map Tuple.second m.lastAck)
                in
                say s text ( { m | lastAck = Just ( now, text ), voice = Just { v | acked = True, ackText = text } }, cs, es )
        )


say : Shared -> String -> Out -> Out
say s raw =
    withVoice
        (\v out ->
            let
                text =
                    Speech.plainText raw
            in
            if text == "" then
                out

            else
                setVoice { v | spokeTurn = v.replyTurn } out |> dispatch s (Machine.Say text v.replyTurn)
        )


voiceAsk : Shared -> String -> Int -> Out -> Out
voiceAsk s text turn =
    withVoice
        (\v ( m, cs, es ) ->
            let
                replyLang =
                    case v.heardLang of
                        Just h ->
                            h

                        Nothing ->
                            Speech.detectLang text (uiLang s)

                v1 =
                    { v | replyTurn = turn, replyLang = replyLang, stream = Speech.newStream, acked = False, confirmSpoken = False }
            in
            case v1.pendingConfirm of
                Just pending ->
                    case Speech.yesNo text of
                        Just yes ->
                            handleConfirm s pending yes turn ( { m | voice = Just v1 }, cs, es )

                        Nothing ->
                            -- Something else: a new question.
                            askNow s text { v1 | pendingConfirm = Nothing, confirm = Nothing } ( m, cs, es )

                Nothing ->
                    askNow s text v1 ( m, cs, es )
        )


askNow : Shared -> String -> Voice -> Out -> Out
askNow s text v ( m, cs, es ) =
    let
        ( m1, id, cmd ) =
            ask s text { voice = True, lang = Just v.replyLang } m
    in
    ( { m1 | voice = Just { v | replyId = Just id } }, cs ++ [ cmd ], es )


handleConfirm : Shared -> { turnId : String, summary : String } -> Bool -> Int -> Out -> Out
handleConfirm s pending yes turn =
    withVoice
        (\v ( m, cs, es ) ->
            let
                v1 =
                    { v | pendingConfirm = Nothing, confirm = Nothing, replyTurn = turn }

                ( m1, newId_, cmd ) =
                    confirm s pending.turnId yes True { m | voice = Just v1 }

                mach =
                    v1.machine

                -- From a tap the machine may be listening: move it to thinking so the result is spoken.
                thinking =
                    if mach.phase == Listening then
                        { mach | phase = Thinking, replyDone = False, speaking = 0 }

                    else
                        mach
            in
            case ( yes, newId_ ) of
                ( True, Just rid ) ->
                    ( { m1 | voice = Just { v1 | replyId = Just rid, stream = Speech.newStream, confirmSpoken = False, acked = True, machine = thinking } }, cs ++ [ cmd ], es )

                _ ->
                    ( { m1 | voice = Just { v1 | machine = thinking } }, cs ++ [ cmd ], es )
                        |> say s (l v1.replyLang "Tudo bem, não fiz nada." "Okay, I didn't do anything.")
                        |> dispatch s (Machine.ReplyDone turn)
        )


voiceTurnEvent : Shared -> String -> TurnEvent -> Out -> Out
voiceTurnEvent s turnId ev =
    withVoice
        (\v out ->
            if v.replyId /= Just turnId || v.machine.turn /= v.replyTurn then
                out

            else
                case ev of
                    TIntent lang ->
                        case lang |> Maybe.andThen Speech.langFromCode of
                            Just lg ->
                                setVoice { v | replyLang = lg } out

                            Nothing ->
                                out

                    TToken tok ->
                        let
                            ( sentences, stream ) =
                                Speech.push tok v.stream
                        in
                        List.foldl (say s) (setVoice { v | stream = stream } out) sentences

                    TConfirm summary ->
                        setVoice { v | pendingConfirm = Just { turnId = turnId, summary = summary }, confirmSpoken = True, confirm = Just summary } out
                            |> say s (Speech.spokenConfirm summary v.replyLang)

                    TDone text lang streamed ->
                        let
                            v1 =
                                case lang |> Maybe.andThen Speech.langFromCode of
                                    Just lg ->
                                        { v | replyLang = lg }

                                    Nothing ->
                                        v

                            sentences =
                                if v1.confirmSpoken then
                                    []

                                else if streamed then
                                    -- Sentences went out as they streamed; only the tail is left.
                                    Speech.flush v1.stream

                                else
                                    -- Instant answers arrive whole: split them so the first sentence starts sooner.
                                    let
                                        ( first, rest ) =
                                            Speech.push (text ++ " ") Speech.newStream
                                    in
                                    first ++ Speech.flush rest

                            out1 =
                                List.foldl (say s) (setVoice { v1 | stream = Speech.newStream } out) sentences
                        in
                        out1
                            |> withVoice (\v2 o -> setVoice { v2 | replyId = Nothing } o)
                            |> dispatch s (Machine.ReplyDone v1.replyTurn)

                    TError text ->
                        say s (String.left 160 text) out
                            |> withVoice (\v2 o -> setVoice { v2 | replyId = Nothing } o)
                            |> dispatch s (Machine.ReplyDone v.replyTurn)
        )


{-| Whisper's hallucinations on noise: "[BLANK_AUDIO]", "Obrigado.", "you".
-}
cleanTranscript : String -> Maybe String
cleanTranscript text =
    let
        clean =
            Regex.replace (Regex.fromString "\\[[^\\]]*\\]|\\([^)]*\\)" |> Maybe.withDefault Regex.never) (\_ -> "") (String.trim text) |> String.trim

        noise =
            Regex.fromStringWith { caseInsensitive = True, multiline = False } "^(obrigad[oa]\\.?|thank you\\.?|you\\.?|\\.+)$" |> Maybe.withDefault Regex.never
    in
    if clean == "" || Regex.contains noise clean then
        Nothing

    else
        Just clean


voiceFromJs : Shared -> String -> D.Value -> Out -> Out
voiceFromJs s kind v =
    withVoice
        (\voice out ->
            let
                num k =
                    D.decodeValue (D.field k D.float) v |> Result.withDefault 0

                pt =
                    uiLang s == Pt
            in
            case kind of
                "freira.voice.ready" ->
                    setVoice { voice | ready = True, loading = Nothing, tts = str "tts" v |> Maybe.withDefault "?", stt = str "stt" v |> Maybe.withDefault "?" } out
                        |> dispatch s Machine.Start

                "freira.voice.blocked" ->
                    setVoice { voice | loading = Nothing, error = str "message" v } out

                "freira.voice.error" ->
                    setVoice { voice | loading = Nothing, error = str "message" v } out

                "freira.vad.speechStart" ->
                    -- Freira's own voice leaking into the mic right as a sentence starts is not a barge-in.
                    if voice.machine.phase == Speaking && num "t" - voice.audioStartedAt < 300 then
                        out

                    else
                        dispatch s Machine.SpeechStart (setVoice { voice | error = Nothing } out)

                "freira.vad.speechEnd" ->
                    dispatch s Machine.SpeechEnd out

                "freira.vad.misfire" ->
                    dispatch s Machine.Misfire out

                "freira.stt.result" ->
                    case cleanTranscript (str "text" v |> Maybe.withDefault "") of
                        Nothing ->
                            dispatch s Machine.EmptyTranscript out

                        Just clean ->
                            let
                                setting =
                                    speechLang (let ( m, _, _ ) = out in m)

                                fallback =
                                    Maybe.withDefault (uiLang s) voice.heardLang

                                detected =
                                    case Speech.langFromCode setting of
                                        Just pinned ->
                                            pinned

                                        Nothing ->
                                            case str "lang" v |> Maybe.andThen Speech.langFromCode of
                                                Just lg ->
                                                    lg

                                                Nothing ->
                                                    Speech.detectLang clean fallback

                                -- Safety net for a wrong detection: the words themselves are clearly the other language.
                                heard =
                                    if setting == "auto" && Speech.wrongLanguage clean detected then
                                        if detected == Pt then
                                            En

                                        else
                                            Pt

                                    else
                                        detected
                            in
                            setVoice { voice | heardLang = Just heard, heard = clean } out
                                |> dispatch s (Machine.Transcript clean)

                "freira.stt.error" ->
                    dispatch s (Machine.Error ((if pt then "Não entendi" else "Didn't catch that") ++ ": " ++ (str "message" v |> Maybe.withDefault ""))) out

                "freira.tts.start" ->
                    setVoice { voice | audioStartedAt = num "t", caption = str "text" v |> Maybe.withDefault voice.caption } out
                        |> queue "freira.vad.speaking" [ ( "on", E.bool True ) ]

                "freira.tts.end" ->
                    dispatch s Machine.TtsDone out

                _ ->
                    out
        )


startVoice : Shared -> Model -> ( Model, Cmd Msg )
startVoice s model =
    case model.voice of
        Just _ ->
            ( { model | open = True }, Cmd.none )

        Nothing ->
            ( { model | open = True, settingsOpen = False, voice = Just { newVoice | loading = Just (l (uiLang s) "Ligando o microfone…" "Starting the microphone…"), replyLang = uiLang s } }
            , js "freira.voice.start" [ ( "lang", E.string (Speech.langCode (uiLang s)) ) ]
            )


stopVoice : Shared -> Model -> Out
stopVoice s model =
    case model.voice of
        Just _ ->
            let
                ( m, cs, es ) =
                    dispatch s Machine.Stop ( model, [], [] )
            in
            queue "freira.voice.stop" [] ( { m | voice = Nothing }, cs, es )

        Nothing ->
            ( model, [], [] )



-- UPDATE


clampF : Float -> Float -> Float -> Float
clampF lo hi v =
    max lo (min hi v)


vp : Shared -> Size
vp s =
    { w = toFloat s.width, h = toFloat s.height }


bubblePos : Shared -> Model -> Pos
bubblePos s model =
    let
        v =
            vp s
    in
    case model.bubble of
        Just b ->
            { x = clampF 0 (v.w - bubbleSize) b.x, y = clampF 0 (v.h - bubbleSize) b.y }

        Nothing ->
            { x = v.w - bubbleSize - margin, y = v.h - bubbleSize - margin }


winSize : Shared -> Model -> Size
winSize s model =
    let
        v =
            vp s
    in
    { w = clampF 320 (v.w - 16) model.winSize.w, h = clampF 380 (v.h - 16) model.winSize.h }


winPos : Shared -> Model -> Pos
winPos s model =
    let
        v =
            vp s

        size =
            winSize s model
    in
    case model.winPos of
        Just p ->
            { x = clampF 0 (max 0 (v.w - size.w)) p.x, y = clampF 0 (max 0 (v.h - size.h)) p.y }

        Nothing ->
            { x = v.w - size.w - margin, y = v.h - size.h - margin }


posDecoder : D.Decoder Pos
posDecoder =
    D.map2 Pos (D.field "x" D.float) (D.field "y" D.float)


readStore : String -> D.Decoder a -> Dict String String -> Maybe a
readStore key dec store =
    Dict.get key store |> Maybe.andThen (\raw -> D.decodeString dec raw |> Result.toMaybe)


encodePos : Pos -> String
encodePos p =
    E.encode 0 (E.object [ ( "x", E.float p.x ), ( "y", E.float p.y ) ])


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update s msg model =
    let
        ( m, cmd, effects ) =
            updateStep s msg model
    in
    if List.isEmpty m.outbox then
        ( m, cmd, effects )

    else
        ( { m | outbox = [] }, Cmd.batch [ cmd, js "freira.batch" [ ( "msgs", E.list identity m.outbox ) ] ], effects )


updateStep : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
updateStep s msg model0 =
    let
        model =
            { model0 | now = max model0.now s.now }

        done ( m, cs, es ) =
            ( m, Cmd.batch cs, es )
    in
    case msg of
        SettingsLoaded (Ok on) ->
            setEnabled s on model

        SettingsLoaded (Err _) ->
            setEnabled s False model

        RedirectHome ->
            ( model, Cmd.none, [ ReplaceUrl "/" ] )

        Tick p ->
            ( { model | now = Time.posixToMillis p }, Cmd.none, [] )

        FromJs v ->
            let
                kind =
                    str "kind" v |> Maybe.withDefault ""
            in
            if kind == "freira.boot" then
                let
                    store =
                        D.decodeValue (D.field "store" (D.dict D.string)) v |> Result.withDefault Dict.empty

                    conv =
                        D.decodeValue (D.field "conversation" Chat.conversationDecoder) v |> Result.toMaybe |> Maybe.map Chat.interrupted
                in
                ( { model
                    | booted = True
                    , store = store
                    , skipTier1 = D.decodeValue (D.field "skipTier1" D.bool) v |> Result.withDefault False
                    , bubble = readStore "freira-bubble-pos" posDecoder store
                    , winPos = readStore "freira-window-pos" posDecoder store
                    , winSize = readStore "freira-window-size" (D.map2 Size (D.field "w" D.float) (D.field "h" D.float)) store |> Maybe.withDefault model.winSize
                    , conv = Maybe.withDefault model.conv conv
                    , turnConv =
                        case conv of
                            Just c ->
                                List.foldl (\t d -> Dict.insert t.id c.id d) model.turnConv c.turns

                            Nothing ->
                                model.turnConv
                  }
                , Cmd.none
                , []
                )

            else if kind == "freira.flag" then
                setEnabled s (D.decodeValue (D.field "on" D.bool) v |> Result.withDefault False) model

            else if kind == "freira.ws.status" then
                ( { model | connected = D.decodeValue (D.field "connected" D.bool) v |> Result.withDefault False }, Cmd.none, [] )

            else if kind == "freira.ws.event" then
                case D.decodeValue (D.field "event" D.value) v of
                    Ok e ->
                        done (serverEvent s e model)

                    Err _ ->
                        ( model, Cmd.none, [] )

            else if kind == "freira.ws.unavailable" then
                case D.decodeValue (D.field "msg" D.value) v of
                    Ok m ->
                        ( model, viaHttp m, [] )

                    Err _ ->
                        ( model, Cmd.none, [] )

            else if String.startsWith "freira.rec." kind then
                ( model, Cmd.none, [] )

            else
                done (voiceFromJs s kind v ( model, [], [] ))

        Open ->
            ( { model | open = True }, focusInput s, [] )

        Toggle ->
            if model.open then
                ( { model | open = False }, Cmd.none, [] )

            else
                ( { model | open = True }, Cmd.batch [ focusInput s, scrollDown ], [] )

        Minimize ->
            ( { model | open = False, settingsOpen = False }, Cmd.none, [] )

        Close ->
            let
                ( m, cs, es ) =
                    stopVoice s model
            in
            ( { m | open = False, settingsOpen = False }, Cmd.batch cs, es )

        Input t ->
            ( { model | text = t }, Cmd.none, [] )

        Send ->
            sendText s model.text model

        SendText t ->
            sendText s t model

        NewChat ->
            let
                ( m, cmd ) =
                    reset model
            in
            ( { m | text = "" }, cmd, [] )

        ToggleSettings ->
            ( { model | settingsOpen = not model.settingsOpen }, Cmd.none, [] )

        SetStore k val ->
            ( { model | store = Dict.insert k val model.store }, js "freira.store.set" [ ( "key", E.string k ), ( "value", E.string val ) ], [] )

        OpenRecorder ->
            let
                ( r, cmd ) =
                    Recorder.init
            in
            ( { model | recorder = Just r }, Cmd.map RecorderMsg cmd, [] )

        CloseRecorder ->
            ( { model | recorder = Nothing }, Cmd.none, [] )

        RecorderMsg rm ->
            case model.recorder of
                Just r ->
                    let
                        ( r2, cmd ) =
                            Recorder.update (Speech.langCode (uiLang s)) rm r
                    in
                    ( { model | recorder = Just r2 }, Cmd.map RecorderMsg cmd, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        VoiceOpen ->
            let
                ( m, cmd ) =
                    startVoice s model
            in
            ( m, cmd, [] )

        VoiceEnd ->
            done (stopVoice s model)

        VoicePause ->
            done (dispatch s Machine.Pause ( model, [], [] ))

        VoiceResume ->
            done (dispatch s Machine.Resume ( model, [], [] ))

        VoiceConfirm yes ->
            case model.voice |> Maybe.andThen .pendingConfirm of
                Just pending ->
                    done (handleConfirm s pending yes (model.voice |> Maybe.map (.machine >> .turn) |> Maybe.withDefault 0) ( model, [], [] ))

                Nothing ->
                    ( model, Cmd.none, [] )

        ConfirmCard turnId yes ->
            let
                ( m, _, cmd ) =
                    confirm s turnId yes False model
            in
            ( m, cmd, [] )

        DragStart target x y ->
            let
                from =
                    case target of
                        BubbleDrag ->
                            bubblePos s model

                        WindowDrag ->
                            winPos s model
            in
            ( { model | drag = Just { target = target, sx = x, sy = y, from = from, moved = False } }, Cmd.none, [] )

        DragMove x y ->
            case model.drag of
                Just d ->
                    let
                        dx =
                            x - d.sx

                        dy =
                            y - d.sy
                    in
                    if not d.moved && sqrt (dx * dx + dy * dy) < 5 then
                        ( model, Cmd.none, [] )

                    else
                        let
                            v =
                                vp s

                            p =
                                { x = d.from.x + dx, y = d.from.y + dy }
                        in
                        case d.target of
                            BubbleDrag ->
                                ( { model | drag = Just { d | moved = True }, bubble = Just { x = clampF 0 (v.w - bubbleSize) p.x, y = clampF 0 (v.h - bubbleSize) p.y } }, Cmd.none, [] )

                            WindowDrag ->
                                let
                                    size =
                                        winSize s model
                                in
                                ( { model | drag = Just { d | moved = True }, winPos = Just { x = clampF 0 (max 0 (v.w - size.w)) p.x, y = clampF 0 (max 0 (v.h - size.h)) p.y } }, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        DragEnd ->
            case model.drag of
                Just d ->
                    if d.moved then
                        case d.target of
                            BubbleDrag ->
                                ( { model | drag = Nothing, justDragged = True }
                                , model.bubble |> Maybe.map (\b -> js "freira.store.set" [ ( "key", E.string "freira-bubble-pos" ), ( "value", E.string (encodePos b) ) ]) |> Maybe.withDefault Cmd.none
                                , []
                                )

                            WindowDrag ->
                                ( { model | drag = Nothing }
                                , model.winPos |> Maybe.map (\p -> js "freira.store.set" [ ( "key", E.string "freira-window-pos" ), ( "value", E.string (encodePos p) ) ]) |> Maybe.withDefault Cmd.none
                                , []
                                )

                    else
                        ( { model | drag = Nothing }, Cmd.none, [] )

                Nothing ->
                    ( model, Cmd.none, [] )

        BubbleClick ->
            if model.justDragged then
                ( { model | justDragged = False }, Cmd.none, [] )

            else
                ( { model | open = True }, Cmd.batch [ focusInput s, scrollDown ], [] )

        Escape inside ->
            if not model.open then
                ( model, Cmd.none, [] )

            else if model.voice /= Nothing then
                done (stopVoice s model)

            else if model.settingsOpen then
                ( { model | settingsOpen = False }, Cmd.none, [] )

            else if inside then
                ( { model | open = False }, Cmd.none, [] )

            else
                ( model, Cmd.none, [] )

        Answered id result ->
            done (httpAnswer s id result model)

        AckFire gen turn p ->
            done (ackFire s gen turn (Time.posixToMillis p) ( model, [], [] ))

        NoOp ->
            ( model, Cmd.none, [] )


setEnabled : Shared -> Bool -> Model -> ( Model, Cmd Msg, List Effect )
setEnabled s on model =
    if on then
        ( { model | enabled = True, open = model.open || model.openWhenEnabled, openWhenEnabled = False }
        , Cmd.batch [ js "freira.ws.open" [], if model.openWhenEnabled then focusInput s else Cmd.none ]
        , []
        )

    else
        let
            ( m, cs, es ) =
                stopVoice s model
        in
        ( { m | enabled = False, open = False, settingsOpen = False }, Cmd.batch cs, es )


sendText : Shared -> String -> Model -> ( Model, Cmd Msg, List Effect )
sendText s t model =
    if String.trim t == "" then
        ( model, Cmd.none, [] )

    else
        let
            ( m, _, cmd ) =
                ask s t { voice = False, lang = Nothing } model
        in
        ( { m | text = "" }, cmd, [] )


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch
        [ Ports.fromJs FromJs
        , Time.every 1000 Tick
        , if model.enabled then
            Browser.Events.onKeyDown keyDecoder

          else
            Sub.none
        , case model.drag of
            Just _ ->
                Sub.batch
                    [ Browser.Events.onMouseMove (D.map2 DragMove (D.field "clientX" D.float) (D.field "clientY" D.float))
                    , Browser.Events.onMouseUp (D.succeed DragEnd)
                    ]

            Nothing ->
                Sub.none
        , case model.recorder of
            Just r ->
                Sub.map RecorderMsg (Recorder.subscriptions r)

            Nothing ->
                Sub.none
        ]


insideWidget : D.Decoder Bool
insideWidget =
    D.oneOf
        [ D.field "dataset" (D.field "testid" D.string)
            |> D.andThen
                (\tid ->
                    if tid == "freira-widget" then
                        D.succeed True

                    else
                        D.fail "no"
                )
        , D.field "parentElement" (D.lazy (\_ -> insideWidget))
        , D.succeed False
        ]


keyDecoder : D.Decoder Msg
keyDecoder =
    D.map3 (\k mod inside -> ( k, mod, inside ))
        (D.field "key" D.string)
        (D.map2 (||) (D.oneOf [ D.field "metaKey" D.bool, D.succeed False ]) (D.oneOf [ D.field "ctrlKey" D.bool, D.succeed False ]))
        (D.oneOf [ D.field "target" insideWidget, D.succeed False ])
        |> D.andThen
            (\( k, mod, inside ) ->
                if mod && String.toLower k == "k" then
                    D.succeed Toggle

                else if k == "Escape" then
                    D.succeed (Escape inside)

                else
                    D.fail "other"
            )


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing



-- VIEW


suggestions : Lang -> List String
suggestions lang =
    case lang of
        Pt ->
            [ "Como está a energia agora?", "É uma boa hora para ligar a máquina de lavar?", "Quantos ovos hoje?", "O que aconteceu durante a noite?" ]

        En ->
            [ "How's the energy right now?", "Is it a good time to run the washing machine?", "How many eggs today?", "What happened overnight?" ]


avatarState : Model -> String
avatarState model =
    case model.voice of
        Just v ->
            if v.loading /= Nothing && v.machine.phase == Off then
                "idle"

            else
                phaseAvatar v.machine.phase

        Nothing ->
            if busy model then
                "thinking"

            else
                "idle"


phaseAvatar : Phase -> String
phaseAvatar p =
    case p of
        Off ->
            "idle"

        Listening ->
            "listening"

        Hearing ->
            "listening"

        Transcribing ->
            "thinking"

        Thinking ->
            "thinking"

        Speaking ->
            "speaking"

        Paused ->
            "paused"


pointerStart : DragTarget -> Html.Attribute Msg
pointerStart target =
    on "pointerdown"
        (D.map3 (\b x y -> ( b, x, y ))
            (D.oneOf [ D.field "button" D.int, D.succeed 0 ])
            (D.field "clientX" D.float)
            (D.field "clientY" D.float)
            |> D.andThen
                (\( b, x, y ) ->
                    if b == 0 then
                        D.succeed (DragStart target x y)

                    else
                        D.fail "not the main button"
                )
        )


px : Float -> String
px v =
    String.fromFloat v ++ "px"


icon : String -> List (Svg.Svg msg) -> Html msg
icon stroke paths =
    Svg.svg [ SA.viewBox "0 0 24 24", SA.width "16", SA.height "16", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth stroke, SA.strokeLinecap "round", SA.strokeLinejoin "round" ] paths


view : Shared -> { page : Maybe String, pageLabel : String, collapsed : Bool } -> Model -> Html Msg
view s _ model =
    if not model.enabled || s.kiosk then
        text ""

    else
        let
            lang =
                uiLang s
        in
        div [ class "fw-root", style "display" "contents" ]
            [ if model.open then
                viewWindow s lang model

              else
                let
                    pos =
                        bubblePos s model
                in
                button
                    [ class
                        ("fw-bubble"
                            ++ (if model.voice /= Nothing then
                                    " is-voice"

                                else
                                    ""
                               )
                        )
                    , testid "freira-launcher"
                    , attribute "aria-label" (l lang "Abrir o Freira" "Open Freira")
                    , title "Freira (⌘/Ctrl-K)"
                    , style "left" (px pos.x)
                    , style "top" (px pos.y)
                    , pointerStart BubbleDrag
                    , onClick BubbleClick
                    ]
                    [ Avatar.view { size = 46, state = avatarState model, level = 0, extraClass = "" } ]
            , case model.recorder of
                Just r ->
                    div [ class "fw-modal", testid "freira-recorder-modal", onClick CloseRecorder ]
                        [ div [ class "fw-modal-box", stopPropagationOn "click" (D.succeed ( NoOp, True )) ]
                            [ Recorder.view (Speech.langCode lang) { onClose = CloseRecorder } RecorderMsg r ]
                        ]

                Nothing ->
                    text ""
            ]


viewWindow : Shared -> Lang -> Model -> Html Msg
viewWindow s lang model =
    let
        mobile =
            s.width <= mobileMax

        pos =
            winPos s model

        size =
            winSize s model

        isBusy =
            busy model

        status =
            if model.voice /= Nothing then
                l lang "conversa por voz" "voice conversation"

            else if isBusy then
                l lang "pensando…" "thinking…"

            else
                l lang "seu assistente da casa e do sítio" "your home & farm assistant"

        turns =
            model.conv.turns

        noDrag =
            stopPropagationOn "pointerdown" (D.succeed ( NoOp, True ))
    in
    div
        ([ class
            ("fw"
                ++ (if mobile then
                        " is-mobile"

                    else
                        ""
                   )
                ++ (if model.voice /= Nothing then
                        " is-voice"

                    else
                        ""
                   )
            )
         , testid "freira-widget"
         , attribute "role" "dialog"
         , attribute "aria-label" "Freira"
         ]
            ++ (if mobile then
                    []

                else
                    [ style "left" (px pos.x), style "top" (px pos.y), style "width" (px size.w), style "height" (px size.h) ]
               )
        )
        ([ header
            (class "fw-head"
                :: testid "freira-widget-head"
                :: (if mobile then
                        []

                    else
                        [ pointerStart WindowDrag ]
                   )
            )
            [ Avatar.view { size = 32, state = avatarState model, level = 0, extraClass = "fw-head-avatar" }
            , div [ class "fw-title" ]
                [ div [ class "fw-name" ] [ text "Freira" ]
                , div [ class "fw-sub" ]
                    [ span
                        [ class
                            ("fw-dot"
                                ++ (if model.connected then
                                        " is-on"

                                    else
                                        ""
                                   )
                            )
                        ]
                        []
                    , text status
                    ]
                ]
            , div [ class "fw-actions", noDrag ]
                [ button
                    [ class
                        ("fw-icon"
                            ++ (if model.settingsOpen then
                                    " is-active"

                                else
                                    ""
                               )
                        )
                    , testid "freira-settings-btn"
                    , title (l lang "Configurações" "Settings")
                    , attribute "aria-label" (l lang "Configurações" "Settings")
                    , attribute "aria-expanded"
                        (if model.settingsOpen then
                            "true"

                         else
                            "false"
                        )
                    , onClick ToggleSettings
                    ]
                    [ icon "2"
                        [ Svg.circle [ SA.cx "12", SA.cy "12", SA.r "3" ] []
                        , Svg.path [ SA.d "M19.4 15a1.65 1.65 0 0 0 .33 1.82l.06.06a2 2 0 1 1-2.83 2.83l-.06-.06a1.65 1.65 0 0 0-1.82-.33 1.65 1.65 0 0 0-1 1.51V21a2 2 0 1 1-4 0v-.09A1.65 1.65 0 0 0 9 19.4a1.65 1.65 0 0 0-1.82.33l-.06.06a2 2 0 1 1-2.83-2.83l.06-.06A1.65 1.65 0 0 0 4.68 15a1.65 1.65 0 0 0-1.51-1H3a2 2 0 1 1 0-4h.09A1.65 1.65 0 0 0 4.6 9a1.65 1.65 0 0 0-.33-1.82l-.06-.06a2 2 0 1 1 2.83-2.83l.06.06A1.65 1.65 0 0 0 9 4.68a1.65 1.65 0 0 0 1-1.51V3a2 2 0 1 1 4 0v.09a1.65 1.65 0 0 0 1 1.51 1.65 1.65 0 0 0 1.82-.33l.06-.06a2 2 0 1 1 2.83 2.83l-.06.06A1.65 1.65 0 0 0 19.4 9a1.65 1.65 0 0 0 1.51 1H21a2 2 0 1 1 0 4h-.09a1.65 1.65 0 0 0-1.51 1z" ] []
                        ]
                    ]
                , button [ class "fw-icon", testid "freira-new-chat", title (l lang "Nova conversa" "New conversation"), attribute "aria-label" (l lang "Nova conversa" "New conversation"), disabled (List.isEmpty turns), onClick NewChat ]
                    [ icon "2" [ Svg.path [ SA.d "M12 20h9" ] [], Svg.path [ SA.d "M16.5 3.5a2.12 2.12 0 0 1 3 3L7 19l-4 1 1-4z" ] [] ] ]
                , button [ class "fw-icon", testid "freira-minimize", title (l lang "Minimizar" "Minimize"), attribute "aria-label" (l lang "Minimizar" "Minimize"), onClick Minimize ]
                    [ icon "2.2" [ Svg.path [ SA.d "M5 12h14" ] [] ] ]
                , button [ class "fw-icon", testid "freira-close", title (l lang "Fechar" "Close"), attribute "aria-label" (l lang "Fechar" "Close"), onClick Close ]
                    [ icon "2.2" [ Svg.path [ SA.d "M6 6l12 12M18 6L6 18" ] [] ] ]
                ]
            ]
         , if model.settingsOpen then
            viewSettings lang model

           else
            text ""
         ]
            ++ (case model.voice of
                    Just v ->
                        [ div [ class "fw-voice" ] [ viewVoice lang v (if mobile then 170 else round (clampF 120 200 (size.h - 360))) ] ]

                    Nothing ->
                        [ div [ class "fw-scroll", id "freira-transcript", testid "freira-transcript" ]
                            ((if List.isEmpty turns then
                                [ div [ class "fw-empty", testid "freira-empty" ]
                                    [ Avatar.view { size = 76, state = "idle", level = 0, extraClass = "" }
                                    , div [ class "fw-hello" ] [ text (l lang "Oi! Eu sou o Freira." "Hi! I'm Freira.") ]
                                    , div [ class "fw-hello-sub" ] [ text (l lang "Pergunte sobre a energia, a casa, o sítio ou peça para eu ligar algo." "Ask about the energy, the house, the farm, or ask me to switch something.") ]
                                    , div [ class "fw-suggestions" ]
                                        (List.map (\sg -> button [ class "fw-suggestion", testid "freira-suggestion", onClick (SendText sg) ] [ text sg ]) (suggestions lang))
                                    ]
                                ]

                              else
                                []
                             )
                                ++ List.map (viewTurn s lang) turns
                            )
                        , form [ class "fw-input", preventDefaultOn "submit" (D.succeed ( Send, True )) ]
                            [ div [ class "fw-input-box" ]
                                [ textarea
                                    [ rows 1
                                    , id "freira-input"
                                    , testid "freira-input"
                                    , value model.text
                                    , placeholder (l lang "Mensagem para o Freira…" "Message Freira…")
                                    , onInput Input
                                    , preventDefaultOn "keydown"
                                        (D.map3 (\k shift composing -> ( k, shift, composing ))
                                            (D.field "key" D.string)
                                            (D.oneOf [ D.field "shiftKey" D.bool, D.succeed False ])
                                            (D.oneOf [ D.field "isComposing" D.bool, D.succeed False ])
                                            |> D.andThen
                                                (\( k, shift, composing ) ->
                                                    if k == "Enter" && not shift && not composing then
                                                        D.succeed ( Send, True )

                                                    else
                                                        D.fail "type"
                                                )
                                        )
                                    ]
                                    []
                                , button [ type_ "button", class "fw-mic", testid "freira-voice-btn", title (l lang "Conversar por voz" "Voice mode"), attribute "aria-label" (l lang "Conversar por voz" "Voice mode"), onClick VoiceOpen ]
                                    [ Svg.svg [ SA.viewBox "0 0 24 24", SA.width "18", SA.height "18", SA.fill "none", SA.stroke "currentColor", SA.strokeWidth "2", SA.strokeLinecap "round" ]
                                        [ Svg.path [ SA.d "M12 3a3 3 0 0 0-3 3v6a3 3 0 0 0 6 0V6a3 3 0 0 0-3-3z" ] [], Svg.path [ SA.d "M19 11a7 7 0 0 1-14 0M12 18v3" ] [] ]
                                    ]
                                , button [ type_ "submit", class "fw-send", testid "freira-send", disabled (String.trim model.text == ""), attribute "aria-label" (l lang "Enviar" "Send") ] [ text "↑" ]
                                ]
                            ]
                        ]
               )
        )


viewTurn : Shared -> Lang -> Turn -> Html Msg
viewTurn s lang t =
    if t.role == "user" then
        div
            ([ class "fw-msg fw-msg-user", testid "freira-msg-user" ]
                ++ (if t.voice then
                        [ attribute "data-voice" "1" ]

                    else
                        []
                   )
            )
            [ div [ class "fw-bubble-text" ]
                [ text
                    ((if t.voice then
                        "🎙 "

                      else
                        ""
                     )
                        ++ t.text
                    )
                ]
            ]

    else
        div
            [ class "fw-msg fw-msg-freira"
            , testid "freira-msg"
            , attribute "data-tier" (t.tier |> Maybe.map String.fromInt |> Maybe.withDefault "")
            , attribute "data-tools" (String.join "," (List.map .tool t.tools))
            ]
            [ div [ class "fw-msg-body" ]
                [ if (t.status == "pending" || t.status == "thinking") && t.text == "" then
                    div [ class "fw-thinking", testid "freira-thinking" ]
                        [ span [ class "fw-dots" ] [ Html.i [] [], Html.i [] [], Html.i [] [] ]
                        , text (Maybe.withDefault (l lang "pensando…" "thinking…") t.thinking)
                        ]

                  else
                    div
                        [ class
                            ("fw-answer"
                                ++ (if t.status == "error" then
                                        " is-error"

                                    else
                                        ""
                                   )
                            )
                        , testid "freira-answer"
                        ]
                        [ Markdown.view t.text
                        , if t.status == "streaming" then
                            span [ class "fw-caret" ] []

                          else
                            text ""
                        ]
                , actionCards s t
                , case t.confirm of
                    Just c ->
                        div [ class ("nun-confirm nun-confirm-" ++ c.state), testid "freira-confirm" ]
                            [ div [] [ text (l lang "Confirmar" "Confirm" ++ ": "), strong [] [ text c.summary ], text "?" ]
                            , if c.state == "pending" then
                                div [ class "nun-confirm-row" ]
                                    [ button [ class "nun-btn nun-btn-primary", testid "freira-confirm-yes", onClick (ConfirmCard t.id True) ] [ text (l lang "Confirmar" "Confirm") ]
                                    , button [ class "nun-btn", testid "freira-confirm-no", onClick (ConfirmCard t.id False) ] [ text (l lang "Cancelar" "Cancel") ]
                                    ]

                              else
                                div [ class "nun-sub" ]
                                    [ text
                                        (if c.state == "sent" then
                                            l lang "Confirmado" "Confirmed"

                                         else
                                            l lang "Cancelado" "Cancelled"
                                        )
                                    ]
                            ]

                    Nothing ->
                        text ""
                , case ( t.status, t.tier ) of
                    ( "done", Just tier ) ->
                        div [ class ("fw-badge fw-badge-t" ++ String.fromInt tier), testid "freira-badge" ] [ text (Chat.badgeText t (lang == Pt)) ]

                    _ ->
                        text ""
                ]
            ]


{-| Device cards for what a turn touched: the command's device, or the device asked about.
-}
actionCards : Shared -> Turn -> Html Msg
actionCards s t =
    let
        devOf tool =
            if tool.tool == "device_command" || tool.tool == "get_state" then
                D.decodeValue (D.field "device" (D.map2 Tuple.pair (D.field "id" D.string) (D.oneOf [ D.field "name" D.string, D.succeed "" ]))) tool.result |> Result.toMaybe

            else
                Nothing

        ids =
            List.foldl
                (\tool acc ->
                    case devOf tool of
                        Just ( i, n ) ->
                            if List.any (\( x, _ ) -> x == i) acc then
                                acc

                            else
                                acc ++ [ ( i, n ) ]

                        Nothing ->
                            acc
                )
                []
                t.tools

        snapshots =
            List.filterMap
                (\tool ->
                    if tool.tool == "cameras" && str "op" tool.result == Just "snapshot" then
                        D.decodeValue (D.field "device" (D.map2 Tuple.pair (D.field "id" D.string) (D.oneOf [ D.field "name" D.string, D.succeed "" ]))) tool.result |> Result.toMaybe

                    else
                        Nothing
                )
                t.tools
    in
    if List.isEmpty ids && List.isEmpty snapshots then
        text ""

    else
        div [ class "nun-cards" ]
            (List.map
                (\( i, name ) ->
                    let
                        dev =
                            s.devices |> List.filter (\d -> d.id == i) |> List.head

                        state =
                            case Dict.get i s.readings |> Maybe.andThen (Dict.get "switch_state") of
                                Just r ->
                                    if r.value > 0 then
                                        "ON"

                                    else
                                        "OFF"

                                Nothing ->
                                    ""
                    in
                    div [ class "nun-card", testid ("nun-action-" ++ i) ]
                        [ div [ class "nun-card-head" ]
                            [ span [ class "nun-card-name" ] [ text (dev |> Maybe.map .name |> Maybe.withDefault name) ]
                            , if state == "" then
                                text ""

                              else
                                span [ class "nun-sub" ] [ text state ]
                            ]
                        ]
                )
                ids
                ++ List.map
                    (\( i, name ) ->
                        div [ class "nun-card", testid ("nun-snapshot-" ++ i) ]
                            [ div [ class "nun-card-name" ] [ text name ]
                            , img [ class "nun-snapshot", Html.Attributes.src ("/api/cameras/" ++ i ++ "/snapshot"), Html.Attributes.alt name ] []
                            ]
                    )
                    snapshots
            )


viewSettings : Lang -> Model -> Html Msg
viewSettings lang model =
    let
        speech =
            speechLang model

        whisper =
            if Dict.get "freira-whisper" model.store == Just "base" then
                "base"

            else
                "small"

        voiceChoice =
            Dict.get "freira-voice" model.store |> Maybe.withDefault "natural"

        opt v label cur =
            option [ value v, selected (v == cur) ] [ text label ]
    in
    div [ class "fw-settings", testid "freira-settings" ]
        [ label [ class "fw-setting" ]
            [ span [] [ text (l lang "Idioma" "Language") ]
            , select [ testid "freira-lang-select", value speech, on "change" (D.map (SetStore "freira-lang") (D.at [ "target", "value" ] D.string)) ]
                [ opt "auto" (l lang "Automático" "Automatic") speech
                , opt "pt" "Português" speech
                , opt "en" "English" speech
                ]
            ]
        , label [ class "fw-setting" ]
            [ span [] [ text (l lang "Reconhecimento de voz" "Speech recognition") ]
            , select [ testid "freira-whisper", value whisper, on "change" (D.map (SetStore "freira-whisper") (D.at [ "target", "value" ] D.string)) ]
                [ opt "small" (l lang "Whisper small (melhor em português)" "Whisper small (better Portuguese)") whisper
                , opt "base" (l lang "Whisper base (mais leve)" "Whisper base (lighter)") whisper
                ]
            ]
        , label [ class "fw-setting" ]
            [ span [] [ text (l lang "Voz" "Voice") ]
            , select [ testid "freira-voice-select", value voiceChoice, on "change" (D.map (SetStore "freira-voice") (D.at [ "target", "value" ] D.string)) ]
                [ opt "natural" "Natural (Kokoro, offline)" voiceChoice
                , opt "piper" (l lang "Leve (Piper, offline)" "Light (Piper, offline)") voiceChoice
                , opt "system" (l lang "Voz do sistema" "System voice") voiceChoice
                ]
            ]
        , button [ type_ "button", class "nun-btn fw-record-btn", testid "freira-record-voice", onClick OpenRecorder ]
            [ text ("🎙 " ++ l lang "Gravar minha voz (para clonar)" "Record my voice (to clone it)") ]
        , div [ class "fw-setting", testid "freira-brain" ]
            [ span [] [ text (l lang "Cérebro local" "Local brain") ]
            , span [ class "nun-sub", testid "freira-brain-unsupported" ] [ text (l lang "Este navegador não tem WebGPU." "This browser doesn't support WebGPU.") ]
            ]
        ]


phaseStatus : Lang -> Phase -> String
phaseStatus lang p =
    case p of
        Off ->
            l lang "Preparando…" "Getting ready…"

        Listening ->
            l lang "Pode falar, estou ouvindo" "Go ahead, I'm listening"

        Hearing ->
            l lang "Ouvindo…" "Listening…"

        Transcribing ->
            l lang "Entendendo…" "Understanding…"

        Thinking ->
            l lang "Pensando…" "Thinking…"

        Speaking ->
            l lang "Falando — fale para interromper" "Speaking — talk to interrupt"

        Paused ->
            l lang "Pausado" "Paused"


{-| The voice-mode body of the floating window.
-}
viewVoice : Lang -> Voice -> Int -> Html Msg
viewVoice lang v avatarSize =
    let
        phase =
            v.machine.phase

        name =
            Machine.phaseName phase

        avatar =
            if v.loading /= Nothing && phase == Off then
                "idle"

            else
                phaseAvatar phase
    in
    div [ class ("fv fv-" ++ name), testid "freira-voice-overlay", attribute "data-phase" name, attribute "role" "region", attribute "aria-label" (l lang "Conversa por voz com o Freira" "Voice conversation with Freira") ]
        [ div [ class "fv-center" ]
            [ Avatar.view { size = avatarSize, state = avatar, level = 0, extraClass = "" }
            , div [ class "fv-status", testid "freira-voice-status", attribute "data-phase" name ] [ text (phaseStatus lang phase) ]
            , case v.loading of
                Just t ->
                    div [ class "fv-loading", testid "freira-voice-loading" ] [ text t ]

                Nothing ->
                    text ""
            , if v.heard /= "" then
                div [ class "fv-heard", testid "freira-voice-heard" ] [ text ("“" ++ v.heard ++ "”") ]

              else
                text ""
            , if v.caption /= "" && phase == Speaking then
                div [ class "fv-caption", testid "freira-voice-caption" ] [ text (Speech.plainText v.caption) ]

              else
                text ""
            , case v.confirm of
                Just summary ->
                    div [ class "fv-confirm", testid "freira-voice-confirm" ]
                        [ div [] [ text (l lang "Diga “sim” ou “não”" "Say “yes” or “no”" ++ " — " ++ summary) ]
                        , div [ class "fv-confirm-row" ]
                            [ button [ class "nun-btn nun-btn-primary", testid "freira-voice-confirm-yes", onClick (VoiceConfirm True) ] [ text (l lang "Sim" "Yes") ]
                            , button [ class "nun-btn", testid "freira-voice-confirm-no", onClick (VoiceConfirm False) ] [ text (l lang "Não" "No") ]
                            ]
                        ]

                Nothing ->
                    text ""
            , case v.error of
                Just e ->
                    div [ class "fv-error", testid "freira-voice-error" ] (linkify e)

                Nothing ->
                    text ""
            ]
        , div [ class "fv-controls" ]
            [ if phase == Paused then
                button [ class "fv-btn", testid "freira-voice-pause", onClick VoiceResume ] [ text ("▶ " ++ l lang "Continuar" "Resume") ]

              else
                button [ class "fv-btn", testid "freira-voice-pause", onClick VoicePause ] [ text ("⏸ " ++ l lang "Pausar" "Pause") ]
            , button [ class "fv-btn fv-btn-end", testid "freira-voice-end", onClick VoiceEnd ] [ text (l lang "Encerrar voz" "End voice") ]
            ]
        , div [ class "fv-foot" ]
            [ text
                (l lang "Voz" "Voice"
                    ++ ": "
                    ++ (if v.tts == "speech" then
                            l lang "voz do sistema" "system voice"

                        else
                            v.tts
                       )
                    ++ " · STT: "
                    ++ v.stt
                )
            ]
        ]


{-| Error text with addresses turned into links (the secure NunSolar address, the home CA page).
-}
linkify : String -> List (Html msg)
linkify message =
    let
        urlRe =
            Regex.fromString "https?://[^\\s)]+" |> Maybe.withDefault Regex.never

        matches =
            Regex.find urlRe message

        step m ( last, out ) =
            let
                before =
                    String.slice last m.index message

                isSecure =
                    String.startsWith "https:" m.match
            in
            ( m.index + String.length m.match
            , out
                ++ [ text before
                   , a
                        ([ href m.match
                         , rel "noreferrer"
                         , testid
                            (if isSecure then
                                "freira-voice-secure-link"

                             else
                                "freira-voice-ca-link"
                            )
                         , style "color" "inherit"
                         , style "text-decoration" "underline"
                         ]
                            ++ (if isSecure then
                                    []

                                else
                                    [ target "_blank" ]
                               )
                        )
                        [ text m.match ]
                   ]
            )

        ( end, nodes ) =
            List.foldl step ( 0, [] ) matches
    in
    nodes ++ [ text (String.dropLeft end message) ]
