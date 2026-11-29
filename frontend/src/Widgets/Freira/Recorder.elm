module Widgets.Freira.Recorder exposing (Model, Msg, init, subscriptions, update, view)

{-| Record the user's voice so Freira can speak with it (React
freira/voice/VoiceSampleRecorder.tsx). Shows each prompt, records it from the
microphone as 16-bit mono 22050 Hz WAV (js/islands/freira.js: no echo
cancellation / noise suppression / AGC, silence trimmed), lets him listen and
re-record, and uploads each take to POST /api/assistant/voice-samples/:id.
Keyboard: Space = record/stop, ← → = previous/next.
-}

import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, button, div, p, span, strong, text)
import Html.Attributes exposing (attribute, disabled, style, title, type_)
import Html.Events exposing (onClick)
import Http
import Json.Decode as D
import Json.Encode as E
import Ports
import Widgets.Freira.Prompts as Prompts exposing (Prompt)


type alias Sample =
    { id : String, lang : String, text : String, seconds : Float }


type Phase
    = Idle
    | Recording
    | Uploading


type alias Model =
    { speaker : String
    , filter : String
    , index : Int
    , stored : Dict String Sample
    , phase : Phase
    , level : Float
    , error : Maybe String
    , warning : Maybe String
    }


type Msg
    = Listed (Result Http.Error (List Sample))
    | Tab String
    | Go Int
    | Record
    | Stop
    | Play String
    | Download
    | FromJs D.Value
    | Key String


sampleDecoder : D.Decoder Sample
sampleDecoder =
    D.map4 Sample
        (D.field "id" D.string)
        (D.oneOf [ D.field "lang" D.string, D.succeed "pt" ])
        (D.oneOf [ D.field "text" D.string, D.succeed "" ])
        (D.oneOf [ D.field "seconds" D.float, D.succeed 0 ])


init : ( Model, Cmd Msg )
init =
    let
        speaker =
            "mateus"
    in
    ( { speaker = speaker, filter = "pt", index = 0, stored = Dict.empty, phase = Idle, level = 0, error = Nothing, warning = Nothing }
    , Http.get
        { url = "/api/assistant/voice-samples?speaker=" ++ speaker
        , expect = Http.expectJson Listed (D.oneOf [ D.field "samples" (D.list sampleDecoder), D.succeed [] ])
        }
    )


prompts : Model -> List Prompt
prompts model =
    List.filter (\pr -> pr.lang == model.filter) Prompts.all


current : Model -> Maybe Prompt
current model =
    let
        ps =
            prompts model
    in
    ps |> List.drop (min model.index (List.length ps - 1)) |> List.head


{-| Start at the first prompt not recorded yet.
-}
firstOpen : Model -> Int
firstOpen model =
    prompts model
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, pr ) -> not (Dict.member pr.id model.stored))
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault 0


js : String -> List ( String, E.Value ) -> Cmd msg
js kind fields =
    Ports.js (E.object (( "kind", E.string kind ) :: fields))


l : String -> String -> String -> String
l lang pt en =
    if lang == "pt" then
        pt

    else
        en


update : String -> Msg -> Model -> ( Model, Cmd Msg )
update lang msg model =
    case msg of
        Listed (Ok samples) ->
            let
                m =
                    { model | stored = Dict.fromList (List.map (\s -> ( s.id, s )) samples) }
            in
            ( { m | index = firstOpen m }, Cmd.none )

        Listed (Err e) ->
            ( { model | error = Just (l lang "Não consegui listar as gravações (" "Could not list the recordings (" ++ httpText e ++ ").") }, Cmd.none )

        Tab f ->
            let
                m =
                    { model | filter = f }
            in
            ( { m | index = firstOpen m }, Cmd.none )

        Go i ->
            ( { model | index = clamp 0 (List.length (prompts model) - 1) i }, Cmd.none )

        Record ->
            if model.phase /= Idle || current model == Nothing then
                ( model, Cmd.none )

            else
                ( { model | error = Nothing, warning = Nothing }, js "freira.rec.start" [ ( "lang", E.string lang ) ] )

        Stop ->
            case current model of
                Just pr ->
                    if model.phase == Recording then
                        ( model
                        , js "freira.rec.stop"
                            [ ( "speaker", E.string model.speaker ), ( "id", E.string pr.id ), ( "lang", E.string pr.lang ), ( "text", E.string pr.text ) ]
                        )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        Play id ->
            ( model, js "freira.rec.play" [ ( "speaker", E.string model.speaker ), ( "id", E.string id ) ] )

        Download ->
            ( model, js "freira.rec.download" [ ( "speaker", E.string model.speaker ) ] )

        Key k ->
            if k == " " then
                if model.phase == Recording then
                    update lang Stop model

                else if model.phase == Idle then
                    update lang Record model

                else
                    ( model, Cmd.none )

            else if k == "ArrowRight" && model.phase == Idle then
                update lang (Go (model.index + 1)) model

            else if k == "ArrowLeft" && model.phase == Idle then
                update lang (Go (model.index - 1)) model

            else
                ( model, Cmd.none )

        FromJs v ->
            let
                field name dec =
                    D.decodeValue (D.field name dec) v |> Result.toMaybe
            in
            case field "kind" D.string |> Maybe.withDefault "" of
                "freira.rec.started" ->
                    ( { model | phase = Recording }, Cmd.none )

                "freira.rec.level" ->
                    ( { model | level = field "level" D.float |> Maybe.withDefault 0 }, Cmd.none )

                "freira.rec.uploading" ->
                    ( { model | phase = Uploading, level = 0, warning = warningText lang (field "warning" D.string) }, Cmd.none )

                "freira.rec.silent" ->
                    ( { model | phase = Idle, level = 0, warning = warningText lang (Just "silent") }, Cmd.none )

                "freira.rec.saved" ->
                    case field "sample" sampleDecoder of
                        Just s ->
                            let
                                advance =
                                    field "advance" D.bool |> Maybe.withDefault False
                            in
                            ( { model
                                | phase = Idle
                                , stored = Dict.insert s.id s model.stored
                                , index =
                                    if advance then
                                        min (List.length (prompts model) - 1) (model.index + 1)

                                    else
                                        model.index
                              }
                            , Cmd.none
                            )

                        Nothing ->
                            ( { model | phase = Idle }, Cmd.none )

                "freira.rec.error" ->
                    ( { model | phase = Idle, level = 0, error = field "message" D.string }, Cmd.none )

                _ ->
                    ( model, Cmd.none )


warningText : String -> Maybe String -> Maybe String
warningText lang code =
    case code of
        Just "silent" ->
            Just (l lang "Não ouvi nada — grave de novo." "I heard nothing — record again.")

        Just "clipped" ->
            Just (l lang "Saturou (alto demais): afaste um pouco o microfone e grave de novo." "Clipped (too loud): move back a little and record again.")

        Just "quiet" ->
            Just (l lang "Ficou baixo: fale um pouco mais perto do microfone." "Too quiet: speak a little closer to the mic.")

        _ ->
            Nothing


httpText : Http.Error -> String
httpText e =
    case e of
        Http.BadStatus s ->
            "HTTP " ++ String.fromInt s

        Http.BadBody b ->
            b

        Http.Timeout ->
            "timeout"

        Http.NetworkError ->
            "network error"

        Http.BadUrl u ->
            u


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Ports.fromJs FromJs
        , Browser.Events.onKeyDown
            (D.map2 Tuple.pair (D.field "key" D.string) (D.oneOf [ D.at [ "target", "tagName" ] D.string, D.succeed "" ])
                |> D.andThen
                    (\( k, tag ) ->
                        if List.member tag [ "INPUT", "TEXTAREA", "SELECT", "BUTTON" ] || not (List.member k [ " ", "ArrowLeft", "ArrowRight" ]) then
                            D.fail "ignored"

                        else
                            D.succeed (Key k)
                    )
            )
        ]


fmtSeconds : Float -> String
fmtSeconds s =
    String.fromInt (floor (s / 60)) ++ ":" ++ String.padLeft 2 '0' (String.fromInt (round (s - toFloat (60 * floor (s / 60)))))


css : List ( String, String ) -> List (Html.Attribute msg)
css =
    List.map (\( k, v ) -> style k v)


ghost : List (Html.Attribute msg)
ghost =
    css [ ( "padding", "8px 12px" ), ( "border-radius", "10px" ), ( "border", "1px solid rgba(127,127,127,.35)" ), ( "background", "transparent" ), ( "color", "inherit" ), ( "cursor", "pointer" ) ]


view : String -> { onClose : msg } -> (Msg -> msg) -> Model -> Html msg
view lang cfg toMsg model =
    let
        ps =
            prompts model

        prompt =
            current model

        totalsFor f =
            let
                list =
                    Dict.values model.stored |> List.filter (\s -> s.lang == f)
            in
            ( List.length list, List.sum (List.map .seconds list) )

        ( curN, curS ) =
            totalsFor model.filter

        idle =
            model.phase == Idle

        done =
            prompt |> Maybe.andThen (\pr -> Dict.get pr.id model.stored)
    in
    div ([ attribute "data-testid" "voice-recorder" ] ++ css [ ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "10px" ), ( "padding", "16px" ), ( "max-width", "640px" ), ( "color", "inherit" ), ( "font", "inherit" ) ])
        [ div (css [ ( "display", "flex" ), ( "align-items", "center" ), ( "gap", "8px" ), ( "font-size", "16px" ) ])
            [ strong [] [ text (l lang "Gravar minha voz" "Record my voice") ]
            , span [ style "flex" "1" ] []
            , button (type_ "button" :: onClick cfg.onClose :: attribute "aria-label" (l lang "Fechar" "Close") :: ghost) [ text "✕" ]
            ]
        , p (css [ ( "margin", "0" ), ( "font-size", "13px" ), ( "opacity", "0.75" ), ( "line-height", "1.4" ) ])
            [ text (l lang "Ambiente silencioso, sempre o mesmo microfone a um palmo da boca, voz natural como numa conversa. Quanto mais frases, melhor: 20 minutos já dão uma voz reconhecível; 1 hora fica bem melhor." "Quiet room, same microphone about a hand-span from your mouth, natural conversational voice. More is better: 20 minutes gives a recognisable voice; an hour is much better.") ]
        , div (attribute "role" "tablist" :: css [ ( "display", "flex" ), ( "gap", "6px" ) ])
            (List.map
                (\f ->
                    let
                        ( n, _ ) =
                            totalsFor f

                        on =
                            model.filter == f
                    in
                    button
                        ([ type_ "button"
                         , attribute "role" "tab"
                         , attribute "aria-selected"
                            (if on then
                                "true"

                             else
                                "false"
                            )
                         , attribute "data-testid" ("voice-recorder-tab-" ++ f)
                         , disabled (not idle)
                         , onClick (toMsg (Tab f))
                         ]
                            ++ css
                                ([ ( "flex", "1" ), ( "padding", "6px 10px" ), ( "border-radius", "8px" ), ( "border", "1px solid rgba(127,127,127,.35)" ), ( "background", "transparent" ), ( "color", "inherit" ), ( "cursor", "pointer" ) ]
                                    ++ (if on then
                                            [ ( "background", "rgba(62,99,221,.18)" ), ( "border-color", "#3e63dd" ) ]

                                        else
                                            []
                                       )
                                )
                        )
                        [ text
                            ((if f == "pt" then
                                "Português"

                              else
                                "English"
                             )
                                ++ " · "
                                ++ String.fromInt n
                                ++ "/"
                                ++ String.fromInt (List.length (List.filter (\pr -> pr.lang == f) Prompts.all))
                            )
                        ]
                )
                [ "pt", "en" ]
            )
        , div (attribute "data-testid" "voice-recorder-progress" :: css [ ( "font-size", "13px" ), ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "4px" ) ])
            [ text
                (l lang
                    (String.fromInt curN ++ " de " ++ String.fromInt (List.length ps) ++ " gravadas · " ++ fmtSeconds curS ++ " de áudio")
                    (String.fromInt curN ++ " of " ++ String.fromInt (List.length ps) ++ " recorded · " ++ fmtSeconds curS ++ " of audio")
                )
            , div (css [ ( "height", "6px" ), ( "border-radius", "3px" ), ( "background", "rgba(127,127,127,.2)" ), ( "overflow", "hidden" ) ])
                [ div (css [ ( "height", "100%" ), ( "background", "#30a46c" ), ( "width", String.fromFloat (toFloat curN / toFloat (max 1 (List.length ps)) * 100) ++ "%" ) ]) [] ]
            ]
        , case prompt of
            Just pr ->
                div (css [ ( "border", "1px solid rgba(127,127,127,.3)" ), ( "border-radius", "12px" ), ( "padding", "16px" ), ( "display", "flex" ), ( "flex-direction", "column" ), ( "gap", "10px" ) ])
                    [ div (css [ ( "font-size", "12px" ), ( "opacity", "0.6" ) ])
                        [ text
                            (pr.id
                                ++ (case done of
                                        Just d ->
                                            " · ✓ " ++ String.fromFloat (toFloat (round (d.seconds * 10)) / 10) ++ " s"

                                        Nothing ->
                                            " "
                                   )
                            )
                        ]
                    , div (attribute "data-testid" "voice-recorder-prompt" :: css [ ( "font-size", "22px" ), ( "line-height", "1.35" ), ( "min-height", "60px" ) ]) [ text pr.text ]
                    , div (css [ ( "height", "8px" ), ( "border-radius", "4px" ), ( "background", "rgba(127,127,127,.2)" ), ( "overflow", "hidden" ) ])
                        [ div
                            (css
                                [ ( "height", "100%" )
                                , ( "transition", "width 60ms linear" )
                                , ( "width", String.fromFloat (min 100 (model.level * 100)) ++ "%" )
                                , ( "background"
                                  , if model.level > 0.98 then
                                        "#e5484d"

                                    else
                                        "#30a46c"
                                  )
                                ]
                            )
                            []
                        ]
                    , div (css [ ( "display", "flex" ), ( "gap", "8px" ), ( "align-items", "center" ) ])
                        [ button (type_ "button" :: disabled (not idle || model.index == 0) :: onClick (toMsg (Go (model.index - 1))) :: attribute "aria-label" (l lang "Anterior" "Previous") :: ghost) [ text "←" ]
                        , if model.phase == Recording then
                            button (type_ "button" :: attribute "data-testid" "voice-recorder-stop" :: onClick (toMsg Stop) :: mainBtn "#e5484d") [ text ("■ " ++ l lang "Parar" "Stop") ]

                          else
                            button (type_ "button" :: attribute "data-testid" "voice-recorder-record" :: disabled (not idle) :: onClick (toMsg Record) :: mainBtn "#3e63dd")
                                [ text
                                    ("● "
                                        ++ (if model.phase == Uploading then
                                                l lang "Enviando…" "Uploading…"

                                            else if done /= Nothing then
                                                l lang "Gravar de novo" "Record again"

                                            else
                                                l lang "Gravar" "Record"
                                           )
                                    )
                                ]
                        , button (type_ "button" :: attribute "data-testid" "voice-recorder-play" :: disabled (done == Nothing || not idle) :: onClick (toMsg (Play pr.id)) :: ghost) [ text ("▶ " ++ l lang "Ouvir" "Play") ]
                        , button (type_ "button" :: disabled (not idle || model.index >= List.length ps - 1) :: onClick (toMsg (Go (model.index + 1))) :: attribute "aria-label" (l lang "Próxima" "Next") :: ghost) [ text "→" ]
                        ]
                    , div (css [ ( "font-size", "11px" ), ( "opacity", "0.55" ) ]) [ text (l lang "Espaço grava / para · ← → navegam" "Space records / stops · ← → navigate") ]
                    ]

            Nothing ->
                text ""
        , case model.warning of
            Just w ->
                div (attribute "data-testid" "voice-recorder-warning" :: css [ ( "font-size", "13px" ), ( "color", "#ad5700" ) ]) [ text w ]

            Nothing ->
                text ""
        , case model.error of
            Just e ->
                div (attribute "data-testid" "voice-recorder-error" :: css [ ( "font-size", "13px" ), ( "color", "#e5484d" ) ]) [ text e ]

            Nothing ->
                text ""
        , div (attribute "aria-label" (l lang "Frases" "Prompts") :: css [ ( "display", "flex" ), ( "flex-wrap", "wrap" ), ( "gap", "3px" ), ( "max-height", "120px" ), ( "overflow-y", "auto" ) ])
            (List.indexedMap
                (\i pr ->
                    button
                        ([ type_ "button"
                         , title pr.text
                         , attribute "data-testid" ("voice-recorder-dot-" ++ pr.id)
                         , disabled (not idle)
                         , onClick (toMsg (Go i))
                         ]
                            ++ css
                                [ ( "width", "12px" )
                                , ( "height", "12px" )
                                , ( "border-radius", "3px" )
                                , ( "border", "none" )
                                , ( "padding", "0" )
                                , ( "cursor", "pointer" )
                                , ( "background"
                                  , if Dict.member pr.id model.stored then
                                        "#30a46c"

                                    else
                                        "rgba(127,127,127,.25)"
                                  )
                                , ( "outline"
                                  , if i == model.index then
                                        "2px solid #3e63dd"

                                    else
                                        "none"
                                  )
                                ]
                        )
                        []
                )
                ps
            )
        , div (css [ ( "display", "flex" ), ( "gap", "8px" ), ( "align-items", "center" ) ])
            [ button (type_ "button" :: attribute "data-testid" "voice-recorder-download" :: disabled (Dict.isEmpty model.stored) :: onClick (toMsg Download) :: ghost)
                [ text ("⬇ " ++ l lang "Baixar dataset (.zip)" "Download dataset (.zip)") ]
            ]
        ]


mainBtn : String -> List (Html.Attribute msg)
mainBtn bg =
    css [ ( "flex", "1" ), ( "padding", "10px 14px" ), ( "border-radius", "10px" ), ( "border", "none" ), ( "background", bg ), ( "color", "#fff" ), ( "font-size", "15px" ), ( "cursor", "pointer" ) ]
