module Pages.TvCast.Photo exposing (Model, Msg, init, subscriptions, update, view)

{-| The house photo: what is set now, and choose / change / remove (React
TvPhotoSetting). One photo, shown behind the TV dashboard and behind the
Energy Flow home page. Used on the TV page (beside the live preview) and in
Settings → TV Dashboard (`thumbnail = True`).

Choosing a file: the browser shrinks it to TV size and re-encodes it as JPEG
before it is uploaded (js/islands/cast.js, "cast.photo.upload").

    init "settings" → ( model, cmd )
    update shared msg model → ( model, cmd, changed ) -- changed: replaced or removed

-}

import Html exposing (Html, b, button, div, img, input, label, span, text)
import Html.Attributes exposing (accept, alt, attribute, class, disabled, hidden, src, type_)
import Html.Events exposing (on, onClick)
import Http
import Json.Decode as D
import Json.Encode as E
import Pages.TvCast.Cast as Cast
import Ports
import Shared exposing (Shared, testid)


type alias Model =
    { instance : String

    -- Nothing = not known yet.
    , background : Maybe (Maybe String)
    , saving : Bool
    , notice : Maybe Cast.Notice
    }


type Msg
    = Loaded (Result Http.Error (Maybe String))
    | Chosen D.Value
    | Remove
    | Removed (Result Http.Error (Maybe String))
    | FromJs D.Value


backgroundDecoder : D.Decoder (Maybe String)
backgroundDecoder =
    D.oneOf [ D.field "background" (D.nullable D.string), D.succeed Nothing ]


init : String -> ( Model, Cmd Msg )
init instance =
    ( { instance = instance, background = Nothing, saving = False, notice = Nothing }
    , Http.get { url = "/api/cast/background", expect = Http.expectJson Loaded backgroundDecoder }
    )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, Bool )
update s msg model =
    case msg of
        Loaded (Ok bg) ->
            ( { model | background = Just bg }, Cmd.none, False )

        -- Not being able to ask is not worth an alarm here: choosing a photo reports its own errors.
        Loaded (Err _) ->
            ( { model | background = Just Nothing }, Cmd.none, False )

        Chosen target ->
            ( model
            , Ports.js (E.object [ ( "kind", E.string "cast.photo.upload" ), ( "id", E.string model.instance ), ( "input", target ) ])
            , False
            )

        Remove ->
            ( { model | saving = True, notice = Nothing }
            , Http.request
                { method = "DELETE"
                , headers = []
                , url = "/api/cast/background"
                , body = Http.emptyBody
                , expect = Http.expectJson Removed backgroundDecoder
                , timeout = Just 30000
                , tracker = Nothing
                }
            , False
            )

        Removed (Ok bg) ->
            ( { model | saving = False, background = Just bg, notice = Just { tone = "ok", text = Shared.t s "tvcast.photo.removed" } }, Cmd.none, True )

        Removed (Err e) ->
            ( { model | saving = False, notice = Just { tone = "error", text = Cast.errorText e } }, Cmd.none, False )

        FromJs v ->
            let
                field name dec =
                    D.decodeValue (D.field name dec) v |> Result.toMaybe

                kind =
                    field "kind" D.string |> Maybe.withDefault ""
            in
            if field "id" D.string /= Just model.instance then
                ( model, Cmd.none, False )

            else
                case kind of
                    "cast.photo.saving" ->
                        ( { model | saving = True, notice = Nothing }, Cmd.none, False )

                    "cast.photo.bad" ->
                        ( { model | saving = False, notice = Just { tone = "error", text = Shared.t s "tvcast.photo.bad" } }, Cmd.none, False )

                    "cast.photo.error" ->
                        ( { model | saving = False, notice = Just { tone = "error", text = field "error" D.string |> Maybe.withDefault "Error" } }, Cmd.none, False )

                    "cast.photo.done" ->
                        ( { model
                            | saving = False
                            , background = Just (field "background" (D.nullable D.string) |> Maybe.withDefault Nothing)
                            , notice = Just { tone = "ok", text = Shared.t s "tvcast.photo.saved" }
                          }
                        , Cmd.none
                        , True
                        )

                    _ ->
                        ( model, Cmd.none, False )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Ports.fromJs FromJs


view : Shared -> { thumbnail : Bool } -> Model -> Html Msg
view s opts model =
    let
        bg =
            model.background |> Maybe.withDefault Nothing

        busy =
            model.saving || model.background == Nothing

        t =
            Shared.t s
    in
    div [ class "tvc-photo-setting" ]
        [ div
            [ class "tvc-photo"
            , testid "tv-cast-photo"
            , attribute "data-has-photo"
                (if bg /= Nothing then
                    "true"

                 else
                    "false"
                )
            ]
            ((if opts.thumbnail then
                [ div [ class "tvc-photo-thumb", testid "tv-cast-photo-thumb" ]
                    [ case bg of
                        Just url ->
                            img [ src url, alt (t "tvcast.photo.title") ] []

                        Nothing ->
                            span [] [ text (t "tvcast.photo.none") ]
                    ]
                ]

              else
                []
             )
                ++ [ div [ class "tvc-photo-text" ]
                        [ b [] [ text (t "tvcast.photo.title") ]
                        , span [ class "tvc-hint" ] [ text (t "tvcast.photo.hint") ]
                        ]

                   -- A label around a hidden file input: the whole button opens the file picker.
                   , label
                        [ class
                            ("dm-btn dm-btn-sm"
                                ++ (if busy then
                                        " is-disabled"

                                    else
                                        ""
                                   )
                            )
                        , testid "tv-cast-photo-choose"
                        ]
                        [ text
                            (if model.saving then
                                t "tvcast.photo.saving"

                             else if bg /= Nothing then
                                t "tvcast.photo.change"

                             else
                                t "tvcast.photo.choose"
                            )
                        , input
                            [ type_ "file"
                            , accept "image/*"
                            , hidden True
                            , testid "tv-cast-photo-input"
                            , disabled busy
                            , on "change" (D.map Chosen (D.field "target" D.value))
                            ]
                            []
                        ]
                   ]
                ++ (if bg /= Nothing then
                        [ button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-danger", testid "tv-cast-photo-remove", disabled busy, onClick Remove ]
                            [ text (t "tvcast.photo.remove") ]
                        ]

                    else
                        []
                   )
            )
        , case model.notice of
            Just n ->
                div
                    [ class
                        (if n.tone == "ok" then
                            "dm-test-result dm-test-ok tvc-photo-notice"

                         else
                            "dm-error tvc-photo-notice"
                        )
                    , testid "tv-cast-photo-notice"
                    , attribute "data-tone" n.tone
                    ]
                    [ text n.text ]

            Nothing ->
                text ""
        ]
