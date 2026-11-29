module Pages.Settings.TvPhoto exposing (Model, Msg, init, update, view)

{-| The house photo behind the TV dashboard and the Energy Flow home page:
what is set now, and choose / change / remove (saved on the server at once).
-}

import Api
import File exposing (File)
import Html exposing (Html, b, button, div, img, input, label, span, text)
import Html.Attributes as A exposing (class, type_)
import Html.Events exposing (on, onClick)
import Http
import Json.Decode as D
import Shared exposing (Shared, testid)


type alias Model =
    { background : Maybe (Maybe String) -- Nothing = not known yet
    , saving : Bool
    , notice : Maybe ( Bool, String )
    }


type Msg
    = Loaded (Result Http.Error (Maybe String))
    | Choose (Maybe File)
    | Remove
    | Saved String (Result Http.Error (Maybe String))


backgroundDecoder : D.Decoder (Maybe String)
backgroundDecoder =
    D.oneOf [ D.field "background" (D.nullable D.string), D.succeed Nothing ]


init : ( Model, Cmd Msg )
init =
    ( { background = Nothing, saving = False, notice = Nothing }
    , Api.getJson "/api/cast/background" backgroundDecoder Loaded
    )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg )
update shared msg model =
    case msg of
        Loaded (Ok bg) ->
            ( { model | background = Just bg }, Cmd.none )

        Loaded (Err _) ->
            ( { model | background = Just Nothing }, Cmd.none )

        Choose Nothing ->
            ( model, Cmd.none )

        Choose (Just file) ->
            if not (String.startsWith "image/" (File.mime file)) then
                ( { model | notice = Just ( False, Shared.t shared "tvcast.photo.bad" ) }, Cmd.none )

            else
                ( { model | saving = True, notice = Nothing }
                , Http.request
                    { method = "PUT"
                    , headers = []
                    , url = "/api/cast/background"
                    , body = Http.fileBody file
                    , expect = expect (Saved "tvcast.photo.saved")
                    , timeout = Nothing
                    , tracker = Nothing
                    }
                )

        Remove ->
            ( { model | saving = True, notice = Nothing }
            , Api.request "DELETE" "/api/cast/background" Http.emptyBody backgroundDecoder (Saved "tvcast.photo.removed")
            )

        Saved key (Ok bg) ->
            ( { model | saving = False, background = Just bg, notice = Just ( True, Shared.t shared key ) }, Cmd.none )

        Saved _ (Err e) ->
            ( { model | saving = False, notice = Just ( False, Api.errorMessage e ) }, Cmd.none )


expect : (Result Http.Error (Maybe String) -> msg) -> Http.Expect msg
expect toMsg =
    Http.expectStringResponse toMsg
        (\resp ->
            case resp of
                Http.GoodStatus_ _ body ->
                    D.decodeString backgroundDecoder body |> Result.mapError (D.errorToString >> Http.BadBody)

                Http.BadStatus_ meta body ->
                    case D.decodeString (D.field "error" D.string) body of
                        Ok m ->
                            Err (Http.BadBody m)

                        Err _ ->
                            Err (Http.BadStatus meta.statusCode)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError

                Http.BadUrl_ u ->
                    Err (Http.BadUrl u)
        )


view : Shared -> Model -> Html Msg
view shared model =
    let
        t =
            Shared.t shared

        bg =
            model.background |> Maybe.andThen identity

        busy =
            model.saving || model.background == Nothing
    in
    div [ class "tvc-photo-setting" ]
        [ div
            [ class "tvc-photo"
            , testid "tv-cast-photo"
            , A.attribute "data-has-photo"
                (if bg /= Nothing then
                    "true"

                 else
                    "false"
                )
            ]
            ([ div [ class "tvc-photo-thumb", testid "tv-cast-photo-thumb" ]
                [ case bg of
                    Just src ->
                        img [ A.src src, A.alt (t "tvcast.photo.title") ] []

                    Nothing ->
                        span [] [ text (t "tvcast.photo.none") ]
                ]
             , div [ class "tvc-photo-text" ]
                [ b [] [ text (t "tvcast.photo.title") ]
                , span [ class "tvc-hint" ] [ text (t "tvcast.photo.hint") ]
                ]
             , label
                [ class
                    ("dm-btn dm-btn-sm"
                        ++ (if busy then
                                " is-disabled"

                            else
                                " "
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
                    , A.accept "image/*"
                    , A.hidden True
                    , testid "tv-cast-photo-input"
                    , A.disabled busy
                    , on "change" (D.at [ "target", "files" ] (D.list File.decoder) |> D.map (Choose << List.head))
                    ]
                    []
                ]
             ]
                ++ (if bg /= Nothing then
                        [ button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-danger", testid "tv-cast-photo-remove", A.disabled busy, onClick Remove ] [ text (t "tvcast.photo.remove") ] ]

                    else
                        []
                   )
            )
        , case model.notice of
            Just ( ok, msg ) ->
                div
                    [ class
                        (if ok then
                            "dm-test-result dm-test-ok tvc-photo-notice"

                         else
                            "dm-error tvc-photo-notice"
                        )
                    , testid "tv-cast-photo-notice"
                    , A.attribute "data-tone"
                        (if ok then
                            "ok"

                         else
                            "error"
                        )
                    ]
                    [ text msg ]

            Nothing ->
                text ""
        ]
