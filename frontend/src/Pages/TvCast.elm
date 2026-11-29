module Pages.TvCast exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| Sidebar → TV: put the TV dashboard (/tv) on a screen (React TvCastPage).

Two ways in. A Chromecast (or any Cast TV) is told to open it from here — the
server talks to the TV. A smart TV without Cast opens the address shown on
this page in its own browser. Sending is also one click away on every page
(Widgets.CastControl); this page is where the TVs are found, the address is
set and the photo is chosen.

-}

import Html exposing (Html, a, button, code, div, h1, h2, header, iframe, input, label, p, section, span, text)
import Html.Attributes exposing (attribute, class, disabled, for, href, id, placeholder, rel, spellcheck, src, tabindex, target, title, type_, value)
import Html.Events exposing (on, onClick, onInput)
import Html.Keyed as Keyed
import Http
import I18n
import Json.Decode as D
import Json.Encode as E
import Pages.TvCast.Cast as Cast exposing (Device, Overview)
import Pages.TvCast.Photo as Photo
import Shared exposing (Effect, Event, Shared, testid)


type alias Model =
    { cast : Cast.Model
    , baseInput : String
    , subnet : String
    , host : String
    , typedBase : Bool
    , typedSubnet : Bool
    , previewKey : Int
    , photo : Photo.Model
    }


type Msg
    = CastMsg Cast.Msg
    | PhotoMsg Photo.Msg
    | BaseInput String
    | SubnetInput String
    | HostInput String
    | SaveBase
    | BaseSaved (Result Http.Error Overview)
    | Scan
    | Scanned (Result Http.Error ( Int, Overview ))
    | Add
    | Added (Result Http.Error Overview)
    | Remove Device
    | Removed (Result Http.Error ())
    | Show Device Bool
    | Stop Device
    | CancelAsk


init : Shared -> ( Model, Cmd Msg )
init _ =
    let
        ( photo, photoCmd ) =
            Photo.init "tvcast"
    in
    ( { cast = Cast.init, baseInput = "", subnet = "", host = "", typedBase = False, typedSubnet = False, previewKey = 0, photo = photo }
    , Cmd.batch [ Cmd.map CastMsg Cast.refresh, Cmd.map PhotoMsg photoCmd ]
    )


{-| Inputs follow the server until the user types in them.
-}
applyOverview : Overview -> Model -> Model
applyOverview o model =
    { model
        | cast = Cast.apply o model.cast
        , baseInput =
            if model.typedBase then
                model.baseInput

            else
                o.baseUrl
        , subnet =
            if model.typedSubnet then
                model.subnet

            else
                case o.subnets of
                    first :: _ ->
                        first ++ ".0/24"

                    [] ->
                        ""
    }


send : String -> String -> E.Value -> D.Decoder a -> (Result Http.Error a -> Msg) -> Cmd Msg
send method url body decoder toMsg =
    Http.request
        { method = method
        , headers = []
        , url = url
        , body = Http.jsonBody body
        , expect =
            Http.expectStringResponse toMsg
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ b ->
                            D.decodeString decoder
                                (if String.isEmpty (String.trim b) then
                                    "null"

                                 else
                                    b
                                )
                                |> Result.mapError (D.errorToString >> Http.BadBody)

                        Http.BadStatus_ meta b ->
                            Err (D.decodeString (D.field "error" D.string) b |> Result.map Http.BadBody |> Result.withDefault (Http.BadStatus meta.statusCode))

                        Http.Timeout_ ->
                            Err Http.Timeout

                        Http.NetworkError_ ->
                            Err Http.NetworkError

                        Http.BadUrl_ u ->
                            Err (Http.BadUrl u)
                )
        , timeout = Just 120000
        , tracker = Nothing
        }


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update s msg model =
    case msg of
        CastMsg cm ->
            let
                ( c, cmd ) =
                    Cast.update s cm model.cast

                m =
                    { model | cast = c }
            in
            case c.data of
                Just o ->
                    if c.data /= model.cast.data then
                        ( applyOverview o m, Cmd.map CastMsg cmd, [] )

                    else
                        ( m, Cmd.map CastMsg cmd, [] )

                Nothing ->
                    ( m, Cmd.map CastMsg cmd, [] )

        PhotoMsg pm ->
            let
                ( photo, cmd, changed ) =
                    Photo.update s pm model.photo
            in
            -- The preview is reloaded so the new photo shows at once.
            ( { model
                | photo = photo
                , previewKey =
                    if changed then
                        model.previewKey + 1

                    else
                        model.previewKey
              }
            , Cmd.map PhotoMsg cmd
            , []
            )

        BaseInput v ->
            ( { model | baseInput = v, typedBase = True }, Cmd.none, [] )

        SubnetInput v ->
            ( { model | subnet = v, typedSubnet = True }, Cmd.none, [] )

        HostInput v ->
            ( { model | host = v }, Cmd.none, [] )

        SaveBase ->
            if model.cast.working /= Nothing then
                ( model, Cmd.none, [] )

            else
                ( { model | cast = Cast.start "base" model.cast, typedBase = False }
                , send "PUT" "/api/cast/config" (E.object [ ( "baseUrl", E.string (String.trim model.baseInput) ) ]) Cast.overviewDecoder BaseSaved
                , []
                )

        BaseSaved (Ok o) ->
            let
                m =
                    applyOverview o model
            in
            ( { m | cast = Cast.finish (Just { tone = "ok", text = Shared.t s "tvcast.base.saved" }) m.cast }, Cmd.none, [] )

        BaseSaved (Err e) ->
            ( { model | cast = Cast.fail e model.cast }, Cmd.none, [] )

        Scan ->
            let
                sub =
                    String.trim model.subnet
            in
            ( { model | cast = Cast.start "scan" model.cast }
            , send "POST"
                "/api/cast/scan"
                (E.object
                    (if sub == "" then
                        []

                     else
                        [ ( "subnet", E.string sub ) ]
                    )
                )
                (D.map2 Tuple.pair (D.oneOf [ D.field "found" D.int, D.succeed 0 ]) Cast.overviewDecoder)
                Scanned
            , []
            )

        Scanned (Ok ( found, o )) ->
            let
                m =
                    applyOverview o { model | typedSubnet = False }

                notice =
                    if found > 0 then
                        { tone = "ok", text = Shared.tv s "tvcast.scan.found" [ ( "n", String.fromInt found ) ] }

                    else
                        { tone = "error", text = Shared.t s "tvcast.scan.none" }
            in
            ( { m | cast = Cast.finish (Just notice) m.cast }, Cmd.none, [] )

        Scanned (Err e) ->
            ( { model | cast = Cast.fail e model.cast }, Cmd.none, [] )

        Add ->
            if String.trim model.host == "" || model.cast.working /= Nothing then
                ( model, Cmd.none, [] )

            else
                ( { model | cast = Cast.start "add" model.cast }
                , send "POST" "/api/cast/devices" (E.object [ ( "host", E.string (String.trim model.host) ) ]) Cast.overviewDecoder Added
                , []
                )

        Added (Ok o) ->
            let
                m =
                    applyOverview o model
            in
            ( { m | host = "", cast = Cast.finish Nothing m.cast }, Cmd.none, [] )

        Added (Err e) ->
            ( { model | cast = Cast.fail e model.cast }, Cmd.none, [] )

        Remove d ->
            ( { model | cast = Cast.start ("remove:" ++ d.id) model.cast }
            , Http.request
                { method = "DELETE"
                , headers = []
                , url = "/api/cast/devices/" ++ d.id
                , body = Http.emptyBody
                , expect = Http.expectWhatever Removed
                , timeout = Just 30000
                , tracker = Nothing
                }
            , []
            )

        Removed (Ok ()) ->
            ( { model | cast = Cast.finish Nothing model.cast }, Cmd.map CastMsg Cast.refresh, [] )

        Removed (Err e) ->
            ( { model | cast = Cast.fail e model.cast }, Cmd.none, [] )

        Show d replace ->
            let
                ( c, cmd ) =
                    Cast.show d { replace = replace, path = Nothing } model.cast
            in
            ( { model | cast = c }, Cmd.map CastMsg cmd, [] )

        Stop d ->
            let
                ( c, cmd ) =
                    Cast.stop d model.cast
            in
            ( { model | cast = c }, Cmd.map CastMsg cmd, [] )

        CancelAsk ->
            ( { model | cast = Cast.cancelAsk model.cast }, Cmd.none, [] )


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch [ Sub.map CastMsg (Cast.subscriptions True), Sub.map PhotoMsg (Photo.subscriptions model.photo) ]


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


onEnter : Msg -> Html.Attribute Msg
onEnter msg =
    on "keydown"
        (D.field "key" D.string
            |> D.andThen
                (\k ->
                    if k == "Enter" then
                        D.succeed msg

                    else
                        D.fail "not enter"
                )
        )


view : Shared -> Model -> Html Msg
view s model =
    let
        t =
            Shared.t s

        cast =
            model.cast

        data =
            cast.data

        pageUrl =
            data |> Maybe.andThen .pageUrl

        localTv =
            "/tv.html?lang=" ++ I18n.localeCode s.i18n.locale

        idle =
            cast.working == Nothing

        savedBase =
            case data of
                Just o ->
                    if o.baseUrlSource == "setting" then
                        o.baseUrl

                    else
                        ""

                Nothing ->
                    ""

        source =
            data |> Maybe.map .baseUrlSource
    in
    div [ class "tvc-root", testid "tv-cast-page" ]
        [ header [ class "tvc-head" ]
            [ h1 [] [ text (t "tvcast.title") ]
            , p [] [ text (t "tvcast.subtitle") ]
            ]
        , case cast.loadError of
            Just e ->
                div [ class "dm-error", testid "tv-cast-load-error" ] [ text e ]

            Nothing ->
                text ""
        , div [ class "tvc-top" ]
            [ section [ class "dm-container tvc-preview" ]
                [ div [ class "tvc-section-head" ]
                    [ h2 [] [ text (t "tvcast.preview") ]
                    , a [ class "dm-btn dm-btn-sm", href localTv, target "_blank", rel "noreferrer", testid "tv-cast-open" ] [ text (t "tvcast.open") ]
                    ]
                , Keyed.node "div"
                    [ class "tvc-screen" ]
                    [ ( String.fromInt model.previewKey
                      , iframe [ src localTv, title (t "tvcast.preview"), testid "tv-cast-preview", tabindex -1 ] []
                      )
                    ]
                , Html.map PhotoMsg (Photo.view s { thumbnail = False } model.photo)
                ]
            , section [ class "dm-container tvc-address" ]
                ([ h2 [] [ text (t "tvcast.address.title") ] ]
                    ++ (case pageUrl of
                            Just url ->
                                [ code [ class "tvc-url", testid "tv-cast-url" ] [ text url ]
                                , p [ class "tvc-hint" ] [ text (t "tvcast.address.hint") ]
                                ]

                            Nothing ->
                                [ p [ class "tvc-hint tvc-warn", testid "tv-cast-no-url" ] [ text (t "tvcast.address.none") ] ]
                       )
                    ++ [ label [ class "dm-field-label", for "tvc-base" ] [ text (t "tvcast.base.label") ]
                       , div [ class "tvc-row" ]
                            [ input
                                [ id "tvc-base"
                                , class "dm-input"
                                , testid "tv-cast-base-input"
                                , value model.baseInput
                                , placeholder "http://192.168.1.128:3001"
                                , spellcheck False
                                , onInput BaseInput
                                , onEnter SaveBase
                                ]
                                []
                            , button
                                [ type_ "button"
                                , class "dm-btn"
                                , testid "tv-cast-base-save"
                                , disabled (not idle || data == Nothing || String.trim model.baseInput == savedBase)
                                , onClick SaveBase
                                ]
                                [ text (t "tvcast.base.save") ]
                            ]
                       , if source == Just "request" then
                            p [ class "tvc-hint", testid "tv-cast-base-hint" ] [ text (t "tvcast.base.hintRequest") ]

                         else if source == Just "none" then
                            p [ class "tvc-hint tvc-warn", testid "tv-cast-base-hint" ] [ text (t "tvcast.base.hintNone") ]

                         else
                            text ""
                       ]
                )
            ]
        , section [ class "dm-container tvc-devices" ]
            [ div [ class "tvc-section-head" ]
                [ h2 [] [ text (t "tvcast.devices.title") ]
                , div [ class "tvc-row" ]
                    [ input
                        [ class "dm-input tvc-subnet"
                        , testid "tv-cast-subnet"
                        , value model.subnet
                        , placeholder "192.168.86.0/24"
                        , attribute "aria-label" (t "tvcast.scan.network")
                        , spellcheck False
                        , onInput SubnetInput
                        ]
                        []
                    , button [ type_ "button", class "dm-btn dm-btn-primary", testid "tv-cast-scan", disabled (not idle), onClick Scan ]
                        [ text
                            (if cast.working == Just "scan" then
                                t "tvcast.scanning"

                             else
                                t "tvcast.scan"
                            )
                        ]
                    ]
                ]
            , case cast.notice of
                Just n ->
                    div
                        [ class
                            (if n.tone == "ok" then
                                "dm-test-result dm-test-ok"

                             else
                                "dm-error"
                            )
                        , testid "tv-cast-notice"
                        , attribute "data-tone" n.tone
                        ]
                        [ text n.text ]

                Nothing ->
                    text ""
            , case data of
                Just o ->
                    if List.isEmpty o.devices then
                        div [ class "dm-empty", testid "tv-cast-empty" ] [ text (t "tvcast.devices.empty") ]

                    else
                        text ""

                Nothing ->
                    text ""
            , Keyed.node "div" [ class "dm-device-list" ] (List.map (\d -> ( d.id, deviceRow s model pageUrl d )) (data |> Maybe.map .devices |> Maybe.withDefault []))
            , div [ class "tvc-row tvc-add" ]
                [ input
                    [ class "dm-input"
                    , testid "tv-cast-add-host"
                    , value model.host
                    , placeholder (t "tvcast.add.placeholder")
                    , spellcheck False
                    , onInput HostInput
                    , onEnter Add
                    ]
                    []
                , button [ type_ "button", class "dm-btn", testid "tv-cast-add", disabled (not idle || String.trim model.host == ""), onClick Add ] [ text (t "tvcast.add") ]
                ]
            , p [ class "tvc-hint" ] [ text (t "tvcast.wakes") ]
            ]
        ]


deviceRow : Shared -> Model -> Maybe String -> Device -> Html Msg
deviceRow s model pageUrl d =
    let
        t =
            Shared.t s

        working =
            model.cast.working

        sending =
            working == Just ("show:" ++ d.id)

        removeLabel =
            Shared.tv s "tvcast.remove" [ ( "name", d.name ) ]
    in
    div [ class "tvc-device", testid ("tv-cast-device-" ++ d.id) ]
        [ div [ class "dm-device-row" ]
            [ Cast.tvIcon "tvc-tv-icon"
            , div [ class "dm-device-row-info" ]
                [ span [ class "dm-device-row-name" ] [ text d.name ]
                , span [ class "dm-device-row-meta" ] [ text (String.join " · " (List.filter ((/=) "") [ d.model, d.host ])) ]
                ]
            , Cast.statePill s d ("tv-cast-state-" ++ d.id)
            , div [ class "dm-device-row-actions" ]
                ((if d.state == "showing" then
                    [ button [ type_ "button", class "dm-btn dm-btn-sm", testid ("tv-cast-stop-" ++ d.id), disabled (working /= Nothing), onClick (Stop d) ] [ text (t "tvcast.stop") ] ]

                  else
                    []
                 )
                    ++ [ button
                            [ type_ "button"
                            , class "dm-btn dm-btn-sm dm-btn-primary"
                            , testid ("tv-cast-show-" ++ d.id)
                            , disabled (working /= Nothing || pageUrl == Nothing || d.state == "offline")
                            , onClick (Show d False)
                            ]
                            [ text
                                (if sending then
                                    t "tvcast.sending"

                                 else if d.state == "showing" then
                                    t "tvcast.showAgain"

                                 else
                                    t "tvcast.show"
                                )
                            ]
                       , button
                            [ type_ "button"
                            , class "dm-btn dm-btn-sm dm-btn-danger"
                            , testid ("tv-cast-remove-" ++ d.id)
                            , disabled (working /= Nothing)
                            , title removeLabel
                            , attribute "aria-label" removeLabel
                            , onClick (Remove d)
                            ]
                            [ text "×" ]
                       ]
                )
            ]
        , case model.cast.ask of
            Just ask ->
                if ask.id == d.id then
                    div [ class "tvc-ask", testid ("tv-cast-ask-" ++ d.id) ]
                        [ span [] [ text (Shared.tv s "tvcast.confirm" [ ( "name", d.name ), ( "app", ask.app ) ]) ]
                        , button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-primary", testid ("tv-cast-replace-" ++ d.id), disabled (working /= Nothing), onClick (Show d True) ] [ text (t "tvcast.replace") ]
                        , button [ type_ "button", class "dm-btn dm-btn-sm", testid ("tv-cast-cancel-" ++ d.id), onClick CancelAsk ] [ text (t "tvcast.cancel") ]
                        ]

                else
                    text ""

            Nothing ->
                text ""
        ]
