module TvMain exposing (main)

{-| The TV page (/tv, tv.html) on its own: a TV stick never downloads the
whole dashboard. Same data as the app shell gives pages: devices, latest
readings (polled, and live through NunDB), the server timezone and a clock.
-}

import Api exposing (Device, LiveConfig, Readings)
import Browser
import Dict exposing (Dict)
import Html exposing (Html)
import Http
import I18n
import Json.Decode as D
import Json.Encode as E
import Pages.Tv as Tv
import Ports
import Shared exposing (Shared)
import Task
import Time
import TimeFmt
import Url


type alias Model =
    { shared : Shared
    , localZone : Time.Zone
    , live : Maybe LiveConfig
    , page : Tv.Model
    }


type Msg
    = DevicesLoaded (Result Http.Error (List Device))
    | LatestLoaded (Result Http.Error Readings)
    | StatusLoaded (Result Http.Error (Maybe String))
    | LiveConfigLoaded (Result Http.Error LiveConfig)
    | LiveStatus Bool
    | LiveMessage D.Value
    | GotZone Time.Zone
    | Tick Time.Posix
    | Poll Time.Posix
    | Viewport ( Int, Int )
    | PageMsg Tv.Msg


main : Program D.Value Model Msg
main =
    Browser.element { init = init, update = update, view = view, subscriptions = subscriptions }


field : String -> D.Decoder a -> a -> D.Value -> a
field name dec fallback raw =
    D.decodeValue (D.field name dec) raw |> Result.withDefault fallback


init : D.Value -> ( Model, Cmd Msg )
init raw =
    let
        storage =
            field "storage" (D.dict D.string) Dict.empty raw

        i18n =
            I18n.init (Dict.get "nunsolar-locale" storage) (field "navigatorLang" D.string "" raw) (field "locales" I18n.decoder ( Dict.empty, Dict.empty ) raw)

        url =
            field "href" D.string "http://localhost/tv" raw
                |> Url.fromString
                |> Maybe.withDefault { protocol = Url.Http, host = "localhost", port_ = Nothing, path = "/tv", query = Nothing, fragment = Nothing }

        shared =
            { devices = []
            , devicesLoaded = False
            , readings = Dict.empty
            , i18n = i18n
            , zone = Time.utc
            , timezone = Nothing
            , now = field "now" D.int 0 raw
            , demoMode = False
            , demoSession = False
            , connected = False
            , width = field "width" D.int 1920 raw
            , height = field "height" D.int 1080 raw
            , kiosk = field "kiosk" D.bool False raw
            , theme = Dict.get "nunsolar-theme" storage |> Maybe.withDefault "dark"
            , url = url
            , storage = Dict.toList storage
            , standalone = False
            }

        ( page, cmd ) =
            Tv.init shared
    in
    ( { shared = shared, localZone = Time.utc, live = Nothing, page = page }
    , Cmd.batch
        [ Api.getDevices DevicesLoaded
        , Api.getLatest LatestLoaded
        , Api.getLiveConfig LiveConfigLoaded
        , Api.getJson "/api/system/status" (D.maybe (D.field "timezone" D.string)) StatusLoaded
        , Task.perform GotZone Time.here
        , Ports.setTitle "NunSolar TV"
        , Ports.setLang (I18n.localeCode i18n.locale)
        , Cmd.map PageMsg cmd
        ]
    )


setShared : (Shared -> Shared) -> Model -> Model
setShared f model =
    { model | shared = f model.shared }


withZone : Model -> Model
withZone model =
    setShared (\s -> { s | zone = TimeFmt.zoneFor s.timezone model.localZone }) model


sanitizeKey : String -> String
sanitizeKey =
    String.map
        (\c ->
            if Char.isAlphaNum c || String.contains (String.fromChar c) "-_.:" then
                c

            else
                '_'
        )


readingKeys : Model -> List String
readingKeys model =
    case model.live of
        Just l ->
            List.map (\d -> l.prefix ++ "readings." ++ sanitizeKey d.id) model.shared.devices

        Nothing ->
            []


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        DevicesLoaded (Ok devices) ->
            let
                m =
                    setShared (\s -> { s | devices = devices, devicesLoaded = True }) model
            in
            ( m, Ports.liveWatch (readingKeys m) )

        LatestLoaded (Ok latest) ->
            ( setShared (\s -> { s | readings = Api.mergeLatest latest s.readings }) model, Cmd.none )

        StatusLoaded (Ok tz) ->
            ( withZone (setShared (\s -> { s | timezone = tz }) model), Cmd.none )

        LiveConfigLoaded (Ok cfg) ->
            let
                m =
                    { model | live = Just cfg }
            in
            ( m
            , Ports.liveConnect
                (E.object
                    [ ( "url", E.string cfg.url )
                    , ( "db", E.string cfg.db )
                    , ( "user", E.string cfg.readUser )
                    , ( "pwd", E.string cfg.readPwd )
                    , ( "keys", E.list E.string (readingKeys m) )
                    ]
                )
            )

        LiveStatus c ->
            ( setShared (\s -> { s | connected = c }) model, Cmd.none )

        LiveMessage raw ->
            case D.decodeValue (D.field "value" Api.batchDecoder) raw of
                Ok batch ->
                    ( setShared (\s -> { s | readings = Api.mergeBatch batch s.readings }) model, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        GotZone z ->
            ( withZone { model | localZone = z }, Cmd.none )

        Tick p ->
            ( setShared (\s -> { s | now = Time.posixToMillis p }) model, Cmd.none )

        Poll _ ->
            ( model, Cmd.batch [ Api.getLatest LatestLoaded, Api.getDevices DevicesLoaded ] )

        Viewport ( w, h ) ->
            ( setShared (\s -> { s | width = w, height = h }) model, Cmd.none )

        PageMsg pm ->
            let
                ( page, cmd, _ ) =
                    Tv.update model.shared pm model.page
            in
            ( { model | page = page }, Cmd.map PageMsg cmd )

        _ ->
            ( model, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.liveStatus LiveStatus
        , Ports.liveMessage LiveMessage
        , Ports.viewport Viewport
        , Time.every 1000 Tick
        , Time.every 30000 Poll
        , Sub.map PageMsg (Tv.subscriptions model.shared model.page)
        ]


view : Model -> Html Msg
view model =
    Html.map PageMsg (Tv.view model.shared model.page)
