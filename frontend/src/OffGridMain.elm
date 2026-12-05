module OffGridMain exposing (main)

{-| Off-grid Start on its own: the public page (offgrid.html, GitHub Pages).
No NunSolar app around it and no server: the plan stays in this browser and
the weather comes straight from Open-Meteo (js/standalone/local-api.js answers
the page's /api calls). The page itself is the same Pages.OffGrid.
-}

import Browser
import Dict exposing (Dict)
import Html exposing (Html, button, div, footer, header, span, strong, text)
import Html.Attributes exposing (class, title)
import Html.Events exposing (onClick)
import I18n exposing (Locale(..))
import Json.Decode as D
import Pages.OffGrid as OffGrid
import Ports
import Shared exposing (Effect(..), Shared, testid)
import Time
import Url


type alias Model =
    { shared : Shared
    , page : OffGrid.Model
    }


type Msg
    = PageMsg OffGrid.Msg
    | SetLocale Locale
    | SetTheme String
    | Viewport ( Int, Int )
    | Tick Time.Posix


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

        -- The public page is for Brazil: Portuguese unless the visitor picked EN.
        i18n =
            I18n.init (Dict.get "nunsolar-locale" storage) "pt-BR" (field "locales" I18n.decoder ( Dict.empty, Dict.empty ) raw)

        url =
            field "href" D.string "" raw
                |> Url.fromString
                |> Maybe.withDefault { protocol = Url.Https, host = "localhost", port_ = Nothing, path = "/", query = Nothing, fragment = Nothing }

        shared =
            { devices = []
            , devicesLoaded = True
            , readings = Dict.empty
            , i18n = i18n
            , zone = Time.utc
            , timezone = Nothing
            , now = field "now" D.int 0 raw
            , demoMode = False
            , demoSession = False
            , connected = False
            , width = field "width" D.int 1280 raw
            , height = field "height" D.int 800 raw
            , kiosk = False
            , theme = Dict.get "nunsolar-theme" storage |> Maybe.withDefault "dark"
            , url = url
            , storage = Dict.toList storage
            , standalone = True
            }

        ( page, cmd ) =
            OffGrid.init shared
    in
    ( { shared = shared, page = page }
    , Cmd.batch
        [ Ports.setTitle (titleFor i18n)
        , Ports.setLang (I18n.localeCode i18n.locale)
        , Cmd.map PageMsg cmd
        ]
    )


titleFor : I18n.I18n -> String
titleFor i18n =
    I18n.t i18n "offgrid.title" ++ " · NunSolar"


setShared : (Shared -> Shared) -> Model -> Model
setShared f model =
    { model | shared = f model.shared }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        PageMsg pm ->
            let
                ( page, cmd, effects ) =
                    OffGrid.update model.shared pm model.page
            in
            List.foldl applyEffect ( { model | page = page }, Cmd.map PageMsg cmd ) effects

        SetLocale l ->
            let
                i18n =
                    I18n.setLocale l model.shared.i18n
            in
            ( setShared (\s -> { s | i18n = i18n }) model
            , Cmd.batch
                [ Ports.storageSet ( "nunsolar-locale", Just (I18n.localeCode l) )
                , Ports.setTitle (titleFor i18n)
                , Ports.setLang (I18n.localeCode l)
                ]
            )

        SetTheme t ->
            ( setShared (\s -> { s | theme = t }) model, Ports.setTheme t )

        Viewport ( w, h ) ->
            ( setShared (\s -> { s | width = w, height = h }) model, Cmd.none )

        Tick p ->
            ( setShared (\s -> { s | now = Time.posixToMillis p }) model, Cmd.none )


{-| The page asks little of its host: storage and the theme. Navigation and toasts
belong to the NunSolar app and have nowhere to go here.
-}
applyEffect : Effect -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
applyEffect effect ( model, cmd ) =
    case effect of
        StorageSet k v ->
            ( setShared
                (\s ->
                    { s
                        | storage =
                            (case v of
                                Just x ->
                                    Dict.insert k x

                                Nothing ->
                                    Dict.remove k
                            )
                                (Dict.fromList s.storage)
                                |> Dict.toList
                    }
                )
                model
            , Cmd.batch [ cmd, Ports.storageSet ( k, v ) ]
            )

        Shared.SetTheme t ->
            ( setShared (\s -> { s | theme = t }) model, Cmd.batch [ cmd, Ports.setTheme t ] )

        _ ->
            ( model, cmd )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.viewport Viewport
        , Time.every 60000 Tick
        , Sub.map PageMsg (OffGrid.subscriptions model.shared model.page)
        ]


view : Model -> Html Msg
view model =
    let
        s =
            model.shared

        isLocale l =
            s.i18n.locale == l

        pill on attrs label =
            button (class "og-sa-pill" :: (if on then class "is-on" else class "") :: attrs) [ text label ]
    in
    div [ class "og-sa", testid "og-standalone" ]
        [ header [ class "og-sa-bar" ]
            [ span [ class "og-sa-brand" ] [ text "☀️ ", strong [] [ text "NunSolar" ], span [ class "og-sa-title" ] [ text (" · " ++ Shared.t s "offgrid.title") ] ]
            , div [ class "og-sa-tools" ]
                [ div [ class "og-sa-group" ]
                    [ pill (isLocale En) [ onClick (SetLocale En), title "English", testid "locale-btn-en" ] "EN"
                    , pill (isLocale PtBR) [ onClick (SetLocale PtBR), title "Português (Brasil)", testid "locale-btn-pt" ] "PT"
                    ]
                , div [ class "og-sa-group" ]
                    [ pill (s.theme == "light") [ onClick (SetTheme "light"), title "Light", testid "theme-btn-light" ] "☀️"
                    , pill (s.theme == "dark") [ onClick (SetTheme "dark"), title "Dark", testid "theme-btn-dark" ] "🌙"
                    ]
                ]
            ]
        , Html.main_ [ class "og-sa-main" ] [ Html.map PageMsg (OffGrid.view s model.page) ]
        , footer [ class "og-sa-foot", testid "og-standalone-foot" ]
            [ text (Shared.t s "offgrid.standalone.privacy") ]
        ]
