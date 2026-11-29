module Widgets.CastControl exposing (Model, Msg, init, onEvent, subscriptions, update, view)

{-| "Show on a TV", on every page (React CastControl): it lives in the app
shell (the sidebar footer), so a page added tomorrow has it without a line of
its own. It sends the page you are looking at — shown bare on the TV
(`?kiosk=1`) — or the TV dashboard, to any of the TVs found on the TV page.
-}

import Browser.Events
import Html exposing (Html, b, button, div, header, p, small, span, text)
import Html.Attributes exposing (attribute, class, disabled, style, title, type_)
import Html.Events exposing (onClick)
import Json.Decode as D
import Json.Encode as E
import Pages.TvCast.Cast as Cast exposing (Device)
import Ports
import Shared exposing (Effect(..), Event, Shared, testid)


type What
    = ThisPage
    | TvDashboard


type alias Model =
    { open : Bool
    , what : What
    , left : Int
    , cast : Cast.Model
    }


type Msg
    = Toggle
    | Close
    | Choose What
    | CastMsg Cast.Msg
    | ShowOn Device Bool (Maybe String)
    | StopOn Device
    | CancelAsk
    | Manage
    | FromJs D.Value
    | Resized


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { open = False, what = ThisPage, left = 0, cast = Cast.init }, Cmd.none )


place : Cmd Msg
place =
    Ports.js (E.object [ ( "kind", E.string "cast.place" ) ])


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update s msg model =
    case msg of
        Toggle ->
            if model.open then
                ( { model | open = False }, Cmd.none, [] )

            else
                -- The TVs are only asked what they are doing while the list is open.
                ( { model | open = True }, Cmd.batch [ place, Cmd.map CastMsg Cast.refresh ], [] )

        Close ->
            ( { model | open = False }, Cmd.none, [] )

        Choose w ->
            ( { model | what = w }, Cmd.none, [] )

        CastMsg cm ->
            let
                ( c, cmd ) =
                    Cast.update s cm model.cast
            in
            ( { model | cast = c }, Cmd.map CastMsg cmd, [] )

        ShowOn d replace path ->
            let
                ( c, cmd ) =
                    Cast.show d { replace = replace, path = path } model.cast
            in
            ( { model | cast = c }, Cmd.map CastMsg cmd, [] )

        StopOn d ->
            let
                ( c, cmd ) =
                    Cast.stop d model.cast
            in
            ( { model | cast = c }, Cmd.map CastMsg cmd, [] )

        CancelAsk ->
            ( { model | cast = Cast.cancelAsk model.cast }, Cmd.none, [] )

        Manage ->
            ( { model | open = False }, Cmd.none, [ NavigateTo "/tv-cast" ] )

        FromJs v ->
            case D.decodeValue (D.map2 Tuple.pair (D.field "kind" D.string) (D.field "left" D.int)) v of
                Ok ( "cast.placed", left ) ->
                    ( { model | left = left }, Cmd.none, [] )

                _ ->
                    ( model, Cmd.none, [] )

        Resized ->
            ( model, place, [] )


{-| Pages drawn with three.js: a TV stick has no WebGL 2, so they are not sent (the label to name them by).
-}
threeDPage : String -> Maybe String
threeDPage path =
    case String.toLower path of
        "/3d-energy" ->
            Just "3D Energy"

        "/3d-house" ->
            Just "3D House"

        "/sisteminha-world" ->
            Just "Sisteminha World"

        _ ->
            Nothing


{-| Whether a click landed inside the popover or on the button that opens it.
-}
insideDecoder : D.Decoder Bool
insideDecoder =
    D.oneOf
        [ D.field "dataset" (D.field "testid" D.string)
            |> D.andThen
                (\tid ->
                    if tid == "cast-popover" || tid == "cast-control" then
                        D.succeed True

                    else
                        D.fail "no"
                )
        , D.field "parentElement" (D.lazy (\_ -> insideDecoder))
        , D.succeed False
        ]


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ model =
    -- The placement answer can arrive before the popover's own subscriptions exist: always listen.
    Sub.batch
        [ Ports.fromJs FromJs
        , if model.open then
            Sub.batch
            [ Sub.map CastMsg (Cast.subscriptions True)
            , Browser.Events.onKeyDown
                (D.field "key" D.string
                    |> D.andThen
                        (\k ->
                            if k == "Escape" then
                                D.succeed Close

                            else
                                D.fail "other key"
                        )
                )
            , Browser.Events.onMouseDown
                (D.field "target" insideDecoder
                    |> D.andThen
                        (\inside ->
                            if inside then
                                D.fail "inside"

                            else
                                D.succeed Close
                        )
                )
            , Browser.Events.onResize (\_ _ -> Resized)
            ]

          else
            Sub.none
        ]


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing


{-| `page`: the current page path, or Nothing when it should not be cast.
-}
view : Shared -> { page : Maybe String, pageLabel : String, collapsed : Bool } -> Model -> Html Msg
view s cfg model =
    let
        t =
            Shared.t s
    in
    div [ style "display" "contents" ]
        [ button
            [ type_ "button"
            , class
                ("sidebar-cast"
                    ++ (if model.open then
                            " is-open"

                        else
                            ""
                       )
                )
            , testid "cast-control"
            , attribute "aria-haspopup" "dialog"
            , attribute "aria-expanded"
                (if model.open then
                    "true"

                 else
                    "false"
                )
            , title (t "tvcast.control.title")
            , onClick Toggle
            ]
            [ Cast.castIcon, span [ class "sidebar-cast-label" ] [ text (t "tvcast.control.title") ] ]
        , if model.open then
            popover s cfg model

          else
            text ""
        ]


popover : Shared -> { page : Maybe String, pageLabel : String, collapsed : Bool } -> Model -> Html Msg
popover s cfg model =
    let
        t =
            Shared.t s

        threeD =
            threeDPage s.url.path

        page =
            if threeD /= Nothing then
                Nothing

            else
                cfg.page

        choice =
            if page /= Nothing then
                model.what

            else
                TvDashboard

        path =
            if choice == ThisPage then
                page

            else
                Nothing

        cast =
            model.cast

        data =
            cast.data

        pageUrl =
            data |> Maybe.andThen .pageUrl

        working =
            cast.working

        radio w tid label hint =
            button
                [ type_ "button"
                , attribute "role" "radio"
                , attribute "aria-checked"
                    (if choice == w then
                        "true"

                     else
                        "false"
                    )
                , class
                    (if choice == w then
                        "is-on"

                     else
                        ""
                    )
                , testid tid
                , onClick (Choose w)
                ]
                [ b [] [ text label ], small [] [ text hint ] ]
    in
    div
        [ class "cast-pop"
        , attribute "role" "dialog"
        , attribute "aria-label" (t "tvcast.control.title")
        , testid "cast-popover"
        , style "left" (String.fromInt model.left ++ "px")
        ]
        ([ header [ class "cast-pop-head" ]
            [ b [] [ text (t "tvcast.control.title") ]
            , button [ type_ "button", class "cast-pop-close", testid "cast-close", attribute "aria-label" (t "tvcast.control.close"), onClick Close ] [ text "×" ]
            ]
         , div [ class "cast-what", attribute "role" "radiogroup", attribute "aria-label" (t "tvcast.control.what") ]
            ((if page /= Nothing then
                [ radio ThisPage "cast-what-page" (t "tvcast.control.thisPage") cfg.pageLabel ]

              else
                []
             )
                ++ [ radio TvDashboard "cast-what-tv" (t "tvcast.control.tvDashboard") (t "tvcast.control.tvDashboardHint") ]
            )
         ]
            ++ (case threeD of
                    Just label ->
                        [ p [ class "tvc-hint cast-no3d", testid "cast-no-3d" ] [ text (Shared.tv s "tvcast.control.no3d" [ ( "page", label ) ]) ] ]

                    Nothing ->
                        []
               )
            ++ [ case cast.loadError of
                    Just e ->
                        div [ class "dm-error", testid "cast-load-error" ] [ text e ]

                    Nothing ->
                        text ""
               , if data == Nothing && cast.loadError == Nothing then
                    p [ class "tvc-hint", testid "cast-loading" ] [ text (t "tvcast.control.loading") ]

                 else
                    text ""
               , if data /= Nothing && pageUrl == Nothing then
                    p [ class "tvc-hint tvc-warn", testid "cast-no-address" ] [ text (t "tvcast.control.noAddress") ]

                 else
                    text ""
               , case data of
                    Just o ->
                        if List.isEmpty o.devices then
                            p [ class "tvc-hint", testid "cast-empty" ] [ text (t "tvcast.control.empty") ]

                        else
                            text ""

                    Nothing ->
                        text ""
               , div [ class "cast-list" ]
                    (List.map
                        (\d ->
                            div [ class "cast-tv", testid ("cast-device-" ++ d.id) ]
                                [ div [ class "cast-tv-row" ]
                                    [ Cast.tvIcon "cast-tv-icon"
                                    , span [ class "cast-tv-name" ] [ text d.name ]
                                    , Cast.statePill s d ("cast-state-" ++ d.id)
                                    ]
                                , div [ class "cast-tv-actions" ]
                                    ((if d.state == "showing" then
                                        [ button [ type_ "button", class "dm-btn dm-btn-sm", testid ("cast-stop-" ++ d.id), disabled (working /= Nothing), onClick (StopOn d) ] [ text (t "tvcast.stop") ] ]

                                      else
                                        []
                                     )
                                        ++ [ button
                                                [ type_ "button"
                                                , class "dm-btn dm-btn-sm dm-btn-primary"
                                                , testid ("cast-show-" ++ d.id)
                                                , disabled (working /= Nothing || pageUrl == Nothing || d.state == "offline")
                                                , onClick (ShowOn d False path)
                                                ]
                                                [ text
                                                    (if working == Just ("show:" ++ d.id) then
                                                        t "tvcast.sending"

                                                     else
                                                        t "tvcast.control.show"
                                                    )
                                                ]
                                           ]
                                    )
                                , case cast.ask of
                                    Just ask ->
                                        if ask.id == d.id then
                                            div [ class "tvc-ask cast-ask", testid ("cast-ask-" ++ d.id) ]
                                                [ span [] [ text (Shared.tv s "tvcast.confirm" [ ( "name", d.name ), ( "app", ask.app ) ]) ]
                                                , button [ type_ "button", class "dm-btn dm-btn-sm dm-btn-primary", testid ("cast-replace-" ++ d.id), disabled (working /= Nothing), onClick (ShowOn d True ask.path) ] [ text (t "tvcast.replace") ]
                                                , button [ type_ "button", class "dm-btn dm-btn-sm", testid ("cast-cancel-" ++ d.id), onClick CancelAsk ] [ text (t "tvcast.cancel") ]
                                                ]

                                        else
                                            text ""

                                    Nothing ->
                                        text ""
                                ]
                        )
                        (data |> Maybe.map .devices |> Maybe.withDefault [])
                    )
               , case cast.notice of
                    Just n ->
                        div
                            [ class
                                (if n.tone == "ok" then
                                    "dm-test-result dm-test-ok cast-notice"

                                 else
                                    "dm-error cast-notice"
                                )
                            , testid "cast-notice"
                            , attribute "data-tone" n.tone
                            ]
                            [ text n.text ]

                    Nothing ->
                        text ""
               , button [ type_ "button", class "cast-manage", testid "cast-manage", onClick Manage ] [ text (t "tvcast.control.manage") ]
               ]
        )
