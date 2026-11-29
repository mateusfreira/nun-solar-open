module Widgets.Toasts exposing (Model, Msg, init, onEvent, push, subscriptions, update, view)

{-| Global toasts (the `Toast` effect): a small stack in the top-right corner.
Errors stay 6 s, notices 3.5 s; a click dismisses one.
-}

import Html exposing (Html, div, text)
import Html.Attributes exposing (attribute, style)
import Html.Events exposing (onClick)
import Process
import Shared exposing (Effect, Event, Shared, ToastLevel(..), testid)
import Task


type alias Toast =
    { id : Int, level : ToastLevel, message : String }


type alias Model =
    { toasts : List Toast, next : Int }


type Msg
    = Dismiss Int


init : Shared -> ( Model, Cmd Msg )
init _ =
    ( { toasts = [], next = 1 }, Cmd.none )


update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
update _ msg model =
    case msg of
        Dismiss id ->
            ( { model | toasts = List.filter (\t -> t.id /= id) model.toasts }, Cmd.none, [] )


push : ToastLevel -> String -> Model -> ( Model, Cmd Msg )
push level message model =
    let
        id =
            model.next

        ms =
            case level of
                ToastError ->
                    6000

                _ ->
                    3500
    in
    ( { model | toasts = model.toasts ++ [ { id = id, level = level, message = message } ] |> List.reverse |> List.take 5 |> List.reverse, next = id + 1 }
    , Process.sleep ms |> Task.perform (\_ -> Dismiss id)
    )


view : Shared -> { page : Maybe String, pageLabel : String, collapsed : Bool } -> Model -> Html Msg
view _ _ model =
    if List.isEmpty model.toasts then
        text ""

    else
        div
            [ testid "toast-container"
            , style "position" "fixed"
            , style "top" "16px"
            , style "right" "16px"
            , style "z-index" "9999"
            , style "display" "flex"
            , style "flex-direction" "column"
            , style "gap" "8px"
            , style "pointer-events" "none"
            , style "max-width" "380px"
            ]
            (List.map toastView model.toasts)


toastView : Toast -> Html Msg
toastView t =
    let
        isError =
            t.level == ToastError

        ( bg, border ) =
            case t.level of
                ToastError ->
                    ( "rgba(239,68,68,0.95)", "#ef4444" )

                ToastSuccess ->
                    ( "rgba(34,197,94,0.95)", "#22c55e" )

                ToastInfo ->
                    ( "rgba(59,130,246,0.95)", "#3b82f6" )
    in
    div
        [ testid
            (if isError then
                "toast-error"

             else
                "toast-notice"
            )
        , attribute "role"
            (if isError then
                "alert"

             else
                "status"
            )
        , onClick (Dismiss t.id)
        , style "pointer-events" "auto"
        , style "padding" "10px 14px"
        , style "border-radius" "8px"
        , style "background" bg
        , style "color" "#fff"
        , style "font" "13px/1.4 system-ui"
        , style "border" ("1px solid " ++ border)
        , style "box-shadow" "0 4px 14px rgba(0,0,0,0.3)"
        , style "cursor" "pointer"
        ]
        [ text t.message ]


subscriptions : Shared -> Model -> Sub Msg
subscriptions _ _ =
    Sub.none


onEvent : Event -> Maybe Msg
onEvent _ =
    Nothing
