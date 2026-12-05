module Shared exposing (Effect(..), Event, Shared, ToastLevel(..), eventDecoder, storageGet, t, testid, tv)

{-| What every page receives from the app shell, and what a page can ask the
shell to do (navigate, reload the device list, show a toast…).

Page modules all expose the same interface:

    init : Shared -> ( Model, Cmd Msg )
    update : Shared -> Msg -> Model -> ( Model, Cmd Msg, List Effect )
    view : Shared -> Model -> Html Msg
    subscriptions : Shared -> Model -> Sub Msg
    onEvent : Event -> Maybe Msg -- a live event arrived (NunDB)

-}

import Api exposing (Device, Readings)
import Html
import Html.Attributes
import I18n exposing (I18n)
import Json.Decode as D
import Json.Encode as E
import Time
import Url exposing (Url)


type alias Shared =
    { devices : List Device
    , devicesLoaded : Bool
    , readings : Readings
    , i18n : I18n
    , zone : Time.Zone
    , timezone : Maybe String
    , now : Int
    , demoMode : Bool
    , demoSession : Bool
    , connected : Bool
    , width : Int
    , height : Int
    , kiosk : Bool
    , theme : String
    , url : Url
    , storage : List ( String, String )
    , standalone : Bool -- the public Off-grid Start page, without the NunSolar app around it
    }


type ToastLevel
    = ToastError
    | ToastInfo
    | ToastSuccess


type Effect
    = NavigateTo String -- push an app path, e.g. "/devices/add"
    | ReplaceUrl String
    | LoadUrl String -- full page load
    | ReloadDevices
    | ReloadReadings
    | Toast ToastLevel String
    | StorageSet String (Maybe String) -- localStorage (mirrored in Shared.storage)
    | SetDemoSession Bool
    | SetTheme String


type alias Event =
    { id : Maybe Int
    , timestamp : Int
    , kind : String
    , message : String
    , metadata : D.Value
    }


eventDecoder : D.Decoder Event
eventDecoder =
    D.map5 Event
        (D.maybe (D.field "id" D.int))
        (D.field "timestamp" D.int)
        (D.field "type" D.string)
        (D.field "message" D.string)
        (D.oneOf [ D.field "metadata" D.value, D.succeed E.null ])


storageGet : String -> Shared -> Maybe String
storageGet key s =
    s.storage |> List.filter (\( k, _ ) -> k == key) |> List.head |> Maybe.map Tuple.second


t : Shared -> String -> String
t s =
    I18n.t s.i18n


tv : Shared -> String -> List ( String, String ) -> String
tv s =
    I18n.tv s.i18n


testid : String -> Html.Attribute msg
testid =
    Html.Attributes.attribute "data-testid"
