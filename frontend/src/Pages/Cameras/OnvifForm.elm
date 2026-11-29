module Pages.Cameras.OnvifForm exposing (Model, Msg, Outcome(..), init, update, view)

{-| Add an Intelbras (Mibo) / ONVIF camera by IP. "Test connection" asks the
server to talk ONVIF to the camera and shows the model + serial it answered
with (never the password); "Add camera" stores the device.
-}

import Api
import Html exposing (Html, button, code, div, h3, input, label, option, p, select, span, text)
import Html.Attributes exposing (class, disabled, placeholder, selected, style, type_, value)
import Html.Events exposing (onClick, onInput)
import Http
import Json.Decode as D
import Json.Encode as E
import Shared exposing (testid)


type alias TestResult =
    { ok : Bool, text : String, manufacturer : String, model : String, serial : String, firmware : String }


type alias Found =
    { host : String, port_ : Int, name : Maybe String, alreadyAdded : Bool }


type alias Model =
    { name : String
    , host : String
    , port_ : String
    , username : String
    , password : String
    , profile : String
    , testing : Bool
    , saving : Bool
    , discovering : Bool
    , found : Maybe (List Found)
    , test : Maybe TestResult
    , error : String
    }


init : Model
init =
    { name = "", host = "", port_ = "80", username = "admin", password = "", profile = "sub", testing = False, saving = False, discovering = False, found = Nothing, test = Nothing, error = "" }


type Msg
    = SetName String
    | SetHost String
    | SetPort String
    | SetUser String
    | SetPassword String
    | SetProfile String
    | RunTest
    | Tested (Result Http.Error TestResult)
    | Discover
    | Discovered (Result Http.Error (List Found))
    | PickFound Found
    | Save
    | Saved (Result Http.Error ())
    | Cancel


type Outcome
    = Stay
    | Added
    | Cancelled


portNumber : Model -> Int
portNumber m =
    String.toInt (String.trim m.port_) |> Maybe.withDefault 80


userOf : Model -> String
userOf m =
    case String.trim m.username of
        "" ->
            "admin"

        u ->
            u


testDecoder : D.Decoder TestResult
testDecoder =
    let
        s f =
            D.oneOf [ D.field f D.string, D.succeed "" ]
    in
    D.map5
        (\man mod ser fw uri ->
            let
                parts =
                    [ man, mod ] |> List.filter ((/=) "") |> String.join " "
            in
            { ok = True
            , text =
                (if parts == "" then
                    "ONVIF camera"

                 else
                    parts
                )
                    ++ " · serial "
                    ++ (if ser == "" then
                            "?"

                        else
                            ser
                       )
                    ++ (if fw == "" then
                            ""

                        else
                            " · fw " ++ fw
                       )
                    ++ " · "
                    ++ uri
            , manufacturer = man
            , model = mod
            , serial = ser
            , firmware = fw
            }
        )
        (s "manufacturer")
        (s "model")
        (s "serial")
        (s "firmware")
        (s "streamUri")


foundDecoder : D.Decoder Found
foundDecoder =
    D.map4 Found
        (D.field "host" D.string)
        (D.oneOf [ D.field "port" D.int, D.succeed 80 ])
        (D.maybe (D.field "name" D.string))
        (D.oneOf [ D.field "alreadyAdded" D.bool, D.succeed False ])


update : Msg -> Model -> ( Model, Cmd Msg, Outcome )
update msg m =
    case msg of
        SetName v ->
            ( { m | name = v }, Cmd.none, Stay )

        SetHost v ->
            ( { m | host = v }, Cmd.none, Stay )

        SetPort v ->
            ( { m | port_ = v }, Cmd.none, Stay )

        SetUser v ->
            ( { m | username = v }, Cmd.none, Stay )

        SetPassword v ->
            ( { m | password = v }, Cmd.none, Stay )

        SetProfile v ->
            ( { m | profile = v }, Cmd.none, Stay )

        RunTest ->
            ( { m | testing = True, test = Nothing, error = "" }
            , Api.sendJson "POST"
                "/api/cameras/onvif/test"
                (E.object [ ( "host", E.string (String.trim m.host) ), ( "port", E.int (portNumber m) ), ( "username", E.string (userOf m) ), ( "password", E.string m.password ) ])
                testDecoder
                Tested
            , Stay
            )

        Tested (Ok r) ->
            ( { m | testing = False, test = Just r }, Cmd.none, Stay )

        Tested (Err e) ->
            ( { m | testing = False, test = Just { ok = False, text = Api.errorMessage e, manufacturer = "", model = "", serial = "", firmware = "" } }, Cmd.none, Stay )

        Discover ->
            ( { m | discovering = True, error = "" }, Api.getJson "/api/cameras/onvif/discover" (D.list foundDecoder) Discovered, Stay )

        Discovered (Ok list) ->
            ( { m | discovering = False, found = Just list }, Cmd.none, Stay )

        Discovered (Err e) ->
            ( { m | discovering = False, error = Api.errorMessage e }, Cmd.none, Stay )

        PickFound f ->
            ( { m
                | host = f.host
                , port_ = String.fromInt f.port_
                , name =
                    if m.name == "" then
                        Maybe.withDefault "" f.name

                    else
                        m.name
              }
            , Cmd.none
            , Stay
            )

        Save ->
            if String.trim m.host == "" || m.password == "" then
                ( { m | error = "Camera IP and password are required" }, Cmd.none, Stay )

            else
                let
                    host =
                        String.trim m.host

                    extra =
                        case m.test of
                            Just t ->
                                if t.ok then
                                    [ ( "manufacturer", E.string t.manufacturer ), ( "model", E.string t.model ), ( "serial", E.string t.serial ), ( "firmware", E.string t.firmware ) ]

                                else
                                    []

                            Nothing ->
                                []

                    body =
                        E.object
                            [ ( "name"
                              , E.string
                                    (case String.trim m.name of
                                        "" ->
                                            "Camera " ++ host

                                        n ->
                                            n
                                    )
                              )
                            , ( "type", E.string "intelbras_camera" )
                            , ( "enabled", E.bool True )
                            , ( "connectionInfo"
                              , E.object
                                    ([ ( "type", E.string "onvif" )
                                     , ( "host", E.string host )
                                     , ( "port", E.int (portNumber m) )
                                     , ( "username", E.string (userOf m) )
                                     , ( "password", E.string m.password )
                                     , ( "profile", E.string m.profile )
                                     ]
                                        ++ extra
                                    )
                              )
                            ]
                in
                ( { m | saving = True, error = "" }, Api.sendJson "POST" "/api/devices" body (D.succeed ()) Saved, Stay )

        Saved (Ok _) ->
            ( { m | saving = False }, Cmd.none, Added )

        Saved (Err e) ->
            ( { m | saving = False, error = Api.errorMessage e }, Cmd.none, Stay )

        Cancel ->
            ( m, Cmd.none, Cancelled )


field : String -> Html Msg -> Html Msg
field title control =
    label [ class "dm-field" ] [ span [ class "dm-field-label" ] [ text title ], control ]


view : Model -> Html Msg
view m =
    div [ testid "onvif-form", style "background" "var(--bg-secondary)", style "border" "1px solid var(--border)", style "border-radius" "var(--radius)", style "padding" "16px", style "margin-bottom" "16px" ]
        ([ h3 [ style "margin" "0 0 4px", style "font-size" "15px", style "color" "var(--text-primary)" ] [ text "Add Intelbras / ONVIF camera" ]
         , p [ style "margin" "0 0 12px", style "font-size" "12px", style "color" "var(--text-secondary)" ]
            [ text "Mibo cameras (iM3/iM4/iM5/iM7) stream over RTSP on the LAN. User is ", code [] [ text "admin" ], text "; the password is the one set when the camera was registered in Mibo Smart." ]
         , div [ style "display" "grid", style "grid-template-columns" "repeat(auto-fit, minmax(180px, 1fr))", style "gap" "10px" ]
            [ field "Name" (input [ class "dm-input", value m.name, onInput SetName, placeholder "Quintal", testid "onvif-name-input" ] [])
            , field "Camera IP" (input [ class "dm-input", value m.host, onInput SetHost, placeholder "192.168.86.47", testid "onvif-host-input" ] [])
            , field "ONVIF port" (input [ class "dm-input", value m.port_, onInput SetPort, placeholder "80", testid "onvif-port-input" ] [])
            , field "User" (input [ class "dm-input", value m.username, onInput SetUser, testid "onvif-username-input" ] [])
            , field "Password" (input [ class "dm-input", type_ "password", value m.password, onInput SetPassword, placeholder "Mibo Smart camera password", testid "onvif-password-input" ] [])
            , field "Live stream"
                (select [ class "dm-input", onInput SetProfile, testid "onvif-profile-select" ]
                    [ option [ value "sub", selected (m.profile == "sub") ] [ text "Sub stream (light, recommended)" ]
                    , option [ value "main", selected (m.profile == "main") ] [ text "Main stream (full resolution)" ]
                    ]
                )
            ]
         ]
            ++ (case m.test of
                    Just t ->
                        let
                            ( bg, border, color ) =
                                if t.ok then
                                    ( "rgba(34,197,94,0.1)", "1px solid rgba(34,197,94,0.3)", "#22c55e" )

                                else
                                    ( "rgba(239,68,68,0.1)", "1px solid rgba(239,68,68,0.3)", "#ef4444" )
                        in
                        [ div
                            [ testid "onvif-test-result"
                            , Html.Attributes.attribute "data-status"
                                (if t.ok then
                                    "ok"

                                 else
                                    "fail"
                                )
                            , style "margin-top" "10px"
                            , style "padding" "8px 12px"
                            , style "border-radius" "8px"
                            , style "font-size" "12px"
                            , style "background" bg
                            , style "border" border
                            , style "color" color
                            , style "word-break" "break-all"
                            ]
                            [ text
                                ((if t.ok then
                                    "✓ "

                                  else
                                    "✗ "
                                 )
                                    ++ t.text
                                )
                            ]
                        ]

                    Nothing ->
                        []
               )
            ++ (case m.found of
                    Just list ->
                        [ div [ testid "onvif-discovered", style "margin-top" "10px", style "font-size" "12px", style "color" "var(--text-secondary)" ]
                            (if List.isEmpty list then
                                [ span [] [ text "No camera answered on this network (discovery does not cross routers — type the IP instead)." ] ]

                             else
                                List.map
                                    (\f ->
                                        button [ class "dm-btn dm-btn-sm", style "margin-right" "6px", style "margin-bottom" "6px", disabled f.alreadyAdded, onClick (PickFound f) ]
                                            [ text
                                                (Maybe.withDefault "camera" f.name
                                                    ++ " · "
                                                    ++ f.host
                                                    ++ (if f.alreadyAdded then
                                                            " (added)"

                                                        else
                                                            ""
                                                       )
                                                )
                                            ]
                                    )
                                    list
                            )
                        ]

                    Nothing ->
                        []
               )
            ++ (if m.error /= "" then
                    [ div [ style "margin-top" "10px", style "font-size" "12px", style "color" "#ef4444", testid "onvif-form-error" ] [ text m.error ] ]

                else
                    []
               )
            ++ [ div [ style "display" "flex", style "gap" "8px", style "margin-top" "12px", style "flex-wrap" "wrap" ]
                    [ button [ class "dm-btn", onClick RunTest, disabled (m.testing || String.trim m.host == "" || m.password == ""), testid "onvif-test-btn" ]
                        [ text
                            (if m.testing then
                                "Testing…"

                             else
                                "Test connection"
                            )
                        ]
                    , button [ class "dm-btn", onClick Discover, disabled m.discovering, testid "onvif-discover-btn" ]
                        [ text
                            (if m.discovering then
                                "Searching…"

                             else
                                "Find on LAN"
                            )
                        ]
                    , span [ style "flex" "1" ] []
                    , button [ class "dm-btn", onClick Cancel, testid "onvif-cancel-btn" ] [ text "Cancel" ]
                    , button [ class "dm-btn dm-btn-primary", onClick Save, disabled m.saving, testid "onvif-save-btn" ]
                        [ text
                            (if m.saving then
                                "Adding…"

                             else
                                "Add camera"
                            )
                        ]
                    ]
               ]
        )
