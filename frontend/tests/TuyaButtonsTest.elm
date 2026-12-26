module TuyaButtonsTest exposing (suite)

import Expect
import Json.Decode as D
import Json.Encode as E
import Pages.Devices.Discovery as Discovery
import Pages.Devices.Form as Form
import Test exposing (Test, describe, test)


{-| "Lab lights" is a 6-button Zigbee switch: the Tuya list gives one row per button.
-}
labThree : String
labThree =
    """{"tuyaDeviceId":"eba09b","name":"Lab lights 3","category":"kg","categoryName":"Switch","productName":"INT NEO 8 Zigbee",
        "online":true,"ip":"","localKey":"k","suggestedType":"tuya_switch","alreadyAdded":false,
        "switchCode":"switch_13","button":3,"buttons":6,"viaGateway":true}"""


plain : String
plain =
    """{"tuyaDeviceId":"eb11","name":"Luzes lago","category":"kg","categoryName":"Switch","productName":"INT NEO 1",
        "online":false,"ip":"168.196.18.31","localKey":"k2","suggestedType":"tuya_switch","alreadyAdded":true}"""


decode : String -> Result D.Error Discovery.TuyaFound
decode =
    D.decodeString Discovery.tuyaDecoder


suite : Test
suite =
    describe "Tuya switch with several buttons"
        [ test "a row of the list knows which button it is" <|
            \_ ->
                decode labThree
                    |> Result.map (\d -> ( ( d.switchCode, d.button, d.buttons ), ( d.viaGateway, d.category, d.ip ) ))
                    |> Expect.equal (Ok ( ( "switch_13", 3, 6 ), ( True, "kg", "" ) ))
        , test "an ordinary device has no button" <|
            \_ ->
                decode plain
                    |> Result.map (\d -> ( ( d.switchCode, d.button, d.buttons ), ( d.viaGateway, d.alreadyAdded ) ))
                    |> Expect.equal (Ok ( ( "", 0, 0 ), ( False, True ) ))
        , test "the buttons of one switch are different rows" <|
            \_ ->
                Result.map2 (\a b -> ( Discovery.tuyaKey a, Discovery.tuyaKey { a | switchCode = "switch_14" }, Discovery.tuyaKey b )) (decode labThree) (decode plain)
                    |> Expect.equal (Ok ( "eba09b#switch_13", "eba09b#switch_14", "eb11#" ))
        , test "the line under the name says which button and how it is reached" <|
            \_ ->
                Result.map2 (\a b -> ( Discovery.tuyaMeta a, Discovery.tuyaMeta b )) (decode labThree) (decode plain)
                    |> Expect.equal
                        (Ok
                            ( "INT NEO 8 Zigbee · Button 3 of 6 · ID: eba09b / Zigbee, read through the Tuya cloud / Key: fetched"
                            , "INT NEO 1 · ID: eb11 / IP: 168.196.18.31 / Key: fetched (offline)"
                            )
                        )
        , test "adding a button sends its code; an ordinary device is sent as before" <|
            \_ ->
                Result.map2 (\a b -> ( E.encode 0 (Discovery.tuyaAddBody a), E.encode 0 (Discovery.tuyaAddBody b) )) (decode labThree) (decode plain)
                    |> Expect.equal
                        (Ok
                            ( """{"tuyaDeviceId":"eba09b","name":"Lab lights 3","type":"tuya_switch","localKey":"k","category":"kg","switchCode":"switch_13"}"""
                            , """{"tuyaDeviceId":"eb11","name":"Luzes lago","type":"tuya_switch","localKey":"k2","ip":"168.196.18.31","category":"kg"}"""
                            )
                        )
        , test "the edit form shows the button, and saves only what it shows (the server keeps the button)" <|
            \_ ->
                let
                    device =
                        { id = "lab-3"
                        , name = "Lab lights 3"
                        , kind = "tuya_switch"
                        , connectionInfo = E.object [ ( "type", E.string "tuya_cloud" ), ( "deviceId", E.string "eba09b" ), ( "category", E.string "kg" ), ( "switchCode", E.string "switch_13" ) ]
                        , enabled = True
                        , lastSeen = Nothing
                        , metadata = E.null
                        }

                    form =
                        Form.fromDevice device
                in
                ( Form.get "tuya_switchCode" form, E.encode 0 (Form.buildConnectionInfo form) )
                    |> Expect.equal ( "switch_13", """{"type":"tuya_cloud","deviceId":"eba09b"}""" )
        ]
