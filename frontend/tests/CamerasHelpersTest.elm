module CamerasHelpersTest exposing (suite)

import Expect
import Json.Decode as D
import Pages.Cameras.Helpers as H
import Test exposing (Test, describe, test)


decode : String -> H.CameraEvent
decode json =
    case D.decodeString H.eventDecoder json of
        Ok e ->
            e

        Err err ->
            Debug.todo (D.errorToString err)


suite : Test
suite =
    describe "Cameras helpers"
        [ test "Nest and ONVIF event types get their labels" <|
            \_ ->
                [ decode """{"id":"a","deviceId":"d","eventType":"sdm.devices.events.CameraPerson.Person","timestamp":1}"""
                , decode """{"id":"b","deviceId":"d","eventType":"onvif.motion","timestamp":1,"mediaType":null}"""
                , decode """{"id":"c","deviceId":"d","eventType":"motion","timestamp":1}"""
                ]
                    |> List.map H.eventLabel
                    |> Expect.equal [ "Person", "Motion", "Event" ]
        , test "a counter run shows the counter name and its value" <|
            \_ ->
                decode """{"id":"ev-1","deviceId":"cam","eventType":"counter.egg_count","timestamp":1,"metadata":{"counterName":"🥚 Egg count","value":4,"published":true}}"""
                    |> H.eventLabel
                    |> Expect.equal "🥚 Egg count: 4"
        , test "an unpublished count says so; a missing name falls back to the metric" <|
            \_ ->
                decode """{"id":"e","deviceId":"cam","eventType":"counter.egg_count","timestamp":1,"metadata":{"value":2,"published":false}}"""
                    |> H.eventLabel
                    |> Expect.equal "egg_count: 2 (unpublished)"
        , test "time ago" <|
            \_ ->
                List.map (H.timeAgo 100000000) [ 100000000 - 10000, 100000000 - 120000, 100000000 - 7200000, 100000000 - 2 * 86400000 ]
                    |> Expect.equal [ "just now", "2m ago", "2h ago", "2d ago" ]
        , test "metric names from counter names" <|
            \_ ->
                List.map H.slug [ "Chickens inside", "🥚 Egg count", "Galinhas no poleiro (manhã)", "3 ovos" ]
                    |> Expect.equal [ "chickens_inside", "egg_count", "galinhas_no_poleiro_manha", "ovos" ]
        ]
