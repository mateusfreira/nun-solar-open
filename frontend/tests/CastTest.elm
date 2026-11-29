module CastTest exposing (suite)

-- What the TV page reads from GET /api/cast (the server's reply shape).

import Expect
import Json.Decode as D
import Pages.TvCast.Cast as Cast
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Cast overview"
        [ test "reads the TVs and the address" <|
            \_ ->
                D.decodeString Cast.overviewDecoder
                    """{"pageUrl":"http://192.168.1.128:3001/tv?lang=pt-BR","baseUrl":"http://192.168.1.128:3001","baseUrlSource":"setting",
                        "devices":[{"id":"bedroom","name":"Quarto casal","host":"192.168.86.45","model":"Chromecast","state":"busy","app":"Netflix"}],
                        "subnets":["192.168.86"]}"""
                    |> Result.map (\o -> ( o.pageUrl, o.devices |> List.map (\d -> ( d.id, d.state, d.app )), o.subnets ))
                    |> Expect.equal (Ok ( Just "http://192.168.1.128:3001/tv?lang=pt-BR", [ ( "bedroom", "busy", Just "Netflix" ) ], [ "192.168.86" ] ))
        , test "no address yet" <|
            \_ ->
                D.decodeString Cast.overviewDecoder """{"pageUrl":null,"baseUrl":"","baseUrlSource":"none","devices":[],"subnets":[]}"""
                    |> Result.map (\o -> ( o.pageUrl, o.baseUrlSource ))
                    |> Expect.equal (Ok ( Nothing, "none" ))
        ]
