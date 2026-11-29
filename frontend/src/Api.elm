module Api exposing
    ( Device
    , LiveConfig
    , Readings
    , Reading
    , ReadingBatch
    , batchDecoder
    , deviceDecoder
    , devicesDecoder
    , errorMessage
    , getDevices
    , getJson
    , getLatest
    , getLiveConfig
    , latestDecoder
    , mergeBatch
    , mergeLatest
    , metaFloat
    , metaString
    , connString
    , metric
    , request
    , sendJson
    )

{-| HTTP calls and the shapes shared by every page.
-}

import Dict exposing (Dict)
import Http
import Json.Decode as D
import Json.Encode as E


type alias Device =
    { id : String
    , name : String
    , kind : String
    , connectionInfo : D.Value
    , enabled : Bool
    , lastSeen : Maybe Int
    , metadata : D.Value
    }


deviceDecoder : D.Decoder Device
deviceDecoder =
    D.map7 Device
        (D.field "id" D.string)
        (D.field "name" D.string)
        (D.field "type" D.string)
        (D.oneOf [ D.field "connectionInfo" D.value, D.succeed (E.object []) ])
        (D.oneOf [ D.field "enabled" D.bool, D.succeed True ])
        (D.maybe (D.field "lastSeen" D.int))
        (D.oneOf [ D.field "metadata" D.value, D.succeed E.null ])


devicesDecoder : D.Decoder (List Device)
devicesDecoder =
    D.list deviceDecoder


metaString : List String -> Device -> Maybe String
metaString path d =
    D.decodeValue (D.at path D.string) d.metadata |> Result.toMaybe


metaFloat : List String -> Device -> Maybe Float
metaFloat path d =
    D.decodeValue (D.at path D.float) d.metadata |> Result.toMaybe


connString : String -> Device -> Maybe String
connString field d =
    D.decodeValue (D.field field D.string) d.connectionInfo |> Result.toMaybe


type alias Reading =
    { value : Float
    , unit : Maybe String
    , timestamp : Int
    }


{-| deviceId → metric → latest reading
-}
type alias Readings =
    Dict String (Dict String Reading)


metric : String -> String -> Readings -> Maybe Reading
metric deviceId name readings =
    Dict.get deviceId readings |> Maybe.andThen (Dict.get name)


latestDecoder : D.Decoder Readings
latestDecoder =
    D.dict
        (D.dict
            (D.map3 Reading
                (D.field "value" D.float)
                (D.maybe (D.field "unit" D.string))
                (D.oneOf [ D.field "timestamp" D.int, D.succeed 0 ])
            )
        )


type alias ReadingBatch =
    { deviceId : String
    , timestamp : Int
    , readings : List ( String, Float, Maybe String )
    }


batchDecoder : D.Decoder ReadingBatch
batchDecoder =
    D.map3 ReadingBatch
        (D.field "deviceId" D.string)
        (D.field "timestamp" D.int)
        (D.field "readings"
            (D.list
                (D.map3 (\a b c -> ( a, b, c ))
                    (D.field "metricName" D.string)
                    (D.field "value" D.float)
                    (D.maybe (D.field "unit" D.string))
                )
            )
        )


{-| A polled snapshot only overwrites what is not newer.
-}
mergeLatest : Readings -> Readings -> Readings
mergeLatest incoming current =
    Dict.foldl
        (\deviceId metrics acc ->
            Dict.update deviceId
                (\existing ->
                    let
                        base =
                            Maybe.withDefault Dict.empty existing
                    in
                    Just
                        (Dict.foldl
                            (\name r inner ->
                                case Dict.get name inner of
                                    Just old ->
                                        if r.timestamp >= old.timestamp then
                                            Dict.insert name r inner

                                        else
                                            inner

                                    Nothing ->
                                        Dict.insert name r inner
                            )
                            base
                            metrics
                        )
                )
                acc
        )
        current
        incoming


{-| A live batch (NunDB) merged in the same way.
-}
mergeBatch : ReadingBatch -> Readings -> Readings
mergeBatch b current =
    let
        asLatest =
            Dict.singleton b.deviceId
                (b.readings
                    |> List.map (\( n, v, u ) -> ( n, { value = v, unit = u, timestamp = b.timestamp } ))
                    |> Dict.fromList
                )
    in
    mergeLatest asLatest current


type alias LiveConfig =
    { url : String
    , db : String
    , readUser : String
    , readPwd : String
    , prefix : String
    }


getLiveConfig : (Result Http.Error LiveConfig -> msg) -> Cmd msg
getLiveConfig toMsg =
    getJson "/api/live/config"
        (D.map5 LiveConfig
            (D.field "url" D.string)
            (D.field "db" D.string)
            (D.field "readUser" D.string)
            (D.field "readPwd" D.string)
            (D.field "prefix" D.string)
        )
        toMsg


getDevices : (Result Http.Error (List Device) -> msg) -> Cmd msg
getDevices toMsg =
    getJson "/api/devices" devicesDecoder toMsg


getLatest : (Result Http.Error Readings -> msg) -> Cmd msg
getLatest toMsg =
    getJson "/api/readings/latest" latestDecoder toMsg


getJson : String -> D.Decoder a -> (Result Http.Error a -> msg) -> Cmd msg
getJson url decoder toMsg =
    request "GET" url Http.emptyBody decoder toMsg


sendJson : String -> String -> E.Value -> D.Decoder a -> (Result Http.Error a -> msg) -> Cmd msg
sendJson method url body decoder toMsg =
    request method url (Http.jsonBody body) decoder toMsg


{-| Errors carry the server's `{error}` message when there is one.
-}
request : String -> String -> Http.Body -> D.Decoder a -> (Result Http.Error a -> msg) -> Cmd msg
request method url body decoder toMsg =
    Http.request
        { method = method
        , headers = []
        , url = url
        , body = body
        , expect =
            Http.expectStringResponse toMsg
                (\resp ->
                    case resp of
                        Http.GoodStatus_ _ text ->
                            let
                                source =
                                    if String.isEmpty (String.trim text) then
                                        "null"

                                    else
                                        text
                            in
                            D.decodeString decoder source |> Result.mapError (D.errorToString >> Http.BadBody)

                        Http.BadStatus_ meta text ->
                            case D.decodeString (D.field "error" D.string) text of
                                Ok m ->
                                    Err (Http.BadBody m)

                                Err _ ->
                                    Err (Http.BadStatus meta.statusCode)

                        Http.Timeout_ ->
                            Err Http.Timeout

                        Http.NetworkError_ ->
                            Err Http.NetworkError

                        Http.BadUrl_ u ->
                            Err (Http.BadUrl u)
                )
        , timeout = Just 30000
        , tracker = Nothing
        }


errorMessage : Http.Error -> String
errorMessage e =
    case e of
        Http.BadBody m ->
            m

        Http.BadStatus s ->
            "HTTP " ++ String.fromInt s

        Http.Timeout ->
            "Request timed out"

        Http.NetworkError ->
            "Network error"

        Http.BadUrl u ->
            "Bad URL " ++ u
