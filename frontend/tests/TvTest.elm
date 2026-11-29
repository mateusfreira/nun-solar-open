module TvTest exposing (suite)

-- The TV dashboard's maths, ported from the original dashboard's
-- components/energyflow/__tests__/{runtime,flow-model-srne}.test.ts.

import Api exposing (Device)
import Dict
import Expect
import Json.Encode as E
import Pages.Tv.Clock as Clock
import Pages.Tv.Flow as Flow
import Pages.Tv.Storage as Storage
import Test exposing (Test, describe, test)
import Time
import TimeZone


zone : Time.Zone
zone =
    TimeZone.america__sao_paulo ()


at : String -> Int
at s =
    Clock.parseLocal zone s |> Maybe.withDefault 0


flat : Float -> List Float
flat w =
    List.repeat 24 w


base =
    { start = at "2026-10-20T20:00:00"
    , main = { capacityWh = 19200, socPct = 50, cutoffPct = 10 }
    , b24 = { capacityWh = 7680, socPct = 100, cutoffPct = 10 }
    , eco = { capacityWh = 2048, socPct = 100, cutoffPct = 5 }
    , mainDemandW = flat 500
    , networkDemandW = flat 0
    , srneSolarW = flat 0
    , mainSolarW = \_ -> 0
    , hours = 72
    , hourOf = Clock.hour zone
    }


hoursFrom : Int -> Maybe Int -> Float
hoursFrom start t =
    toFloat (Maybe.withDefault start t - start) / 3600000


near : Float -> Float -> Float -> Expect.Expectation
near tolerance want got =
    Expect.within (Expect.Absolute tolerance) want got


srneDevices : List Device
srneDevices =
    [ { id = "srne", name = "SRNE Charger", kind = "srne_controller", connectionInfo = E.object [], enabled = True, lastSeen = Nothing, metadata = E.null } ]


srneAt : Int -> List ( String, Float ) -> Api.Readings
srneAt ts values =
    Dict.singleton "srne" (Dict.fromList (List.map (\( k, v ) -> ( k, { value = v, unit = Nothing, timestamp = ts } )) values))


now : Int
now =
    at "2026-11-24T10:30:00"


suite : Test
suite =
    describe "TV dashboard"
        [ describe "runtime simulation"
            [ test "usable energy respects the cut-off" <|
                \_ ->
                    Expect.equal ( round (Storage.usableWh { capacityWh = 19200, socPct = 50, cutoffPct = 10 }), Storage.usableWh { capacityWh = 2048, socPct = 3, cutoffPct = 5 } ) ( 7680, 0 )
            , test "constant 500 W on 19.2 kWh at 50% (10% cut-off), no sun → house out after 15.36 h" <|
                \_ -> near 0.05 15.36 (hoursFrom base.start (Storage.simulate base).houseOutAt)
            , test "solar above demand fills the main bank and reports when it is full" <|
                \_ ->
                    let
                        r =
                            Storage.simulate { base | mainSolarW = \_ -> 2000 }
                    in
                    Expect.all
                        [ \_ -> Expect.equal r.houseOutAt Nothing
                        , \_ -> near 0.5 6.5 (hoursFrom base.start r.mainFullAt)
                        , \_ -> Expect.atMost 19200 (List.maximum (List.map .mainWh r.points) |> Maybe.withDefault 0)
                        ]
                        ()
            , test "after the house goes out the network drains 24V before the EcoFlow" <|
                \_ ->
                    let
                        r =
                            Storage.simulate { base | main = { capacityWh = 19200, socPct = 10, cutoffPct = 10 }, networkDemandW = flat 100, hours = 24 }

                        last =
                            List.reverse r.points |> List.head |> Maybe.map (\p -> ( round p.ecoWh, round p.b24Wh )) |> Maybe.withDefault ( 0, 0 )
                    in
                    Expect.equal ( r.houseOutAt, last, r.networkOutAt ) ( Just base.start, ( 2048, 7680 - 2400 ), Nothing )
            , test "network runs out once both 24V and EcoFlow are at their cut-offs" <|
                \_ ->
                    let
                        r =
                            Storage.simulate
                                { base
                                    | main = { capacityWh = 19200, socPct = 10, cutoffPct = 10 }
                                    , b24 = { capacityWh = 1000, socPct = 20, cutoffPct = 10 }
                                    , eco = { capacityWh = 1000, socPct = 15, cutoffPct = 5 }
                                    , networkDemandW = flat 100
                                }
                    in
                    near 0.05 2 (hoursFrom base.start r.networkOutAt)
            , test "hourly profile averages by hour of day" <|
                \_ ->
                    let
                        d h =
                            at ("2026-10-20T" ++ String.padLeft 2 '0' (String.fromInt h) ++ ":10")

                        p =
                            Storage.hourlyProfile (Clock.hour zone) [ ( d 3, 100 ), ( d 3, 300 ), ( d 4, 50 ) ]

                        get i =
                            p |> List.drop i |> List.head |> Maybe.withDefault -1
                    in
                    Expect.equal ( get 3, get 4, round (get 10) ) ( 200, 50, 150 )
            , test "forecast solar interpolates within the forecast and falls back to the typical day after it" <|
                \_ ->
                    let
                        typical =
                            List.indexedMap (\h _ -> if h == 12 then 999 else 0) (flat 0)

                        fn =
                            Storage.solarFromForecast zone [ ( "2026-10-20 11:00:00", 1000 ), ( "2026-10-20 12:00:00", 2000 ) ] typical
                    in
                    Expect.equal ( round (fn (at "2026-10-20T11:30:00")), fn (at "2026-10-22T12:30:00") ) ( 1500, 999 )
            , test "durations in hours and days" <|
                \_ -> Expect.equal (List.map (\h -> Storage.fmtDuration (h * 3600000)) [ 0, 4, 24, 27 ]) [ "under 1 h", "4 h", "1 d", "1 d 3 h" ]
            ]
        , describe "SRNE health in the flow model"
            [ test "flags the latched BMS-overcharge stop as stuck (breakers, not restart)" <|
                \_ ->
                    (Flow.build (srneAt (now - 60000) [ ( "fault_bits", 67108864 ), ( "battery_voltage", 25.2 ) ]) srneDevices now).srne.health
                        |> Maybe.map (\h -> ( h.state, h.canRestart ))
                        |> Expect.equal (Just ( "stuck", False ))
            , test "flags a BMS cut-off as battery_disconnected" <|
                \_ ->
                    (Flow.build (srneAt (now - 60000) [ ( "fault_bits", 8388608 ), ( "battery_voltage", 2.3 ) ]) srneDevices now).srne.health
                        |> Maybe.map .state
                        |> Expect.equal (Just "battery_disconnected")
            , test "is healthy while charging, and unknown when the data is stale" <|
                \_ ->
                    Expect.equal
                        ( (Flow.build (srneAt (now - 60000) [ ( "fault_bits", 0 ), ( "battery_voltage", 26 ), ( "pv_voltage", 38 ), ( "pv_power", 120 ), ( "charging_state", 2 ) ]) srneDevices now).srne.health |> Maybe.map .state
                        , (Flow.build (srneAt (now - 3600000) [ ( "fault_bits", 67108864 ), ( "battery_voltage", 24.8 ) ]) srneDevices now).srne.health
                        )
                        ( Just "ok", Nothing )
            ]
        , describe "numbers and dates as the browser writes them"
            [ test "toFixed rounds the binary value like JavaScript" <|
                \_ -> Expect.equal (List.map (Flow.toFixed 1) [ 3.05, 2.0, 1.84, 13.056, 0.25 ]) [ "3.0", "2.0", "1.8", "13.1", "0.3" ]
            , test "watts" <|
                \_ -> Expect.equal (List.map Flow.fmt [ 2000, 780, 3050 ]) [ "2.0 kW", "780 W", "3.0 kW" ]
            , test "the TV clock and date, in English and Portuguese" <|
                \_ ->
                    Expect.equal
                        [ Clock.hm24 zone now, Clock.dateLong False zone now, Clock.dateLong True zone now, Clock.timeShort False zone (at "2026-11-24T14:12"), Clock.weekdayShort True zone now ]
                        [ "10:30", "Tuesday, November 24", "terça-feira, 24 de novembro", "02:12 PM", "ter." ]
            , test "a weather time is read in the house's timezone" <|
                \_ -> Expect.equal (Clock.parseLocal zone "2026-11-24T18:17" |> Maybe.map (Clock.hm24 zone)) (Just "18:17")
            ]
        ]
