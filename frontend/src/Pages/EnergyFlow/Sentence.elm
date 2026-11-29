module Pages.EnergyFlow.Sentence exposing (RuntimeAnswer, T, describe, runtimeWords, when)

{-| The words the Energy Flow page uses for what the system is doing now and
for "how long can we last?".
-}

import Pages.EnergyFlow.Fmt as Fmt
import Pages.EnergyFlow.FlowModel as FM exposing (BatteryState(..), FlowModel)
import Pages.EnergyFlow.LocalTime as LocalTime
import Pages.EnergyFlow.Storage exposing (StorageRuntime)
import Time


type alias T =
    String -> List ( String, String ) -> String


{-| "today 14:00", "tomorrow 07:00 AM", "Monday 13:00", "Nov 29 08:00"
-}
when : T -> String -> Time.Zone -> Int -> Int -> String
when t locale zone ts now =
    let
        day =
            if LocalTime.sameDay zone ts now then
                t "energyflow.time.today" []

            else if LocalTime.sameDay zone ts (now + 86400000) then
                t "energyflow.time.tomorrow" []

            else if abs (now - ts) > 6 * 86400000 then
                LocalTime.shortDate locale zone ts

            else
                LocalTime.weekdayLong locale zone ts
    in
    day ++ " " ++ LocalTime.timeStr locale zone ts


{-| One sentence saying what the system is doing right now.
-}
describe : T -> FlowModel -> StorageRuntime -> Int -> String
describe t m s now =
    let
        sun =
            m.sunToFelicity + m.sunToSrne

        soc =
            Fmt.pct
                (case s.banks.main |> Maybe.andThen .socPct of
                    Just v ->
                        Just v

                    Nothing ->
                        m.felicity.soc
                )

        parts =
            List.filterMap identity
                [ Just
                    (if sun > 20 then
                        t "energyflow.sentence.sun" [ ( "w", Fmt.watts sun ) ]

                     else
                        t "energyflow.sentence.nosun" []
                    )
                , case m.felicity.batteryState of
                    Discharging ->
                        Just (t "energyflow.sentence.onBattery" [ ( "soc", soc ) ])

                    Charging ->
                        Just (t "energyflow.sentence.charging" [ ( "soc", soc ) ])

                    Idle ->
                        Nothing
                , if m.ecoflow.batteryState == Discharging then
                    Just (t "energyflow.sentence.ecoDischarging" [])

                  else
                    Nothing
                , if m.felicityToPlug24 > FM.idleWatts then
                    Just (t "energyflow.sentence.charging24" [])

                  else
                    Nothing
                ]

        line =
            String.join " · " parts ++ "."
    in
    case s.sim of
        Just sim ->
            line
                ++ " "
                ++ (case sim.houseOutAt of
                        Just out ->
                            t "energyflow.sentence.lasts" [ ( "d", Fmt.fmtDuration (out - now) ) ]

                        Nothing ->
                            t "energyflow.sentence.enough" []
                   )

        Nothing ->
            line


type alias RuntimeAnswer =
    { big : String, small : String, ok : Bool }


{-| "How long can we last?" for the house and for the network; Nothing while
the usage profile is still loading.
-}
runtimeWords : T -> String -> Time.Zone -> StorageRuntime -> Int -> Maybe { house : RuntimeAnswer, network : RuntimeAnswer }
runtimeWords t locale zone s now =
    s.sim
        |> Maybe.map
            (\sim ->
                let
                    days =
                        Fmt.jsNum (toFloat sim.hours / 24)

                    house =
                        case sim.houseOutAt of
                            Just out ->
                                { big = t "energyflow.runtime.until" [ ( "when", when t locale zone out now ) ], small = t "energyflow.runtime.fromNow" [ ( "d", Fmt.fmtDuration (out - now) ) ], ok = False }

                            Nothing ->
                                { big = t "energyflow.runtime.wontRunOut" []
                                , small =
                                    case sim.mainFullAt of
                                        Just full ->
                                            t "energyflow.runtime.fullAgain" [ ( "when", when t locale zone full now ) ]

                                        Nothing ->
                                            t "energyflow.runtime.notInDays" [ ( "n", days ) ]
                                , ok = True
                                }

                    network =
                        case sim.networkOutAt of
                            Just out ->
                                { big = t "energyflow.runtime.until" [ ( "when", when t locale zone out now ) ], small = t "energyflow.runtime.fromNow" [ ( "d", Fmt.fmtDuration (out - now) ) ], ok = False }

                            Nothing ->
                                { big = t "energyflow.runtime.wontRunOut" []
                                , small =
                                    if sim.houseOutAt /= Nothing then
                                        t "energyflow.runtime.networkKeepsGoing" []

                                    else
                                        t "energyflow.runtime.notInDays" [ ( "n", days ) ]
                                , ok = True
                                }
                in
                { house = house, network = network }
            )
