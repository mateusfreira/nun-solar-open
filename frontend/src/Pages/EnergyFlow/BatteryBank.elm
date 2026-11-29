module Pages.EnergyFlow.BatteryBank exposing
    ( Branch
    , Config
    , Coverage
    , Member
    , coverage
    , protectionFlags
    , readConfig
    )

{-| A battery bank as it is wired (`metadata.bank` of a `battery_bank` device):
parallel branches, each one battery or several in series. Some batteries can be
read (they have a BMS NunSolar talks to), the rest cannot.
-}

import Bitwise
import Json.Decode as D


type alias Member =
    { ah : Float, deviceId : Maybe String, label : Maybe String }


type alias Branch =
    { label : Maybe String, series : List Member }


type alias Config =
    { nominalVoltage : Maybe Float, branches : List Branch }


type alias Coverage =
    { batteries : Int
    , monitored : Int
    , branches : Int
    , monitoredBranches : Int
    , totalAh : Float
    , monitoredAh : Float
    }


nonEmptyString : D.Decoder (Maybe String)
nonEmptyString =
    D.oneOf
        [ D.string
            |> D.map
                (\s ->
                    if s == "" then
                        Nothing

                    else
                        Just s
                )
        , D.succeed Nothing
        ]


optionalField : String -> D.Decoder (Maybe a) -> D.Decoder (Maybe a)
optionalField name dec =
    D.oneOf [ D.field name dec, D.succeed Nothing ]


memberDecoder : D.Decoder (Maybe Member)
memberDecoder =
    D.map3
        (\ah dev label ->
            case ah of
                Just a ->
                    if a > 0 then
                        Just { ah = a, deviceId = dev, label = label }

                    else
                        Nothing

                Nothing ->
                    Nothing
        )
        (optionalField "ah" (D.maybe D.float))
        (optionalField "deviceId" nonEmptyString)
        (optionalField "label" nonEmptyString)


branchDecoder : D.Decoder (Maybe Branch)
branchDecoder =
    D.map2
        (\series label ->
            case series of
                Just ms ->
                    if List.isEmpty ms || List.any ((==) Nothing) ms then
                        Nothing

                    else
                        Just { label = label, series = List.filterMap identity ms }

                Nothing ->
                    Nothing
        )
        (optionalField "series" (D.maybe (D.list (D.oneOf [ memberDecoder, D.succeed Nothing ]))))
        (optionalField "label" nonEmptyString)


{-| `metadata` → a checked bank config, or Nothing when it does not describe one.
-}
readConfig : D.Value -> Maybe Config
readConfig metadata =
    let
        dec =
            D.field "bank"
                (D.map2
                    (\branches nominal ->
                        case branches of
                            Just bs ->
                                if List.isEmpty bs || List.any ((==) Nothing) bs then
                                    Nothing

                                else
                                    Just
                                        { branches = List.filterMap identity bs
                                        , nominalVoltage =
                                            nominal
                                                |> Maybe.andThen
                                                    (\n ->
                                                        if n > 0 then
                                                            Just n

                                                        else
                                                            Nothing
                                                    )
                                        }

                            Nothing ->
                                Nothing
                    )
                    (optionalField "branches" (D.maybe (D.list (D.oneOf [ branchDecoder, D.succeed Nothing ]))))
                    (optionalField "nominalVoltage" (D.maybe D.float))
                )
    in
    D.decodeValue dec metadata |> Result.toMaybe |> Maybe.andThen identity


branchAh : Branch -> Float
branchAh b =
    b.series |> List.map .ah |> List.minimum |> Maybe.withDefault 0


coverage : Config -> Coverage
coverage cfg =
    let
        monitoredBranches =
            List.filter (\b -> List.any (\m -> m.deviceId /= Nothing) b.series) cfg.branches
    in
    { batteries = cfg.branches |> List.map (.series >> List.length) |> List.sum
    , monitored = cfg.branches |> List.map (\b -> b.series |> List.filter (\m -> m.deviceId /= Nothing) |> List.length) |> List.sum
    , branches = List.length cfg.branches
    , monitoredBranches = List.length monitoredBranches
    , totalAh = cfg.branches |> List.map branchAh |> List.sum
    , monitoredAh = monitoredBranches |> List.map branchAh |> List.sum
    }


flags : List ( Int, String, String )
flags =
    [ ( 0, "cellOvervoltage", "cell over-voltage" )
    , ( 1, "cellUndervoltage", "cell under-voltage" )
    , ( 2, "packOvervoltage", "pack over-voltage" )
    , ( 3, "packUndervoltage", "pack under-voltage" )
    , ( 4, "chargeOverTemp", "too hot to charge" )
    , ( 5, "chargeUnderTemp", "too cold to charge" )
    , ( 6, "dischargeOverTemp", "too hot to discharge" )
    , ( 7, "dischargeUnderTemp", "too cold to discharge" )
    , ( 8, "chargeOvercurrent", "charge over-current" )
    , ( 9, "dischargeOvercurrent", "discharge over-current" )
    , ( 10, "shortCircuit", "short circuit" )
    , ( 11, "frontEndError", "BMS chip error" )
    , ( 12, "softwareLock", "switched off in the BMS app" )
    ]


{-| The JBD protection flags raised in `bits`, in bit order: (key, English label).
-}
protectionFlags : Maybe Float -> List ( String, String )
protectionFlags bits =
    let
        value =
            bits |> Maybe.map truncate |> Maybe.withDefault 0
    in
    List.range 0 15
        |> List.filterMap
            (\bit ->
                if Bitwise.and value (Bitwise.shiftLeftBy bit 1) == 0 then
                    Nothing

                else
                    case List.filter (\( b, _, _ ) -> b == bit) flags of
                        ( _, key, label ) :: _ ->
                            Just ( key, label )

                        [] ->
                            Just ( "bit" ++ String.fromInt bit, "protection bit " ++ String.fromInt bit )
            )
