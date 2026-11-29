module Pages.Central.Layout exposing
    ( allKeys
    , decodeOrder
    , defaultOrder
    , encodeOrder
    , moveBy
    , normalizeOrder
    , reorder
    , span
    , storageKey
    , title
    )

{-| Pure layout logic for the Central Dashboard's draggable gadgets
(port of gadget-layout.ts). Keys: kpi, map, weather, energy, health,
controls, climate, car, quality.
-}

import Json.Decode as D
import Json.Encode as E


storageKey : String
storageKey =
    "central-dashboard-layout"


defaultOrder : List String
defaultOrder =
    [ "kpi", "map", "weather", "energy", "health", "controls", "climate", "car", "quality" ]


allKeys : List String
allKeys =
    defaultOrder


title : String -> String
title key =
    case key of
        "kpi" ->
            "Key metrics"

        "map" ->
            "Property map"

        "weather" ->
            "Weather & sky"

        "energy" ->
            "Energy balance"

        "health" ->
            "Device health"

        "controls" ->
            "Controls"

        "climate" ->
            "Air conditioning"

        "car" ->
            "Car"

        "quality" ->
            "Water quality"

        _ ->
            key


{-| Column span on the 6-col grid (full row = 6).
-}
span : String -> Int
span key =
    case key of
        "map" ->
            4

        "weather" ->
            2

        "energy" ->
            2

        "health" ->
            2

        _ ->
            6


{-| Sanitize a stored order: drop unknown keys and repeats, append newly-added gadgets.
-}
normalizeOrder : List String -> List String
normalizeOrder order =
    let
        deduped =
            List.foldl
                (\k acc ->
                    if List.member k allKeys && not (List.member k acc) then
                        acc ++ [ k ]

                    else
                        acc
                )
                []
                order
    in
    deduped ++ List.filter (\k -> not (List.member k deduped)) defaultOrder


indexOf : String -> List String -> Maybe Int
indexOf key list =
    list
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, k ) -> k == key)
        |> List.head
        |> Maybe.map Tuple.first


insertAt : Int -> a -> List a -> List a
insertAt i x list =
    List.take i list ++ (x :: List.drop i list)


{-| Drop `key` onto `target`: down-moves land after the target, up-moves before it.
-}
reorder : List String -> String -> String -> List String
reorder order key target =
    if key == target then
        order

    else
        case ( indexOf key order, indexOf target order ) of
            ( Just from, Just to ) ->
                let
                    next =
                        List.filter (\k -> k /= key) order

                    at =
                        Maybe.withDefault 0 (indexOf target next)
                            + (if from < to then
                                1

                               else
                                0
                              )
                in
                insertAt at key next

            _ ->
                order


{-| Move a gadget up (-1) or down (+1); clamps at the ends.
-}
moveBy : List String -> String -> Int -> List String
moveBy order key delta =
    case indexOf key order of
        Just from ->
            let
                to =
                    clamp 0 (List.length order - 1) (from + delta)
            in
            if to == from then
                order

            else
                insertAt to key (List.filter (\k -> k /= key) order)

        Nothing ->
            order


{-| A stored JSON string (or nothing) → a usable order.
-}
decodeOrder : Maybe String -> List String
decodeOrder stored =
    case stored |> Maybe.map (D.decodeString (D.list D.value)) of
        Just (Ok items) ->
            items
                |> List.filterMap (D.decodeValue D.string >> Result.toMaybe)
                |> normalizeOrder

        _ ->
            defaultOrder


encodeOrder : List String -> String
encodeOrder order =
    E.encode 0 (E.list E.string order)
