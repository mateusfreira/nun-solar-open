module GadgetLayoutTest exposing (suite)

import Expect
import Pages.Central.Layout as L
import Test exposing (Test, describe, test)


sameSet : List String -> List String -> Expect.Expectation
sameSet a b =
    Expect.equal (List.sort a) (List.sort b)


suite : Test
suite =
    describe "gadget-layout"
        [ describe "normalizeOrder"
            [ test "returns the default order for garbage/empty input" <|
                \_ ->
                    Expect.all
                        [ \_ -> L.decodeOrder Nothing |> Expect.equal L.defaultOrder
                        , \_ -> L.decodeOrder (Just "\"nope\"") |> Expect.equal L.defaultOrder
                        , \_ -> L.normalizeOrder [] |> Expect.equal L.defaultOrder
                        ]
                        ()
            , test "drops unknown keys and appends newly-added gadgets in canonical order" <|
                \_ ->
                    let
                        out =
                            L.normalizeOrder [ "quality", "kpi", "bogus" ]
                    in
                    Expect.all
                        [ \o -> List.take 2 o |> Expect.equal [ "quality", "kpi" ]
                        , \o -> sameSet o L.defaultOrder
                        , \o -> List.member "bogus" o |> Expect.equal False
                        ]
                        out
            , test "dedupes repeated keys" <|
                \_ -> L.normalizeOrder [ "kpi", "kpi", "map" ] |> sameSet L.defaultOrder
            ]
        , describe "reorder"
            (let
                order =
                    [ "kpi", "map", "weather", "energy" ]
             in
             [ test "moves a gadget down onto a later target (lands after it)" <|
                \_ -> L.reorder order "kpi" "weather" |> Expect.equal [ "map", "weather", "kpi", "energy" ]
             , test "moves a gadget up onto an earlier target (lands before it)" <|
                \_ -> L.reorder order "energy" "map" |> Expect.equal [ "kpi", "energy", "map", "weather" ]
             , test "is a no-op onto itself or with unknown keys" <|
                \_ -> ( L.reorder order "kpi" "kpi", L.reorder order "kpi" "ghost" ) |> Expect.equal ( order, order )
             , test "preserves the full set" <|
                \_ -> L.reorder order "kpi" "energy" |> sameSet order
             ]
            )
        , describe "moveBy"
            (let
                order =
                    [ "kpi", "map", "weather" ]
             in
             [ test "moves up and down" <|
                \_ -> ( L.moveBy order "map" -1, L.moveBy order "map" 1 ) |> Expect.equal ( [ "map", "kpi", "weather" ], [ "kpi", "weather", "map" ] )
             , test "clamps at the ends" <|
                \_ -> ( L.moveBy order "kpi" -1, L.moveBy order "weather" 1 ) |> Expect.equal ( order, order )
             ]
            )
        , describe "persistence"
            [ test "round-trips through storage JSON" <|
                \_ ->
                    let
                        custom =
                            [ "quality", "map", "kpi", "weather", "energy", "health", "controls", "climate", "car" ]
                    in
                    L.decodeOrder (Just (L.encodeOrder custom)) |> Expect.equal custom
            , test "normalizes a stored order that predates a new gadget" <|
                \_ ->
                    let
                        out =
                            L.decodeOrder (Just "[\"map\",\"kpi\"]")
                    in
                    Expect.all [ \o -> List.take 2 o |> Expect.equal [ "map", "kpi" ], \o -> sameSet o L.defaultOrder ] out
            , test "falls back to default on bad JSON" <|
                \_ -> L.decodeOrder (Just "not json") |> Expect.equal L.defaultOrder
            ]
        , test "every default key has a positive span" <|
            \_ -> List.all (\k -> L.span k > 0) L.defaultOrder |> Expect.equal True
        ]
