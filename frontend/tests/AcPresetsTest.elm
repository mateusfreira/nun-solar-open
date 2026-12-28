module AcPresetsTest exposing (suite)

import Expect
import Pages.Central.AcPresets as P
import Test exposing (Test, describe, test)


def : List P.Preset
def =
    [ { name = "Work", temp = 22 }, { name = "Sleep", temp = 16 } ]


suite : Test
suite =
    describe "AC presets"
        [ test "a typed temperature: whole degrees in range only" <|
            \_ ->
                List.map P.parseTemp [ "22", " 21,6 ", "16", "31", "15", "32", "", "abc", "21.4" ]
                    |> Expect.equal [ Just 22, Just 22, Just 16, Just 31, Nothing, Nothing, Nothing, Nothing, Just 21 ]
        , test "clamps to what the ACs accept" <|
            \_ -> List.map P.clampTemp [ 10, 40, 23.4 ] |> Expect.equal [ 16, 31, 23 ]
        , test "the defaults when none stored or the value is broken" <|
            \_ ->
                List.map (\raw -> P.parsePresets raw def) [ Nothing, Just "", Just "not json", Just "[]", Just "{\"a\":1}" ]
                    |> Expect.equal (List.repeat 5 def)
        , test "stored presets: names trimmed, blanks dropped, temperatures clamped" <|
            \_ ->
                P.parsePresets (Just "[{\"name\":\" Read \",\"temp\":25},{\"name\":\"\",\"temp\":20},{\"name\":\"Cold\",\"temp\":5},{\"name\":\"Str\",\"temp\":\"24\"},7]") def
                    |> Expect.equal [ { name = "Read", temp = 25 }, { name = "Cold", temp = 16 }, { name = "Str", temp = 24 } ]
        , test "saved as the same JSON the original dashboard writes" <|
            \_ ->
                P.encodePresets [ { name = " Work ", temp = 23 }, { name = "Sleep", temp = 16 }, { name = "Reading", temp = 24 } ]
                    |> Expect.equal "[{\"name\":\"Work\",\"temp\":23},{\"name\":\"Sleep\",\"temp\":16},{\"name\":\"Reading\",\"temp\":24}]"
        , test "round trip" <|
            \_ -> P.parsePresets (Just (P.encodePresets def)) [] |> Expect.equal def
        , test "the editor saves only named rows with a valid temperature" <|
            \_ ->
                [ [ { name = "Work", temp = "22" } ], [], [ { name = " ", temp = "22" } ], [ { name = "Hot", temp = "40" } ] ]
                    |> List.map P.isEditorValid
                    |> Expect.equal [ True, False, False, False ]
        ]
