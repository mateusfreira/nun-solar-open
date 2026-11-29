module LibraryHelpersTest exposing (suite)

import Expect
import Pages.Library.Helpers as H exposing (SnippetPart(..))
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Offgrid Library helpers"
        [ test "FTS snippets turn \\u0002…\\u0003 into marked parts" <|
            \_ ->
                H.snippetParts "optimum \u{0002}temperature\u{0003} 25–30°C"
                    |> Expect.equal [ Plain "optimum ", Marked "temperature", Plain " 25–30°C" ]
        , test "a snippet without marks stays plain" <|
            \_ -> H.snippetParts "no marks" |> Expect.equal [ Plain "no marks" ]
        , test "sizes in MB with one decimal, small files in KB" <|
            \_ ->
                [ H.formatSize 10400000, H.formatSize 2048, H.formatSize 10 ]
                    |> Expect.equal [ "9.9 MB", "2 KB", "1 KB" ]
        , test "the user's engine pick wins over the Settings default" <|
            \_ -> H.effectiveEngine (Just "ollama") (Just "claude") False |> Expect.equal ( "ollama", "ollama" )
        , test "local falls back to Claude while the local model is down" <|
            \_ -> H.effectiveEngine Nothing (Just "ollama") True |> Expect.equal ( "ollama", "claude" )
        , test "no pick and no status means Claude" <|
            \_ -> H.effectiveEngine Nothing Nothing False |> Expect.equal ( "claude", "claude" )
        , test "category icons" <|
            \_ -> List.map H.categoryIcon [ "inverter", "battery", "other" ] |> Expect.equal [ "⚡", "🔋", "📦" ]
        ]
