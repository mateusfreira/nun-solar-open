module SettingsTests exposing (suite)

import Expect
import Pages.Settings.Defs as Defs
import Pages.Settings.ServerBattery as Battery
import Pages.Settings.Telegram as Telegram
import Pages.Settings.TelegramStatus as TS
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Settings"
        [ test "group slugs" <|
            \_ ->
                Expect.equal [ "energy-and-currency", "felicity-cloud-fsolar", "assistant-and-library-llm" ]
                    (List.map Defs.groupSlug [ "Energy & Currency", "Felicity Cloud (FSolar)", "Assistant & Library LLM" ])
        , test "14 groups, the TV one without fields" <|
            \_ -> Expect.equal ( 14, Just [] ) ( List.length Defs.groups, Defs.groups |> List.filter (\g -> g.title == "TV Dashboard") |> List.head |> Maybe.map .settings )
        , test "every select has options" <|
            \_ ->
                Defs.groups
                    |> List.concatMap .settings
                    |> List.filter (\s -> s.kind == "select" && List.isEmpty s.options)
                    |> List.map .key
                    |> Expect.equal []
        , test "telegram ids: numeric, unique, in order" <|
            \_ -> Expect.equal [ "111", "-100500", "222" ] (TS.parseIds "111, -100500;abc 222 111 - ")
        , test "telegram time ago" <|
            \_ -> Expect.equal [ "just now", "2 min ago", "3 h ago", "3 d ago" ] (List.map (\d -> Telegram.timeAgo 1000000000 (1000000000 - d)) [ 10000, 120000, 3 * 3600000, 72 * 3600000 ])
        , test "server battery ago" <|
            \_ -> Expect.equal [ "40s ago", "3 min ago", "3 h ago" ] (List.map Battery.ago [ 40000, 180000, 3 * 3600000 ])
        , test "chart cache retention suggests keeping the Felicity history for good" <|
            \_ ->
                Defs.groups
                    |> List.concatMap .settings
                    |> List.filter (\s -> s.key == "chart_cache_retention_days")
                    |> List.map .placeholder
                    |> Expect.equal [ "10000" ]
        ]
