module OnboardingTests exposing (suite)

import Dict
import Expect
import Pages.Onboarding.Catalogue as Cat exposing (PromptMode(..))
import Test exposing (Test, describe, test)


find : String -> Cat.Provider
find id =
    case Cat.find id of
        Just p ->
            p

        Nothing ->
            Debug.todo ("no provider " ++ id)


promptFor : Cat.Provider -> PromptMode -> String
promptFor p mode =
    Cat.agentPrompt
        { provider = p
        , baseUrl = "http://192.168.1.128:3001/"
        , mode = mode
        , replyLanguage = "English"
        , text =
            { needs = List.range 1 p.needs |> List.map (\i -> "need " ++ String.fromInt i)
            , howTo = List.range 1 p.howToSteps |> List.map (\i -> "step " ++ String.fromInt i)
            , fieldLabels = p.fields |> List.map (\f -> ( f.key, "Label " ++ f.key )) |> Dict.fromList
            }
        }


contains : String -> String -> Expect.Expectation
contains needle hay =
    if String.contains needle hay then
        Expect.pass

    else
        Expect.fail ("expected to contain: " ++ needle)


suite : Test
suite =
    describe "onboarding"
        [ test "one descriptor per provider, in catalogue order" <|
            \_ ->
                List.map .id Cat.all
                    |> Expect.equal [ "felicity", "ecoflow", "srne", "jbd", "tuya", "tcl", "intelbras", "nest", "bambu", "byd", "label_printer" ]
        , test "ordered keeps catalogue order and drops unknown ids" <|
            \_ -> Cat.ordered [ "tuya", "nope", "felicity", "tuya" ] |> Expect.equal [ "felicity", "tuya" ]
        , test "missing fields count defaults as filled" <|
            \_ ->
                let
                    tuya =
                        find "tuya"
                in
                Expect.all
                    [ \_ -> Cat.missingFields tuya Dict.empty |> Expect.equal [ "accessKey", "secretKey" ]
                    , \_ -> Cat.missingFields tuya (Dict.fromList [ ( "accessKey", "a" ), ( "secretKey", "  " ) ]) |> Expect.equal [ "secretKey" ]
                    , \_ -> Cat.missingFields tuya (Dict.fromList [ ( "accessKey", "a" ), ( "secretKey", "b" ) ]) |> Expect.equal []
                    ]
                    ()
        , describe "AI prompt"
            (Cat.all
                |> List.filter (\p -> p.flow /= Cat.Handoff)
                |> List.map
                    (\p ->
                        test (p.id ++ ": names the three endpoints and every field") <|
                            \_ ->
                                let
                                    prompt =
                                        promptFor p Api

                                    api =
                                        "http://192.168.1.128:3001/api/onboarding"
                                in
                                Expect.all
                                    ([ contains ("POST " ++ api ++ "/" ++ p.id ++ "/connect")
                                     , contains ("POST " ++ api ++ "/" ++ p.id ++ "/devices")
                                     , contains ("GET " ++ api ++ "/status?ids=")
                                     , \s -> Expect.equal False (String.contains "3001//" s)
                                     ]
                                        ++ List.map (\f -> contains ("\"" ++ f.key ++ "\": \"")) p.fields
                                        ++ List.map (\i -> contains ("step " ++ String.fromInt i)) (List.range 1 p.howToSteps)
                                    )
                                    prompt
                    )
            )
        , test "select fields list their options; rules forbid guessing" <|
            \_ ->
                promptFor (find "tuya") Api
                    |> Expect.all
                        [ contains "\"region\": \"us|us-e|eu|eu-w|cn|in\""
                        , contains "\"accessKey\": \"<Label accessKey>\""
                        , contains "Never guess or invent a credential"
                        ]
        , test "guide mode never calls the API" <|
            \_ ->
                promptFor (find "felicity") Guide
                    |> Expect.all
                        [ \s -> Expect.equal False (String.contains "/api/onboarding/" s)
                        , contains "http://192.168.1.128:3001/devices/add?providers=felicity"
                        , contains "Never ask me to paste a password"
                        ]
        , test "optional fields are named" <|
            \_ -> promptFor (find "intelbras") Api |> contains "Optional fields, leave out when unknown: port."
        ]
