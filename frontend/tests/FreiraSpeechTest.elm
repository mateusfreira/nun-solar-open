module FreiraSpeechTest exposing (suite)

-- Ported from the original dashboard's freira/__tests__/machine.test.ts ("speech text")
-- and freira/voice/__tests__/speech-plain.test.ts.

import Expect
import Test exposing (Test, describe, test)
import Widgets.Freira.Speech as Speech exposing (Lang(..))


pushAll : List String -> ( List String, Speech.SentenceStream )
pushAll tokens =
    List.foldl
        (\tok ( out, st ) ->
            let
                ( more, st2 ) =
                    Speech.push tok st
            in
            ( out ++ more, st2 )
        )
        ( [], Speech.newStream )
        tokens


plainCases : List ( String, String )
plainCases =
    [ ( "A bateria está em **77 %** e carregando.", "A bateria está em 77 % e carregando." )
    , ( "Use o modo *eco* agora.", "Use o modo eco agora." )
    , ( "- solar 1,8 kW\n- consumo 940 W", "solar 1,8 kW consumo 940 W" )
    , ( "1. Desligue o inversor.\n2) Espere 5 min.", "Desligue o inversor. Espere 5 min." )
    , ( "### Erro 18", "Erro 18" )
    , ( "Veja o [manual Felicity](https://example.com/manual.pdf), p. 37.", "Veja o manual Felicity, p. 37." )
    , ( "Detalhes em https://example.com/x?y=1 ok.", "Detalhes em ok." )
    , ( "Rode `restart` agora.", "Rode restart agora." )
    , ( "Antes:\n```\ncode block\n```\nDepois.", "Antes: Depois." )
    , ( "> Citação importante", "Citação importante" )
    , ( "| a | b |\n|---|---|\n| 1 | 2 |", "a, b, 1, 2" )
    , ( "~~velho~~ novo", "velho novo" )
    , ( "Valor 1.8 kW_total sem itálico", "Valor 1.8 kW_total sem itálico" )
    ]


suite : Test
suite =
    describe "Freira speech text"
        [ test "streams whole sentences as tokens arrive, without splitting numbers" <|
            \_ ->
                let
                    ( out, st ) =
                        pushAll [ "A bateria está ", "em 77 %, carre", "gando 1.8 kW. O sol", " cobre a casa", " agora! E", " mais" ]
                in
                Expect.equal ( out, Speech.flush st ) ( [ "A bateria está em 77 %, carregando 1.8 kW.", "O sol cobre a casa agora!" ], [ "E mais" ] )
        , test "joins a very short sentence with the next one" <|
            \_ ->
                Speech.push "Sim. A bomba está ligada e usando 380 W. " Speech.newStream
                    |> Tuple.first
                    |> Expect.equal [ "Sim. A bomba está ligada e usando 380 W." ]
        , test "an instant reply is split into its sentences" <|
            \_ ->
                let
                    ( first, rest ) =
                        Speech.push "Bateria em 77 %, carregando 820 W. O solar cobre a casa agora. " Speech.newStream
                in
                Expect.equal (first ++ Speech.flush rest) [ "Bateria em 77 %, carregando 820 W.", "O solar cobre a casa agora." ]
        , test "the slow-reply acknowledgement is a short, varied line in the reply language" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal (Speech.acknowledgement Pt 0 Nothing) "Um momento, estou processando…"
                    , \_ -> Expect.equal (Speech.acknowledgement En 0 Nothing) "One moment, working on it…"
                    , \_ -> Expect.equal (List.member (Speech.acknowledgement Pt 0.99 Nothing) (Speech.acks Pt)) True
                    , \_ -> Expect.equal (Speech.acknowledgement Pt 0 (Just "Um momento, estou processando…")) "Só um instante…"
                    , \_ -> Expect.equal (List.all (\s -> String.length s < 40) (Speech.acks Pt ++ Speech.acks En)) True
                    ]
                    ()
        , test "acknowledges only a genuinely slow, still-silent turn, and not again within the cooldown" <|
            \_ ->
                let
                    askedAt =
                        1000000

                    ok o =
                        Speech.shouldAcknowledge o
                in
                Expect.equal
                    [ ok { now = askedAt + 1200, askedAt = askedAt, spoke = False, lastAckAt = Nothing }
                    , ok { now = askedAt + Speech.ackDelayMs, askedAt = askedAt, spoke = True, lastAckAt = Nothing }
                    , ok { now = askedAt + Speech.ackDelayMs, askedAt = askedAt, spoke = False, lastAckAt = Nothing }
                    , ok { now = askedAt + Speech.ackDelayMs, askedAt = askedAt, spoke = False, lastAckAt = Just (askedAt - 30000) }
                    , ok { now = askedAt + Speech.ackDelayMs, askedAt = askedAt, spoke = False, lastAckAt = Just (askedAt + Speech.ackDelayMs - Speech.ackCooldownMs) }
                    ]
                    [ False, False, True, False, True ]
        , describe "plainText (markdown → speakable text)"
            (List.map (\( md, plain ) -> test md <| \_ -> Expect.equal (Speech.plainText md) plain) plainCases)
        , test "spoken confirmations" <|
            \_ -> Expect.equal ( Speech.spokenConfirm "destrancar Song Plus" Pt, Speech.spokenConfirm "unlock the car" En ) ( "Posso destrancar Song Plus?", "Should I unlock the car?" )
        , test "sim / não understanding" <|
            \_ ->
                Expect.equal (List.map Speech.yesNo [ "sim", "Não", "pode sim", "cancela", "abre as câmeras", "yes please do", "nope" ])
                    [ Just True, Just False, Just True, Just False, Nothing, Just True, Just False ]
        , test "language of what was said" <|
            \_ ->
                Expect.equal
                    [ Speech.detectLang "Qual a bateria?" En, Speech.detectLang "What's the battery?" Pt, Speech.detectLang "ok" Pt, Speech.detectLang "ok" En ]
                    [ Pt, En, Pt, En ]
        , test "a reply clearly in the other language is noticed" <|
            \_ -> Expect.equal ( Speech.wrongLanguage "The battery is charging now and it will be full" Pt, Speech.wrongLanguage "Ok." Pt ) ( True, False )
        , test "fold drops accents, punctuation and keeps decimals" <|
            \_ -> Expect.equal (Speech.fold "Não, a bateria está em 77,5%!") "nao a bateria esta em 77.5%"
        ]
