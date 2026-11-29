module FreiraMachineTest exposing (suite)

-- Ported from the original dashboard's freira/__tests__/machine.test.ts.

import Expect
import Test exposing (Test, describe, test)
import Widgets.Freira.Machine as M exposing (Effect(..), Event(..), Phase(..))


run : List Event -> M.State -> ( M.State, List Effect )
run events s0 =
    List.foldl (\e ( s, _ ) -> M.reduce s e) ( s0, [] ) events


start : M.State
start =
    run [ Start ] M.initial |> Tuple.first


suite : Test
suite =
    describe "Freira voice state machine"
        [ test "runs the full loop: listening → hearing → transcribing → thinking → speaking → listening" <|
            \_ ->
                let
                    ( s1, e1 ) =
                        M.reduce M.initial Start

                    ( s2, e2 ) =
                        run [ SpeechStart, SpeechEnd ] s1

                    ( s3, e3 ) =
                        M.reduce s2 (Transcript "qual a bateria?")

                    ( s4, e4a ) =
                        M.reduce s3 (Say "Bateria em 77 %." s3.turn)

                    ( s5, e4b ) =
                        M.reduce s4 (Say "Carregando." s3.turn)

                    ( s6, _ ) =
                        run [ ReplyDone s3.turn, TtsDone ] s5

                    ( s7, _ ) =
                        M.reduce s6 TtsDone
                in
                Expect.equal
                    [ ( s1.phase, e1 ), ( s2.phase, e2 ), ( s3.phase, e3 ), ( s5.phase, e4a ++ e4b ), ( s6.phase, [] ), ( s7.phase, [] ) ]
                    [ ( Listening, [ Listen ] ), ( Transcribing, [ Transcribe ] ), ( Thinking, [ Ask "qual a bateria?" s3.turn ] ), ( Speaking, [ Speak "Bateria em 77 %.", Speak "Carregando." ] ), ( Speaking, [] ), ( Listening, [] ) ]
        , test "keeps thinking between sentences while the reply is still streaming" <|
            \_ ->
                let
                    ( a, _ ) =
                        run [ SpeechStart, SpeechEnd, Transcript "x" ] start

                    ( s, _ ) =
                        run [ Say "um." a.turn, TtsDone ] a
                in
                Expect.equal s.phase Thinking
        , test "barge-in while speaking stops TTS, drops the reply and listens to the user" <|
            \_ ->
                let
                    ( a, _ ) =
                        run [ SpeechStart, SpeechEnd, Transcript "x", Say "frase longa." 1 ] start

                    ( s, effects ) =
                        M.reduce a SpeechStart
                in
                Expect.equal
                    ( s.phase, effects, ( Tuple.second (M.reduce s (Say "resto" a.turn)), (Tuple.first (M.reduce s (ReplyDone a.turn))).phase ) )
                    ( Hearing, [ StopTts, AbortReply ], ( [], Hearing ) )
        , test "barge-in while thinking aborts the request" <|
            \_ ->
                let
                    ( a, _ ) =
                        run [ SpeechStart, SpeechEnd, Transcript "x" ] start

                    ( s, effects ) =
                        M.reduce a SpeechStart
                in
                Expect.equal ( s.phase, List.member AbortReply effects ) ( Hearing, True )
        , test "noise / empty transcripts go back to listening" <|
            \_ ->
                Expect.equal
                    ( (Tuple.first (run [ Start, SpeechStart, Misfire ] M.initial)).phase, (Tuple.first (run [ Start, SpeechStart, SpeechEnd, EmptyTranscript ] M.initial)).phase )
                    ( Listening, Listening )
        , test "pause silences everything and ignores speech until resumed; stop ends the session" <|
            \_ ->
                let
                    ( a, _ ) =
                        run [ SpeechStart, SpeechEnd, Transcript "x" ] start

                    ( p, effects ) =
                        M.reduce a Pause

                    ( r, rEffects ) =
                        M.reduce p Resume
                in
                Expect.equal
                    [ ( p.phase, effects ), ( (Tuple.first (M.reduce p SpeechStart)).phase, Tuple.second (M.reduce p (Say "late" a.turn)) ), ( r.phase, rEffects ), ( (Tuple.first (M.reduce r Stop)).phase, [] ) ]
                    [ ( Paused, [ StopTts, AbortReply, StopListening ] ), ( Paused, [] ), ( Listening, [ Listen ] ), ( Off, [] ) ]
        , test "an error is shown and the loop keeps listening" <|
            \_ ->
                let
                    ( s, _ ) =
                        run [ SpeechStart, SpeechEnd, Error "whisper failed" ] start
                in
                Expect.equal ( s.phase, s.error, (Tuple.first (M.reduce s SpeechStart)).error ) ( Listening, Just "whisper failed", Nothing )
        ]
