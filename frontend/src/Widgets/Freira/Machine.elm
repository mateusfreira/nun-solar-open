module Widgets.Freira.Machine exposing (Effect(..), Event(..), Phase(..), State, initial, phaseName, reduce)

{-| Voice-mode conversation state machine (React freira/machine.ts). The
session feeds it events from the VAD, speech recognition, the assistant stream
and the TTS queue, and carries out the effects it returns.

    listening ──speech_start──▶ hearing ──speech_end──▶ transcribing ──transcript──▶ thinking
        ▲                                                                              │ say
        └──────────── tts_idle (reply done) ◀──────── speaking ◀───────────────────────┘

Barge-in: speech_start while thinking/speaking → stop TTS, drop the reply, hearing.

-}


type Phase
    = Off
    | Listening
    | Hearing
    | Transcribing
    | Thinking
    | Speaking
    | Paused


phaseName : Phase -> String
phaseName p =
    case p of
        Off ->
            "off"

        Listening ->
            "listening"

        Hearing ->
            "hearing"

        Transcribing ->
            "transcribing"

        Thinking ->
            "thinking"

        Speaking ->
            "speaking"

        Paused ->
            "paused"


type alias State =
    { phase : Phase

    -- Bumped on every new user utterance: replies/sentences of older turns are stale.
    , turn : Int
    , replyDone : Bool
    , speaking : Int
    , error : Maybe String
    }


type Event
    = Start
    | Stop
    | Pause
    | Resume
    | SpeechStart
    | SpeechEnd
    | Misfire
    | Transcript String
    | EmptyTranscript
    | Say String Int
    | ReplyDone Int
    | TtsDone
    | Error String


type Effect
    = Listen
    | StopListening
    | StopTts
    | AbortReply
    | Transcribe
    | Ask String Int
    | Speak String


initial : State
initial =
    { phase = Off, turn = 0, replyDone = True, speaking = 0, error = Nothing }


active : Phase -> Bool
active p =
    List.member p [ Listening, Hearing, Transcribing, Thinking, Speaking ]


reduce : State -> Event -> ( State, List Effect )
reduce s e =
    let
        same =
            ( s, [] )
    in
    case e of
        Start ->
            if s.phase /= Off then
                same

            else
                ( { initial | phase = Listening, turn = s.turn }, [ Listen ] )

        Stop ->
            ( { initial | turn = s.turn + 1 }, [ StopTts, AbortReply, StopListening ] )

        Pause ->
            if not (active s.phase) then
                same

            else
                ( { s | phase = Paused, turn = s.turn + 1, replyDone = True, speaking = 0 }, [ StopTts, AbortReply, StopListening ] )

        Resume ->
            if s.phase /= Paused then
                same

            else
                ( { s | phase = Listening, error = Nothing }, [ Listen ] )

        SpeechStart ->
            if s.phase == Listening then
                ( { s | phase = Hearing, error = Nothing }, [] )

            else if s.phase == Thinking || s.phase == Speaking then
                -- Barge-in: the user talks over Freira → silence him and listen.
                ( { s | phase = Hearing, turn = s.turn + 1, replyDone = True, speaking = 0, error = Nothing }, [ StopTts, AbortReply ] )

            else
                same

        Misfire ->
            if s.phase == Hearing then
                ( { s | phase = Listening }, [] )

            else
                same

        SpeechEnd ->
            if s.phase == Hearing then
                ( { s | phase = Transcribing }, [ Transcribe ] )

            else
                same

        EmptyTranscript ->
            if s.phase == Transcribing then
                ( { s | phase = Listening }, [] )

            else
                same

        Transcript text ->
            if s.phase /= Transcribing then
                same

            else
                let
                    turn =
                        s.turn + 1
                in
                ( { s | phase = Thinking, turn = turn, replyDone = False, speaking = 0 }, [ Ask text turn ] )

        Say text turn ->
            if turn /= s.turn || (s.phase /= Thinking && s.phase /= Speaking) then
                same

            else
                ( { s | phase = Speaking, speaking = s.speaking + 1 }, [ Speak text ] )

        ReplyDone turn ->
            if turn /= s.turn then
                same

            else if s.phase == Thinking && s.speaking == 0 then
                ( { s | phase = Listening, replyDone = True }, [] )

            else
                ( { s | replyDone = True }, [] )

        TtsDone ->
            if s.phase /= Speaking then
                same

            else
                let
                    speaking =
                        max 0 (s.speaking - 1)
                in
                if speaking > 0 then
                    ( { s | speaking = speaking }, [] )

                else
                    -- Queue drained: back to listening if the reply is complete, else wait for more sentences.
                    ( { s
                        | speaking = speaking
                        , phase =
                            if s.replyDone then
                                Listening

                            else
                                Thinking
                      }
                    , []
                    )

        Error message ->
            if s.phase == Off || s.phase == Paused then
                same

            else
                ( { s | phase = Listening, replyDone = True, speaking = 0, error = Just message }, [ StopTts ] )
