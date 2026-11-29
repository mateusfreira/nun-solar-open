module Widgets.Freira.Speech exposing
    ( Lang(..)
    , SentenceStream
    , ackCooldownMs
    , ackDelayMs
    , acknowledgement
    , acks
    , detectLang
    , flush
    , fold
    , langCode
    , langFromCode
    , newStream
    , plainText
    , push
    , shouldAcknowledge
    , spokenConfirm
    , wrongLanguage
    , yesNo
    )

{-| Text for speaking (React freira/speech-text.ts + assistant-core text.ts /
markdown.ts): sentence-by-sentence streaming, the short acknowledgement when
an answer is genuinely slow, spoken confirmations, "sim / não", language
detection, and markdown → plain text for TTS and captions.
-}

import Regex exposing (Regex)
import Set exposing (Set)


type Lang
    = Pt
    | En


langCode : Lang -> String
langCode l =
    case l of
        Pt ->
            "pt"

        En ->
            "en"


langFromCode : String -> Maybe Lang
langFromCode s =
    case s of
        "pt" ->
            Just Pt

        "en" ->
            Just En

        _ ->
            Nothing


re : String -> Regex
re s =
    Regex.fromString s |> Maybe.withDefault Regex.never


reM : String -> Regex
reM s =
    Regex.fromStringWith { caseInsensitive = False, multiline = True } s |> Maybe.withDefault Regex.never


replace : Regex -> (Regex.Match -> String) -> String -> String
replace =
    Regex.replace


group : Int -> Regex.Match -> String
group i m =
    m.submatches |> List.drop (i - 1) |> List.head |> Maybe.andThen identity |> Maybe.withDefault ""



-- SENTENCES


{-| Collects streamed tokens and hands out whole sentences as soon as they end,
so TTS can start on the first sentence while the model is still writing.
-}
type SentenceStream
    = SentenceStream String


newStream : SentenceStream
newStream =
    SentenceStream ""


minChars : Int
minChars =
    12


{-| End of sentence: . ! ? … followed by whitespace (so "1.8 kW" and "77,5" don't split), or a newline.
-}
sentenceEnd : Regex
sentenceEnd =
    re "^([\\s\\S]*?(?:[.!?…]+[\"')\\]]?(?=\\s)|\\n))"


nextEnd : Regex
nextEnd =
    re "^\\s*[\\s\\S]*?(?:[.!?…]+[\"')\\]]?(?=\\s)|\\n)"


push : String -> SentenceStream -> ( List String, SentenceStream )
push token (SentenceStream start) =
    let
        loop buf out =
            case Regex.find sentenceEnd buf |> List.head of
                Nothing ->
                    ( out, buf )

                Just m ->
                    let
                        whole =
                            group 1 m

                        candidate =
                            String.trim whole

                        rest =
                            String.dropLeft (String.length whole) buf
                    in
                    if String.length candidate < minChars && not (String.contains "\n" whole) then
                        -- Too short to stand alone ("Ok." / "Sim."): keep collecting unless the buffer is ending.
                        case Regex.find nextEnd rest |> List.head of
                            Nothing ->
                                ( out, buf )

                            Just n ->
                                let
                                    joined =
                                        String.trim (whole ++ n.match)

                                    after =
                                        String.dropLeft (String.length n.match) rest
                                in
                                loop after
                                    (if joined == "" then
                                        out

                                     else
                                        out ++ [ joined ]
                                    )

                    else
                        loop rest
                            (if candidate == "" then
                                out

                             else
                                out ++ [ candidate ]
                            )

        ( sentences, left ) =
            loop (start ++ token) []
    in
    -- A very long clause without punctuation: cut at a comma so speech can start.
    if String.length left > 160 then
        let
            cut =
                String.indexes ", " (String.left 142 left) |> List.reverse |> List.head |> Maybe.withDefault -1
        in
        if cut > 40 then
            ( sentences ++ [ String.trim (String.left (cut + 1) left) ], SentenceStream (String.dropLeft (cut + 2) left) )

        else
            ( sentences, SentenceStream left )

    else
        ( sentences, SentenceStream left )


{-| Whatever is left when the reply ends.
-}
flush : SentenceStream -> List String
flush (SentenceStream buf) =
    let
        rest =
            String.trim buf
    in
    if rest == "" then
        []

    else
        [ rest ]



-- ACKNOWLEDGEMENTS


ackDelayMs : Int
ackDelayMs =
    2500


ackCooldownMs : Int
ackCooldownMs =
    60000


acks : Lang -> List String
acks l =
    case l of
        Pt ->
            [ "Um momento, estou processando…", "Só um instante…", "Calculando, um segundo…", "Já te respondo…" ]

        En ->
            [ "One moment, working on it…", "Just a second…", "Calculating, one second…", "I'll have it in a moment…" ]


{-| The short "this is taking a moment" line; never the same as `previous` when there is a choice. `pick` in [0, 1).
-}
acknowledgement : Lang -> Float -> Maybe String -> String
acknowledgement l pick previous =
    let
        list =
            List.filter (\s -> Just s /= previous) (acks l)

        n =
            List.length list

        i =
            min (n - 1) (floor (pick * toFloat n))
    in
    list |> List.drop i |> List.head |> Maybe.withDefault ""


shouldAcknowledge : { now : Int, askedAt : Int, spoke : Bool, lastAckAt : Maybe Int } -> Bool
shouldAcknowledge o =
    if o.spoke then
        False

    else if o.now - o.askedAt < ackDelayMs then
        False

    else
        case o.lastAckAt of
            Nothing ->
                True

            Just at ->
                o.now - at >= ackCooldownMs


{-| A risky action asked out loud: "Posso destrancar Song Plus?".
-}
spokenConfirm : String -> Lang -> String
spokenConfirm summary l =
    case l of
        Pt ->
            "Posso " ++ summary ++ "?"

        En ->
            "Should I " ++ summary ++ "?"


yesWords : List String
yesWords =
    [ "sim", "pode", "pode sim", "confirma", "confirmo", "claro", "isso", "ok", "okay", "positivo", "manda", "faz", "faca", "yes", "yeah", "yep", "sure", "do it", "go ahead", "please do", "confirm", "correct" ]


noWords : List String
noWords =
    [ "nao", "cancela", "deixa", "esquece", "negativo", "deixa pra la", "no", "nope", "cancel", "dont", "stop", "never mind", "nevermind" ]


{-| A short spoken answer to a confirmation: Just True (yes) / Just False (no) / Nothing (something else).
-}
yesNo : String -> Maybe Bool
yesNo text =
    let
        f =
            fold text

        words =
            String.split " " f |> List.filter ((/=) "")

        has list =
            List.any (\w -> String.contains (" " ++ w ++ " ") (" " ++ f ++ " ")) list
    in
    if List.isEmpty words || List.length words > 5 then
        Nothing

    else if has noWords then
        Just False

    else if has yesWords then
        Just True

    else
        Nothing



-- TEXT (assistant-core text.ts)


stripAccent : Char -> Char
stripAccent c =
    case c of
        'á' ->
            'a'

        'à' ->
            'a'

        'â' ->
            'a'

        'ã' ->
            'a'

        'ä' ->
            'a'

        'é' ->
            'e'

        'è' ->
            'e'

        'ê' ->
            'e'

        'ë' ->
            'e'

        'í' ->
            'i'

        'ì' ->
            'i'

        'î' ->
            'i'

        'ï' ->
            'i'

        'ó' ->
            'o'

        'ò' ->
            'o'

        'ô' ->
            'o'

        'õ' ->
            'o'

        'ö' ->
            'o'

        'ú' ->
            'u'

        'ù' ->
            'u'

        'û' ->
            'u'

        'ü' ->
            'u'

        'ç' ->
            'c'

        'ñ' ->
            'n'

        _ ->
            c


fold : String -> String
fold s =
    s
        |> String.toLower
        |> String.map stripAccent
        |> replace (re "[’'`´]") (\_ -> "")
        |> replace (re "[^a-z0-9.,°%\\s-]") (\_ -> " ")
        |> replace (re "(\\d)[.,](\\d)") (\m -> group 1 m ++ "." ++ group 2 m)
        |> String.replace "," " "
        |> replace (re "(?<!\\d)\\.|\\.(?!\\d)") (\_ -> " ")
        |> String.replace "-" " "
        |> replace (re "\\s+") (\_ -> " ")
        |> String.trim


tokens : String -> List String
tokens s =
    String.split " " (fold s) |> List.filter ((/=) "")


ptMarkers : Set String
ptMarkers =
    Set.fromList
        [ "o", "os", "as", "do", "da", "dos", "das", "de", "no", "na", "em", "para", "pra", "qual", "quais", "quanto", "quantos", "quantas", "como", "esta", "estao", "tem", "liga", "desliga", "ligar", "desligar", "abre", "abrir", "mostra", "que", "significa", "aconteceu", "noite", "hoje", "ontem", "bateria", "carro", "tranca", "destranca", "temperatura", "inversor", "ovos", "regras", "regra", "agua", "caixa", "nivel", "erro", "falha", "por", "favor", "pode", "voce", "meu", "minha", "ar", "impressora", "pausa", "coloca", "poe", "acende", "apaga", "vai", "ir", "tarefas", "alerta", "alertas", "consumo", "gerou", "gerando", "tudo", "e", "bom", "boa", "dia", "tarde", "oi", "ola", "obrigado", "obrigada", "sim", "nao", "tchau", "quero", "preciso", "agora", "porque", "quando", "onde", "cade", "ta", "isso", "aqui", "ligado", "desligado", "painel", "casa" ]


enMarkers : Set String
enMarkers =
    Set.fromList
        [ "the", "what", "whats", "how", "is", "are", "turn", "on", "off", "switch", "open", "show", "lock", "unlock", "my", "of", "to", "battery", "car", "temperature", "inverter", "eggs", "rules", "rule", "water", "tank", "level", "error", "fault", "code", "mean", "does", "happened", "overnight", "night", "today", "yesterday", "please", "can", "you", "set", "pause", "resume", "stop", "printer", "go", "many", "much", "tasks", "alerts", "status", "did", "solar", "produce", "with", "and", "everything", "light", "lights", "good", "morning", "afternoon", "evening", "hi", "hello", "hey", "thanks", "thank", "yes", "yeah", "nope", "bye", "why", "when", "where", "now", "want", "need", "right", "this", "that", "here", "panel", "house", "charging" ]


{-| Accents or more Portuguese marker words → Pt; otherwise En when English markers win; else the hint.
-}
detectLang : String -> Lang -> Lang
detectLang text hint =
    if Regex.contains (Regex.fromStringWith { caseInsensitive = True, multiline = False } "[ãõçáéíóúâêô]" |> Maybe.withDefault Regex.never) text then
        Pt

    else
        let
            ts =
                tokens text

            pt =
                List.length (List.filter (\t -> Set.member t ptMarkers) ts)

            en =
                List.length (List.filter (\t -> Set.member t enMarkers) ts)
        in
        if pt > en then
            Pt

        else if en > pt then
            En

        else
            hint


ptReply : Set String
ptReply =
    Set.fromList [ "o", "os", "as", "do", "da", "dos", "das", "de", "em", "na", "nas", "nos", "para", "pra", "com", "uma", "um", "que", "e", "nao", "esta", "estao", "tem", "voce", "mas", "se", "muito", "mais", "agora", "pode", "sim", "por", "ao", "sao", "ser", "foi", "vai", "hoje", "horas", "cerca", "ainda", "quando", "isso", "bateria", "carregando", "ligar", "ligado", "desligado", "sol", "boa", "hora" ]


enReply : Set String
enReply =
    Set.fromList [ "the", "is", "it", "you", "your", "with", "and", "not", "now", "but", "can", "will", "be", "this", "that", "are", "to", "for", "of", "in", "yes", "have", "should", "about", "hours", "battery", "charging", "on", "off", "good", "time", "today", "its", "there", "run", "would", "still", "when", "at", "from", "than", "until", "wait", "sun" ]


{-| True when a reply is clearly in the other language (short / neutral replies pass).
-}
wrongLanguage : String -> Lang -> Bool
wrongLanguage text l =
    let
        ts =
            tokens text

        pt =
            toFloat (List.length (List.filter (\t -> Set.member t ptReply) ts))

        en =
            toFloat (List.length (List.filter (\t -> Set.member t enReply) ts))
    in
    case l of
        Pt ->
            en >= 2 && en > pt * 1.5

        En ->
            pt >= 2 && pt > en * 1.5



-- MARKDOWN → PLAIN TEXT (assistant-core markdown.ts)


stripInline : String -> String
stripInline s =
    s
        |> replace (re "```[\\s\\S]*?```") (\_ -> " ")
        |> replace (re "!\\[[^\\]]*\\]\\([^)]*\\)") (\_ -> "")
        |> replace (re "\\[([^\\]]+)\\]\\((?:https?://|/)[^)\\s]*\\)") (group 1)
        |> replace (re "<?https?://[^\\s>)]+>?") (\_ -> "")
        |> replace (re "\\*\\*|__|`|~~") (\_ -> "")
        |> replace (reM "(^|[\\s(])[*_]([^*_\\s][^*_]*?)[*_](?=[\\s).,!?:;]|$)") (\m -> group 1 m ++ group 2 m)
        |> replace (reM "^\\s{0,3}#{1,6}\\s*") (\_ -> "")
        |> replace (reM "^\\s*>\\s?") (\_ -> "")


{-| Markdown → one line of plain text for speech and captions.
-}
plainText : String -> String
plainText s =
    stripInline s
        |> replace (reM "^\\s*(?:[-*+•]|\\d+[.)])\\s+") (\_ -> "")
        |> replace (reM "^\\s*\\|?(?:\\s*:?-{3,}:?\\s*\\|)+\\s*$") (\_ -> "")
        |> replace (re "\\s*\\|\\s*") (\_ -> ", ")
        |> replace (re "[ \\t]*\\n+[ \\t]*") (\_ -> " ")
        |> replace (re "\\s{2,}") (\_ -> " ")
        |> replace (re ",(?:\\s*,)+") (\_ -> ",")
        |> replace (re "\\s+([.,!?;:])") (group 1)
        |> replace (re "^[,\\s]+|[,\\s]+$") (\_ -> "")
        |> String.trim
