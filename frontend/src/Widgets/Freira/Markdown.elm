module Widgets.Freira.Markdown exposing (view)

{-| Small, safe markdown for chat replies (React freira/Markdown.tsx):
paragraphs, **bold**, *italic*, `code`, ``` blocks, lists, headings, http(s)
links. Builds Html nodes — never innerHTML — so model output can't inject markup.
-}

import Html exposing (Html, a, code, div, em, li, ol, p, pre, strong, text, ul)
import Html.Attributes exposing (class, href, rel, target)
import Regex exposing (Regex)


re : String -> Regex
re s =
    Regex.fromString s |> Maybe.withDefault Regex.never


inlineRe : Regex
inlineRe =
    re "(\\*\\*[^*]+\\*\\*|`[^`]+`|\\*[^*\\s][^*]*\\*|_[^_\\s][^_]*_|\\[[^\\]]+\\]\\(https?://[^)\\s]+\\))"


linkRe : Regex
linkRe =
    re "^\\[([^\\]]+)\\]\\((https?://[^)\\s]+)\\)$"


inline : String -> List (Html msg)
inline str =
    let
        matches =
            Regex.find inlineRe str

        step m ( last, out ) =
            let
                before =
                    if m.index > last then
                        [ text (String.slice last m.index str) ]

                    else
                        []

                t =
                    m.match

                node =
                    if String.startsWith "**" t then
                        strong [] [ text (String.slice 2 -2 t) ]

                    else if String.startsWith "`" t then
                        code [] [ text (String.slice 1 -1 t) ]

                    else if String.startsWith "[" t then
                        case Regex.find linkRe t |> List.head |> Maybe.map .submatches of
                            Just [ Just label, Just url ] ->
                                a [ href url, target "_blank", rel "noreferrer noopener" ] [ text label ]

                            _ ->
                                text t

                    else
                        em [] [ text (String.slice 1 -1 t) ]
            in
            ( m.index + String.length t, out ++ before ++ [ node ] )

        ( end, nodes ) =
            List.foldl step ( 0, [] ) matches
    in
    if end < String.length str then
        nodes ++ [ text (String.dropLeft end str) ]

    else
        nodes


type alias Acc msg =
    { blocks : List (Html msg)
    , para : List String
    , list : Maybe ( Bool, List String )
    , codeLines : Maybe (List String)
    }


listRe : Regex
listRe =
    re "^\\s*(?:([-*•])|(\\d+)[.)])\\s+(.*)$"


headRe : Regex
headRe =
    re "^#{1,4}\\s+(.*)$"


view : String -> Html msg
view source =
    let
        lines =
            String.split "\n" (String.replace "\r" "" source)

        flushPara acc =
            if List.isEmpty acc.para then
                acc

            else
                { acc | blocks = acc.blocks ++ [ p [] (inline (String.join " " acc.para)) ], para = [] }

        flushList acc =
            case acc.list of
                Just ( ordered, items ) ->
                    let
                        lis =
                            List.map (\it -> li [] (inline it)) items
                    in
                    { acc
                        | blocks =
                            acc.blocks
                                ++ [ if ordered then
                                        ol [] lis

                                     else
                                        ul [] lis
                                   ]
                        , list = Nothing
                    }

                Nothing ->
                    acc

        isFence line =
            String.startsWith "```" (String.trim line)

        step line acc =
            case acc.codeLines of
                Just codeAcc ->
                    if isFence line then
                        { acc | blocks = acc.blocks ++ [ pre [] [ code [] [ text (String.join "\n" codeAcc) ] ] ], codeLines = Nothing }

                    else
                        { acc | codeLines = Just (codeAcc ++ [ line ]) }

                Nothing ->
                    if isFence line then
                        let
                            a1 =
                                flushList (flushPara acc)
                        in
                        { a1 | codeLines = Just [] }

                    else
                        case Regex.find listRe line |> List.head of
                            Just m ->
                                let
                                    a1 =
                                        flushPara acc

                                    ordered =
                                        case m.submatches of
                                            _ :: (Just _) :: _ ->
                                                True

                                            _ ->
                                                False

                                    item =
                                        m.submatches |> List.drop 2 |> List.head |> Maybe.andThen identity |> Maybe.withDefault ""

                                    a2 =
                                        case a1.list of
                                            Just ( o, _ ) ->
                                                if o == ordered then
                                                    a1

                                                else
                                                    flushList a1

                                            Nothing ->
                                                a1
                                in
                                case a2.list of
                                    Just ( o, items ) ->
                                        { a2 | list = Just ( o, items ++ [ item ] ) }

                                    Nothing ->
                                        { a2 | list = Just ( ordered, [ item ] ) }

                            Nothing ->
                                case Regex.find headRe line |> List.head |> Maybe.andThen (.submatches >> List.head) |> Maybe.andThen identity of
                                    Just heading ->
                                        let
                                            a1 =
                                                flushList (flushPara acc)
                                        in
                                        { a1 | blocks = a1.blocks ++ [ p [ class "md-h" ] [ strong [] (inline heading) ] ] }

                                    Nothing ->
                                        if String.trim line == "" then
                                            flushList (flushPara acc)

                                        else
                                            let
                                                a1 =
                                                    flushList acc
                                            in
                                            { a1 | para = a1.para ++ [ String.trim line ] }

        done =
            List.foldl step { blocks = [], para = [], list = Nothing, codeLines = Nothing } lines

        withCode =
            case done.codeLines of
                Just codeAcc ->
                    { done | blocks = done.blocks ++ [ pre [] [ code [] [ text (String.join "\n" codeAcc) ] ] ], codeLines = Nothing }

                Nothing ->
                    done
    in
    div [ class "md" ] (flushList (flushPara withCode)).blocks
