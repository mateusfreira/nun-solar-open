module Pages.Onboarding.Parts exposing (StepperItem, brandMark, spinner, stateChip, stepper)

{-| Small pieces shared by the onboarding screens (React onboarding/parts.tsx, brands.tsx).
-}

import Html exposing (Html, b, img, li, ol, span, text)
import Html.Attributes exposing (alt, attribute, class, src, style)
import Shared exposing (Shared, testid)


spinner : String -> Html msg
spinner label =
    span [ class "ob-spinner", attribute "role" "status", attribute "aria-label" label ] []


logo : String -> Maybe String
logo id =
    case id of
        "felicity" ->
            Just "/assets/brands/felicity.png"

        "srne" ->
            Just "/assets/brands/srne.png"

        "ecoflow" ->
            Just "/assets/brands/ecoflow.svg"

        _ ->
            Nothing


wordmarkColor : String -> String
wordmarkColor id =
    case id of
        "felicity" ->
            "#e8700c"

        "ecoflow" ->
            "#111827"

        "srne" ->
            "#d62a1e"

        "tuya" ->
            "#ff4800"

        "tcl" ->
            "#e2001a"

        "intelbras" ->
            "#00a335"

        "nest" ->
            "#1a73e8"

        "bambu" ->
            "#00ae42"

        "byd" ->
            "#d70c19"

        "label_printer" ->
            "#475569"

        "jbd" ->
            "#0f766e"

        _ ->
            "inherit"


{-| A brand logo, or its name in the brand's colour.
-}
brandMark : String -> String -> String -> Html msg
brandMark id brand size =
    span [ class ("ob-mark ob-mark-" ++ size), testid ("ob-mark-" ++ id) ]
        [ case logo id of
            Just url ->
                img [ src url, alt brand ] []

            Nothing ->
                b [ style "color" (wordmarkColor id) ] [ text brand ]
        ]


type alias StepperItem =
    { id : String, label : String, state : String }


stepper : List StepperItem -> Html msg
stepper items =
    ol [ class "ob-stepper", testid "ob-stepper" ]
        (List.indexedMap
            (\i it ->
                li
                    ([ class ("ob-stepper-item is-" ++ it.state)
                     , testid ("ob-stepper-" ++ it.id)
                     , attribute "data-state" it.state
                     ]
                        ++ (if it.state == "current" then
                                [ attribute "aria-current" "step" ]

                            else
                                []
                           )
                    )
                    [ span [ class "ob-stepper-dot" ]
                        [ text
                            (case it.state of
                                "done" ->
                                    "✓"

                                "skipped" ->
                                    "–"

                                _ ->
                                    String.fromInt (i + 1)
                            )
                        ]
                    , span [ class "ob-stepper-label" ] [ text it.label ]
                    ]
            )
            items
        )


{-| A device's onboarding state ("pending" until the first status arrives).
-}
stateChip : Shared -> String -> Html msg
stateChip shared state =
    let
        busy =
            List.member state [ "pending", "starting", "waiting" ]

        key =
            if state == "pending" then
                "starting"

            else
                state

        label =
            Shared.t shared ("onboarding.state." ++ key)
    in
    span [ class ("ob-chip is-" ++ key), attribute "data-state" state ]
        ((if busy then
            [ spinner label ]

          else
            []
         )
            ++ [ text
                    ((if state == "live" || state == "ready" then
                        "✓ "

                      else
                        ""
                     )
                        ++ label
                    )
               ]
        )
