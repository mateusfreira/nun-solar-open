port module Ports exposing
    ( confirmAnswer
    , fromJs
    , js
    , confirmDialog
    , liveConnect
    , liveMessage
    , liveStatus
    , liveWatch
    , scrollToTop
    , setLang
    , setTheme
    , setTitle
    , storageSet
    , viewport
    )

import Json.Encode as E


port setTheme : String -> Cmd msg


port setTitle : String -> Cmd msg


port setLang : String -> Cmd msg


port storageSet : ( String, Maybe String ) -> Cmd msg


port scrollToTop : () -> Cmd msg


port confirmDialog : ( String, String ) -> Cmd msg


port confirmAnswer : (( String, Bool ) -> msg) -> Sub msg


port viewport : (( Int, Int ) -> msg) -> Sub msg



-- Live updates (NunDB)


{-| `{url, db, user, pwd, keys}`
-}
port liveConnect : E.Value -> Cmd msg


port liveWatch : List String -> Cmd msg


port liveStatus : (Bool -> msg) -> Sub msg


{-| `{key, value}` whenever a watched key changes.
-}
port liveMessage : (E.Value -> msg) -> Sub msg


-- Generic bridge for page islands (js/islands/*.js): `{kind, ...}` both ways.
-- A page sends e.g. `{kind: "camera.play", id, src}` and listens for replies
-- whose `kind` starts with its own prefix.


port js : E.Value -> Cmd msg


port fromJs : (E.Value -> msg) -> Sub msg
