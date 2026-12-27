port module Ports exposing
    ( Tune
    , blurred
    , captureKeys
    , copyText
    , music
    , received
    , saveSettings
    , send
    , setHash
    , socketClosed
    , tones
    , unlockAudio
    )

{-| Everything Elm cannot do by itself: WebSockets, Web Audio, local storage,
the clipboard, the address bar, and keeping the browser from reacting to game
keys. The other side of these ports is static/runtime.js, which has no logic of
its own beyond that.
-}

import Json.Encode as Encode
import Sound exposing (Tone, Voice)



-- SERVER


{-| Messages for the server, delivered in this order. They have to go through a
single command because Elm runs the parts of a `Cmd.batch` in any order it likes.
-}
port send : List Encode.Value -> Cmd msg


port received : (Encode.Value -> msg) -> Sub msg


port socketClosed : (() -> msg) -> Sub msg



-- SOUND


{-| The background music. It loops until told otherwise.
-}
type alias Tune =
    { voices : List Voice
    , beatsPerMinute : Float
    , volume : Float
    }


port tones : List Tone -> Cmd msg


{-| `Nothing` is silence. A new tune picks up where the last one is, so tempo
and volume can change mid-song.
-}
port music : Maybe Tune -> Cmd msg


{-| Browsers only allow sound after a user gesture; call this during one.
-}
port unlockAudio : () -> Cmd msg



-- BROWSER


{-| Key codes whose default action should be suppressed; "\*" means all.
-}
port captureKeys : List String -> Cmd msg


{-| The window lost focus, so any held key may be released unnoticed.
-}
port blurred : (() -> msg) -> Sub msg


port saveSettings : Encode.Value -> Cmd msg


port setHash : String -> Cmd msg


port copyText : String -> Cmd msg
