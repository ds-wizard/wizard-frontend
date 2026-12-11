module Common.Api.Models.ProjectInvitation exposing
    ( ProjectInvitation
    , decoder
    )

{-| An invitation to a project that nobody has used yet: an email address, the
permissions its holder will get, and how long the link is valid. Only the
project's owners receive them, with the project's detail.
-}

import Common.Api.Models.UserSuggestion as UserSuggestion exposing (UserSuggestion)
import Json.Decode as D exposing (Decoder)
import Json.Decode.Extra as D
import Json.Decode.Pipeline as D
import Time
import Uuid exposing (Uuid)


type alias ProjectInvitation =
    { uuid : Uuid
    , email : String
    , perms : List String
    , expiresAt : Time.Posix
    , invitedBy : Maybe UserSuggestion
    }


decoder : Decoder ProjectInvitation
decoder =
    D.succeed ProjectInvitation
        |> D.required "uuid" Uuid.decoder
        |> D.required "email" D.string
        |> D.required "perms" (D.list D.string)
        |> D.required "expiresAt" D.datetime
        |> D.optional "invitedBy" (D.maybe UserSuggestion.decoder) Nothing
