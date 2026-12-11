module Common.Api.ProjectInvitations exposing
    ( get
    , postAccept
    )

{-| The invitation link, `/project-invitations/{hash}`: what it is to anyone
who holds it, and taking it up for the account that is logged in.
-}

import Common.Api.Context as Context exposing (Context)
import Common.Api.Models.ProjectInvitationInfo as ProjectInvitationInfo exposing (ProjectInvitationInfo)
import Common.Api.Request as Request exposing (ToMsg)
import Json.Decode as D
import Url
import Uuid exposing (Uuid)


get : Context ctx -> String -> ToMsg ProjectInvitationInfo msg -> Cmd msg
get appState hash =
    Request.get (Context.toServerInfo appState) (url hash) ProjectInvitationInfo.decoder


{-| The project the invitation was to, which the current account is now a
member of.
-}
postAccept : Context ctx -> String -> ToMsg Uuid msg -> Cmd msg
postAccept appState hash =
    Request.postEmptyBody (Context.toServerInfo appState) (url hash ++ "/accept") (D.field "projectUuid" Uuid.decoder)


url : String -> String
url hash =
    "/project-invitations/" ++ Url.percentEncode hash
