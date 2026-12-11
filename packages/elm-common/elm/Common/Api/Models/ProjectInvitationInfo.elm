module Common.Api.Models.ProjectInvitationInfo exposing
    ( ProjectInvitationInfo
    , ProjectInvitationInfoInviter
    , ProjectInvitationState(..)
    , decoder
    )

{-| What the public invitation page may show about an invitation to someone
who is not logged in: no addresses, only the inviter's name and the invited
address masked.
-}

import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D
import Uuid exposing (Uuid)


type alias ProjectInvitationInfo =
    { projectUuid : Uuid
    , projectName : String
    , inviter : Maybe ProjectInvitationInfoInviter
    , maskedEmail : String
    , perms : List String
    , state : ProjectInvitationState
    }


type alias ProjectInvitationInfoInviter =
    { firstName : String
    , lastName : String
    }


type ProjectInvitationState
    = ValidProjectInvitationState
    | ExpiredProjectInvitationState
    | DisabledProjectInvitationState


decoder : Decoder ProjectInvitationInfo
decoder =
    D.succeed ProjectInvitationInfo
        |> D.required "projectUuid" Uuid.decoder
        |> D.required "projectName" D.string
        |> D.optional "inviter" (D.maybe inviterDecoder) Nothing
        |> D.required "maskedEmail" D.string
        |> D.required "perms" (D.list D.string)
        |> D.required "state" stateDecoder


inviterDecoder : Decoder ProjectInvitationInfoInviter
inviterDecoder =
    D.succeed ProjectInvitationInfoInviter
        |> D.required "firstName" D.string
        |> D.required "lastName" D.string


stateDecoder : Decoder ProjectInvitationState
stateDecoder =
    D.string
        |> D.andThen
            (\state ->
                case state of
                    "ValidProjectInvitationState" ->
                        D.succeed ValidProjectInvitationState

                    "ExpiredProjectInvitationState" ->
                        D.succeed ExpiredProjectInvitationState

                    "DisabledProjectInvitationState" ->
                        D.succeed DisabledProjectInvitationState

                    _ ->
                        D.fail ("Unknown project invitation state: " ++ state)
            )
