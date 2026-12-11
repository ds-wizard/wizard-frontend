module Common.Api.Models.BootstrapConfig.ProjectConfig.ProjectSharingConfig exposing
    ( ProjectSharingConfig
    , decoder
    , default
    )

import Common.Api.Models.Project.ProjectSharing as ProjectSharing exposing (ProjectSharing)
import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D


type alias ProjectSharingConfig =
    { enabled : Bool
    , defaultValue : ProjectSharing
    , anonymousEnabled : Bool
    , invitationsEnabled : Bool
    , invitationExpiration : Int
    }


decoder : Decoder ProjectSharingConfig
decoder =
    D.succeed ProjectSharingConfig
        |> D.required "enabled" D.bool
        |> D.required "defaultValue" ProjectSharing.decoder
        |> D.required "anonymousEnabled" D.bool
        |> D.required "invitationsEnabled" D.bool
        |> D.required "invitationExpiration" D.int


default : ProjectSharingConfig
default =
    { enabled = True
    , defaultValue = ProjectSharing.Restricted
    , anonymousEnabled = False
    , invitationsEnabled = False
    , invitationExpiration = 14
    }
