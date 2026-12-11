module Common.Api.Models.ProjectInvitationTest exposing (suite)

import Common.Api.Models.ProjectInvitation as ProjectInvitation
import Common.Api.Models.ProjectInvitationInfo as ProjectInvitationInfo exposing (ProjectInvitationState(..))
import Expect
import Json.Decode as D
import Test exposing (Test, describe, test)
import Time
import Uuid


projectUuid : String
projectUuid =
    "9c3a7d41-8e2b-4f6a-b1d0-5e7c2a9f3b64"


info : String -> String -> String
info inviter state =
    "{\"projectUuid\":\""
        ++ projectUuid
        ++ "\",\"projectName\":\"Project X\",\"inviter\":"
        ++ inviter
        ++ ",\"maskedEmail\":\"j***@uni.org\",\"perms\":[\"VIEW\",\"EDIT\"],\"state\":\""
        ++ state
        ++ "\"}"


suite : Test
suite =
    describe "Project invitations"
        [ describe "ProjectInvitationInfo.decoder"
            [ test "a valid invitation, with its project and inviter" <|
                \_ ->
                    D.decodeString ProjectInvitationInfo.decoder (info "{\"firstName\":\"Jane\",\"lastName\":\"Doe\"}" "ValidProjectInvitationState")
                        |> Expect.equal
                            (Ok
                                { projectUuid = Uuid.fromUuidString projectUuid
                                , projectName = "Project X"
                                , inviter = Just { firstName = "Jane", lastName = "Doe" }
                                , maskedEmail = "j***@uni.org"
                                , perms = [ "VIEW", "EDIT" ]
                                , state = ValidProjectInvitationState
                                }
                            )
            , test "every state" <|
                \_ ->
                    [ "ValidProjectInvitationState", "ExpiredProjectInvitationState", "DisabledProjectInvitationState" ]
                        |> List.map (D.decodeString (D.map .state ProjectInvitationInfo.decoder) << info "null")
                        |> Expect.equal [ Ok ValidProjectInvitationState, Ok ExpiredProjectInvitationState, Ok DisabledProjectInvitationState ]
            , test "an inviter who is gone" <|
                \_ ->
                    D.decodeString (D.map .inviter ProjectInvitationInfo.decoder) (info "null" "ValidProjectInvitationState")
                        |> Expect.equal (Ok Nothing)
            , test "the project is required" <|
                \_ ->
                    D.decodeString ProjectInvitationInfo.decoder "{\"projectName\":\"Project X\",\"inviter\":null,\"maskedEmail\":\"j***@uni.org\",\"perms\":[],\"state\":\"ValidProjectInvitationState\"}"
                        |> Result.toMaybe
                        |> Expect.equal Nothing
            ]
        , describe "ProjectInvitation.decoder"
            [ test "a pending invitation" <|
                \_ ->
                    D.decodeString ProjectInvitation.decoder
                        ("{\"uuid\":\"" ++ projectUuid ++ "\",\"email\":\"jane@uni.org\",\"perms\":[\"VIEW\"],\"expiresAt\":\"2026-12-25T00:00:00Z\",\"invitedBy\":null}")
                        |> Result.map (\invitation -> ( invitation.email, Time.posixToMillis invitation.expiresAt, invitation.invitedBy ))
                        |> Expect.equal (Ok ( "jane@uni.org", 1798156800000, Nothing ))
            ]
        ]
