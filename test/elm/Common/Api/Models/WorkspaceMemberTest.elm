module Common.Api.Models.WorkspaceMemberTest exposing (suite)

import Common.Api.Models.WorkspaceMember as WorkspaceMember
import Expect
import Json.Decode as D
import Test exposing (Test, describe, test)


member : String -> String
member affiliation =
    "{\"uuid\":\"9c3a7d41-8e2b-4f6a-b1d0-5e7c2a9f3b64\",\"firstName\":\"Jane\",\"lastName\":\"Doe\""
        ++ ",\"email\":\"jane@example.com\",\"imageUrl\":null,\"gravatarHash\":\"\""
        ++ affiliation
        ++ ",\"createdAt\":\"2026-01-01T00:00:00Z\""
        ++ ",\"role\":{\"uuid\":\"c4d2e8a1-7b35-4f90-a6e3-1d8f2c5b7a09\",\"name\":\"User\"}}"


affiliationOf : String -> Result D.Error (Maybe String)
affiliationOf json =
    D.decodeString (D.map .affiliation WorkspaceMember.decoder) json


suite : Test
suite =
    describe "WorkspaceMember.decoder"
        [ test "the affiliation of the member's profile" <|
            \_ ->
                affiliationOf (member ",\"affiliation\":\"Physics Department\"")
                    |> Expect.equal (Ok (Just "Physics Department"))
        , test "no affiliation when the profile has none" <|
            \_ ->
                affiliationOf (member ",\"affiliation\":null")
                    |> Expect.equal (Ok Nothing)
        , test "no affiliation when the server does not send it" <|
            \_ ->
                affiliationOf (member "")
                    |> Expect.equal (Ok Nothing)
        ]
