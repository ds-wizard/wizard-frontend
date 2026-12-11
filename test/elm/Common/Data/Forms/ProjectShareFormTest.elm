module Common.Data.Forms.ProjectShareFormTest exposing (suite)

{-| The share request carries the invitations only when they are on: the
server refuses a list while they are off, and leaving the key out changes none.
-}

import Common.Api.Models.ProjectPermission exposing (ProjectPermission(..))
import Common.Data.Forms.ProjectShareForm as ProjectShareForm exposing (ProjectShareForm)
import Common.Data.Forms.ProjectShareFormMemberPermType exposing (ProjectShareFormMemberPermType(..))
import Expect
import Json.Decode as D
import Test exposing (Test, describe, test)


form : ProjectShareForm
form =
    { visibilityEnabled = False
    , visibilityPermission = View
    , sharingEnabled = False
    , sharingPermission = View
    , permissions = []
    , invitations = [ { email = "jane@uni.org", perms = Editor } ]
    }


invitations : D.Decoder (Maybe (List ( String, List String )))
invitations =
    D.maybe (D.field "invitations" (D.list (D.map2 Tuple.pair (D.field "email" D.string) (D.field "perms" (D.list D.string)))))


suite : Test
suite =
    describe "ProjectShareForm.encode"
        [ test "with invitations on, the invitations are sent" <|
            \_ ->
                D.decodeValue invitations (ProjectShareForm.encode True form)
                    |> Expect.equal (Ok (Just [ ( "jane@uni.org", [ "VIEW", "COMMENT", "EDIT" ] ) ]))
        , test "with invitations on and none in the form, an empty list is sent" <|
            \_ ->
                D.decodeValue invitations (ProjectShareForm.encode True { form | invitations = [] })
                    |> Expect.equal (Ok (Just []))
        , test "with invitations off, the key is left out" <|
            \_ ->
                D.decodeValue invitations (ProjectShareForm.encode False form)
                    |> Expect.equal (Ok Nothing)
        ]
