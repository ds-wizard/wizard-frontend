module Common.Data.Forms.ProjectShareForm exposing
    ( ProjectShareForm
    , ProjectShareFormInvitation
    , encode
    , getInvitationEmails
    , getMemberUuids
    , init
    , initEmpty
    , validation
    )

import Common.Api.Models.Member as Member
import Common.Api.Models.Project.ProjectSharing as ProjectSharing
import Common.Api.Models.Project.ProjectVisibility as ProjectVisibility
import Common.Api.Models.ProjectCommon exposing (ProjectCommon)
import Common.Api.Models.ProjectPermission as ProjectPermission exposing (ProjectPermission)
import Common.Data.Forms.ProjectShareFormMemberPermType as ProjectShareFormMemberPermType exposing (ProjectShareFormMemberPermType)
import Common.Data.Forms.ProjectShareFormPermission as ProjectShareFormPermission exposing (ProjectShareFormPermission)
import Common.Utils.Form.FormError exposing (FormError)
import Form exposing (Form)
import Form.Field as Field
import Form.Validate as V exposing (Validation)
import Json.Encode as E


type alias ProjectShareForm =
    { visibilityEnabled : Bool
    , visibilityPermission : ProjectPermission
    , sharingEnabled : Bool
    , sharingPermission : ProjectPermission
    , permissions : List ProjectShareFormPermission
    , invitations : List ProjectShareFormInvitation
    }


{-| Somebody invited by email, who is not a member until they use the link.
-}
type alias ProjectShareFormInvitation =
    { email : String
    , perms : ProjectShareFormMemberPermType
    }


initEmpty : Form FormError ProjectShareForm
initEmpty =
    Form.initial [] validation


init : ProjectCommon -> Form FormError ProjectShareForm
init project =
    Form.initial (projectToFormInitials project) validation


getMemberUuids : Form FormError ProjectShareForm -> List String
getMemberUuids form =
    let
        indexes =
            Form.getListIndexes "permissions" form

        toMemberUuid index =
            Maybe.withDefault "" (Form.getFieldAsString ("permissions." ++ String.fromInt index ++ ".memberUuid") form).value
    in
    List.map toMemberUuid indexes


{-| The addresses of the invitations in the form, as they were typed.
-}
getInvitationEmails : Form FormError ProjectShareForm -> List String
getInvitationEmails form =
    let
        toEmail index =
            Maybe.withDefault "" (Form.getFieldAsString ("invitations." ++ String.fromInt index ++ ".email") form).value
    in
    List.map toEmail (Form.getListIndexes "invitations" form)


projectToFormInitials : ProjectCommon -> List ( String, Field.Field )
projectToFormInitials project =
    let
        ( visibilityEnabled, visibilityPermission ) =
            ProjectVisibility.toFormValues project.visibility

        ( sharingEnabled, sharingPermission ) =
            ProjectSharing.toFormValues project.sharing

        permissionFields =
            List.map ProjectShareFormPermission.initFromPermission <|
                List.sortWith (\p1 p2 -> Member.compare p1.member p2.member) project.permissions
    in
    [ ( "visibilityEnabled", Field.bool visibilityEnabled )
    , ( "visibilityPermission", ProjectPermission.field visibilityPermission )
    , ( "sharingEnabled", Field.bool sharingEnabled )
    , ( "sharingPermission", ProjectPermission.field sharingPermission )
    , ( "permissions", Field.list permissionFields )
    ]


validation : Validation FormError ProjectShareForm
validation =
    V.succeed ProjectShareForm
        |> V.andMap (V.field "visibilityEnabled" V.bool)
        |> V.andMap (V.field "visibilityPermission" ProjectPermission.validation)
        |> V.andMap (V.field "sharingEnabled" V.bool)
        |> V.andMap (V.field "sharingPermission" ProjectPermission.validation)
        |> V.andMap (V.field "permissions" (V.list ProjectShareFormPermission.validation))
        |> V.andMap (V.field "invitations" (V.list invitationValidation))


invitationValidation : Validation FormError ProjectShareFormInvitation
invitationValidation =
    V.map2 ProjectShareFormInvitation
        (V.field "email" V.email)
        (V.field "perms" ProjectShareFormMemberPermType.validation)


{-| The share request. The invitations are sent only when invitations are on:
the server then takes the list as the whole of them, and revokes the ones it
leaves out. With them off the key is left out, which changes none, as a list
of any kind would be refused.
-}
encode : Bool -> ProjectShareForm -> E.Value
encode invitationsEnabled form =
    let
        invitations =
            if invitationsEnabled then
                [ ( "invitations", E.list encodeInvitation form.invitations ) ]

            else
                []
    in
    E.object
        ([ ( "visibility", ProjectVisibility.encode (ProjectVisibility.fromFormValues form.visibilityEnabled form.visibilityPermission form.sharingEnabled form.sharingPermission) )
         , ( "sharing", ProjectSharing.encode (ProjectSharing.fromFormValues form.sharingEnabled form.sharingPermission) )
         , ( "permissions", E.list ProjectShareFormPermission.encode form.permissions )
         ]
            ++ invitations
        )


encodeInvitation : ProjectShareFormInvitation -> E.Value
encodeInvitation invitation =
    E.object
        [ ( "email", E.string invitation.email )
        , ( "perms", ProjectShareFormMemberPermType.encode invitation.perms )
        ]
