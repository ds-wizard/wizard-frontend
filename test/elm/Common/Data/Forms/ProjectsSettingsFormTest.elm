module Common.Data.Forms.ProjectsSettingsFormTest exposing (suite)

{-| The project settings go through the form and come out as they went in,
the invitation settings with them: the server needs both on every save.
-}

import Common.Api.Models.Project.ProjectCreation exposing (ProjectCreation(..))
import Common.Api.Models.Project.ProjectSharing exposing (ProjectSharing(..))
import Common.Api.Models.Project.ProjectVisibility exposing (ProjectVisibility(..))
import Common.Api.Models.Settings.ProjectsSettings exposing (ProjectsSettings)
import Common.Data.Forms.ProjectsSettingsForm as ProjectsSettingsForm
import Expect
import Form
import Form.Field as Field
import Gettext
import Test exposing (Test, describe, test)


context : { locale : Gettext.Locale }
context =
    { locale = Gettext.defaultLocale }


settings : ProjectsSettings
settings =
    { projectVisibility = { enabled = True, defaultValue = Private }
    , projectSharing =
        { enabled = True
        , defaultValue = Restricted
        , anonymousEnabled = False
        , invitationsEnabled = True
        , invitationExpiration = 30
        }
    , projectCreation = TemplateAndCustom
    , summaryReport = { enabled = True }
    , projectTagging = { enabled = True, tags = [ "a", "b" ] }
    }


roundTrip : ProjectsSettings -> Maybe ProjectsSettings
roundTrip =
    Maybe.map ProjectsSettingsForm.toSettings << Form.getOutput << ProjectsSettingsForm.init context


setExpiration : String -> ProjectsSettings -> Maybe ProjectsSettings
setExpiration value value_settings =
    ProjectsSettingsForm.init context value_settings
        |> Form.update (ProjectsSettingsForm.validation context) (Form.Input "questionnaireSharingInvitationExpiration" Form.Text (Field.String value))
        |> Form.getOutput
        |> Maybe.map ProjectsSettingsForm.toSettings


withInvitations : Bool -> ProjectsSettings -> ProjectsSettings
withInvitations enabled value =
    let
        sharing =
            value.projectSharing
    in
    { value | projectSharing = { sharing | invitationsEnabled = enabled } }


suite : Test
suite =
    describe "ProjectsSettingsForm"
        [ test "the settings come out as they went in" <|
            \_ -> Expect.equal (Just settings) (roundTrip settings)
        , test "with invitations off, they come out as they went in too" <|
            \_ -> Expect.equal (Just (withInvitations False settings)) (roundTrip (withInvitations False settings))
        , test "an expiration outside 1 to 365 days is refused while invitations are on" <|
            \_ ->
                Expect.equal [ Nothing, Nothing, Nothing ]
                    (List.map (\value -> setExpiration value settings) [ "0", "366", "" ])
        , test "a hidden expiration that is not valid is sent as the default" <|
            \_ ->
                setExpiration "" (withInvitations False settings)
                    |> Maybe.map (.projectSharing >> .invitationExpiration)
                    |> Expect.equal (Just 14)
        ]
