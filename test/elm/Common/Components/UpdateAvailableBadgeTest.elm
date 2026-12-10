module Common.Components.UpdateAvailableBadgeTest exposing (suite)

import Common.Api.Models.BootstrapConfig as BootstrapConfig exposing (BootstrapConfig)
import Common.Api.Models.BootstrapConfig.UserConfig exposing (UserConfig)
import Common.Api.Models.RolePermission exposing (RolePermission)
import Common.Components.UpdateAvailableBadge as UpdateAvailableBadge
import Common.Data.Session as Session exposing (Session)
import Common.Data.WizardRolePermission as WizardRolePermission
import Common.Routes as Routes
import Dict
import Expect
import Gettext exposing (Locale)
import Html.Attributes as Attr
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, tag, text)
import Ui.Badge as Badge
import Uuid
import Version exposing (Version)


user : List RolePermission -> UserConfig
user permissions =
    { uuid = Uuid.nil
    , email = "ada@example.com"
    , firstName = "Ada"
    , lastName = "Admin"
    , organizationRole = { uuid = Uuid.nil, name = "Member", permissions = permissions }
    , workspaceRoles = Dict.empty
    , permissions = permissions
    , workspaceRoleHere = Nothing
    , imageUrl = Nothing
    , userGroupUuids = []
    , lastSeenNewsId = Nothing
    , pluginSettings = Dict.empty
    , affiliation = Nothing
    }


context : List RolePermission -> { config : BootstrapConfig, session : Session, locale : Locale }
context permissions =
    let
        config =
            BootstrapConfig.default
    in
    { config = { config | user = Just (user permissions) }
    , session = Session.init ""
    , locale = Gettext.defaultLocale
    }


item : String -> Maybe String -> { id : String, version : Version, remoteLatestVersion : Maybe Version }
item version remoteLatestVersion =
    { id = "org:km"
    , version = Maybe.withDefault (Version.create 0 0 0) (Version.fromString version)
    , remoteLatestVersion = Maybe.andThen Version.fromString remoteLatestVersion
    }


suite : Test
suite =
    describe "Common.Components.UpdateAvailableBadge"
        [ test "is not there without a newer version in the registry" <|
            \_ ->
                UpdateAvailableBadge.knowledgeModel (context [ WizardRolePermission.knowledgeModelsManage ]) Routes.toPath (item "1.0.0" Nothing)
                    |> Expect.equal Nothing
        , test "is not there when the registry's version is not newer" <|
            \_ ->
                UpdateAvailableBadge.knowledgeModel (context [ WizardRolePermission.knowledgeModelsManage ]) Routes.toPath (item "2.0.0" (Just "1.0.0"))
                    |> Expect.equal Nothing
        , test "links a knowledge model to the import of the newer version" <|
            \_ ->
                UpdateAvailableBadge.knowledgeModel (context [ WizardRolePermission.knowledgeModelsManage ]) Routes.toPath (item "1.0.0" (Just "2.0.0"))
                    |> Maybe.map (Badge.toHtml >> Query.fromHtml)
                    |> Maybe.map (Query.has [ tag "a", attribute (Attr.href (Routes.toPath (Routes.knowledgeModelsImport (Just "org:km:2.0.0")))), text "update available" ])
                    |> Maybe.withDefault (Expect.fail "no badge")
        , test "links a document template to the import of the newer version" <|
            \_ ->
                UpdateAvailableBadge.documentTemplate (context [ WizardRolePermission.documentTemplatesManage ]) Routes.toPath (item "1.0.0" (Just "2.0.0"))
                    |> Maybe.map (Badge.toHtml >> Query.fromHtml)
                    |> Maybe.map (Query.has [ tag "a", attribute (Attr.href (Routes.toPath (Routes.documentTemplatesImport (Just "org:km:2.0.0")))), text "update available" ])
                    |> Maybe.withDefault (Expect.fail "no badge")
        , test "is a plain badge for those who cannot import" <|
            \_ ->
                UpdateAvailableBadge.knowledgeModel (context []) Routes.toPath (item "1.0.0" (Just "2.0.0"))
                    |> Maybe.map (Badge.toHtml >> Query.fromHtml)
                    |> Maybe.map (Query.has [ tag "span", text "update available" ])
                    |> Maybe.withDefault (Expect.fail "no badge")
        ]
