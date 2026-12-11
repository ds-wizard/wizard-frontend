module Common.Pages.Public.ProjectInvitation exposing
    ( Model
    , Msg
    , init
    , initialModel
    , update
    , view
    )

{-| The link in an invitation to a project, `/project-invitations/{hash}`.

**Logged in,** the invitation is taken up for the account at once and the
page goes on to the project, replacing itself in the history so Back does not
take it up again. The link decides who gets the project, not the address it
was sent to.

**Not logged in,** the page says who invited whom to what, with the address
masked, and offers to log in or, where registration is open, to sign up. The
login comes back here, whichever way it goes — password, an identity provider,
a second factor — and the invitation is then taken up as above. Signing up
through the page takes it up when the account is made.

An invitation that has expired, was revoked, or that invitations being turned
off has stopped, is no longer valid, and the page says only that.

-}

import ActionResult exposing (ActionResult(..))
import Browser.Navigation as Navigation
import Common.Api.ApiError as ApiError exposing (ApiError)
import Common.Api.Models.ProjectInvitationInfo exposing (ProjectInvitationInfo, ProjectInvitationState(..))
import Common.Api.ProjectInvitations as ProjectInvitationsApi
import Common.Components.Page as Page
import Common.Data.AppState exposing (AppState)
import Common.Data.Forms.ProjectShareFormMemberPermType as MemberPerms
import Common.Data.Session as Session
import Common.Data.UpdateConfig exposing (UpdateConfig)
import Common.Pages.Public.Layout as PublicLayout
import Common.Routes as Routes
import Common.Utils.RequestHelpers as RequestHelpers
import Gettext exposing (gettext)
import Html exposing (Html, p, strong, text)
import String.Format as String
import Ui.Alert as Alert
import Ui.Button as Button
import Ui.Layout as Layout
import Ui.Link as Link
import Uuid exposing (Uuid)


type alias Model =
    { hash : String
    , invitation : ActionResult (Maybe ProjectInvitationInfo)
    , accepting : ActionResult ()
    }


initialModel : String -> Model
initialModel hash =
    { hash = hash
    , invitation = Unset
    , accepting = Unset
    }


type Msg
    = GetInvitationCompleted (Result ApiError ProjectInvitationInfo)
    | AcceptCompleted (Result ApiError Uuid)


init : AppState -> String -> ( Model, Cmd Msg )
init appState hash =
    let
        model =
            initialModel hash
    in
    if Session.exists appState.session then
        ( { model | accepting = Loading }
        , ProjectInvitationsApi.postAccept appState hash AcceptCompleted
        )

    else
        ( { model | invitation = Loading }
        , ProjectInvitationsApi.get appState hash GetInvitationCompleted
        )


update : UpdateConfig Msg msg -> AppState -> Msg -> Model -> ( Model, Cmd msg )
update cfg appState msg model =
    case msg of
        GetInvitationCompleted result ->
            case result of
                Ok invitation ->
                    ( { model | invitation = Success (Just invitation) }, Cmd.none )

                Err error ->
                    if ApiError.isNotFound error then
                        -- Unknown or revoked: the same as any other invitation
                        -- that cannot be used any more.
                        ( { model | invitation = Success Nothing }, Cmd.none )

                    else
                        ( { model | invitation = ApiError.toActionResult appState (gettext "Unable to get the invitation." appState.locale) error }
                        , Cmd.none
                        )

        AcceptCompleted result ->
            case result of
                Ok projectUuid ->
                    ( model
                    , Navigation.replaceUrl appState.key (Routes.toUrl appState (Routes.projectsDetail projectUuid))
                    )

                Err error ->
                    let
                        accepting =
                            if ApiError.isNotFound error then
                                Error (noLongerValid appState)

                            else
                                ApiError.toActionResult appState (gettext "The invitation could not be accepted." appState.locale) error
                    in
                    ( { model | accepting = accepting }
                    , RequestHelpers.getResultCmd cfg.logoutMsg result
                    )


view : AppState -> Model -> Html Msg
view appState model =
    if Session.exists appState.session then
        viewAccepting appState model

    else
        viewInvitation appState model


{-| Taking the invitation up: loading, until the page goes on to the project,
or what went wrong, with the way to the application.
-}
viewAccepting : AppState -> Model -> Html Msg
viewAccepting appState model =
    case model.accepting of
        Error message ->
            panel appState
                [ Alert.toHtml (Alert.danger message)
                , Link.link { label = gettext "Go to dashboard" appState.locale, url = Routes.toUrl appState Routes.appHome }
                    |> Link.toHtml
                ]

        _ ->
            PublicLayout.app appState [ Page.actionResult appState (always (text "")) model.accepting ]


viewInvitation : AppState -> Model -> Html Msg
viewInvitation appState model =
    case model.invitation of
        Success (Just invitation) ->
            if invitation.state == ValidProjectInvitationState then
                viewValidInvitation appState model invitation

            else
                viewNoLongerValid appState

        Success Nothing ->
            viewNoLongerValid appState

        Error message ->
            panel appState [ Alert.toHtml (Alert.danger message) ]

        _ ->
            PublicLayout.app appState [ Page.actionResult appState (always (text "")) model.invitation ]


viewValidInvitation : AppState -> Model -> ProjectInvitationInfo -> Html Msg
viewValidInvitation appState model invitation =
    let
        projectName =
            strong [] [ text invitation.projectName ]

        role =
            strong [] [ text (MemberPerms.toLabel appState (MemberPerms.fromPerms invitation.perms)) ]

        invitedSentence =
            case invitation.inviter of
                Just inviter ->
                    String.formatHtml (gettext "%s invited you to the project %s with the role %s." appState.locale)
                        [ text (inviter.firstName ++ " " ++ inviter.lastName), projectName, role ]

                Nothing ->
                    String.formatHtml (gettext "You have been invited to the project %s with the role %s." appState.locale)
                        [ projectName, role ]

        invitationUrl =
            Routes.toUrl appState (Routes.publicProjectInvitation model.hash)

        logInButton =
            Button.linkPrimary (gettext "Log in" appState.locale) (Routes.toUrl appState (Routes.publicLogin (Just invitationUrl)))
                |> Button.withTestId "project-invitation_login"
                |> Button.toHtml

        signUpButton =
            if appState.config.authentication.registrationEnabled then
                [ Button.link (gettext "Sign up" appState.locale) (Routes.toUrl appState (Routes.publicSignupWithInvitation model.hash invitation.projectUuid))
                    |> Button.withTestId "project-invitation_signup"
                    |> Button.toHtml
                ]

            else
                []
    in
    panel appState
        [ p [] invitedSentence
        , p [] [ text (String.format (gettext "This invitation was sent to %s." appState.locale) [ invitation.maskedEmail ]) ]
        , Layout.inline (logInButton :: signUpButton)
        ]


viewNoLongerValid : AppState -> Html Msg
viewNoLongerValid appState =
    panel appState
        [ Alert.toHtml (Alert.info (noLongerValid appState) |> Alert.withTestId "project-invitation_not-valid")
        , Link.link { label = gettext "Log in" appState.locale, url = Routes.toUrl appState (Routes.publicLogin Nothing) }
            |> Link.toHtml
        ]


noLongerValid : AppState -> String
noLongerValid appState =
    gettext "This invitation is no longer valid." appState.locale


panel : AppState -> List (Html Msg) -> Html Msg
panel appState content =
    PublicLayout.panel appState
        { title = gettext "Project Invitation" appState.locale
        , content = content
        , intro = Nothing
        , aside = Nothing
        }
