module Common.Pages.Projects.Components.ShareModal exposing
    ( Candidate
    , Model
    , Msg
    , ShareData
    , UpdateConfig
    , initialModel
    , open
    , subscriptions
    , update
    , view
    )

{-| "Share Project": who the project belongs to, who else may open it, and what
each of them may do with it.

It lives beside the other project components rather than under `Detail/`,
because everything in `Dsw/Pages/Projects/Detail/` is a tab of the project — a
route with a body — and this is a dialog the header opens.

The dialog is a form (`Ui.Modal.withForm`), so Cmd/Ctrl+Enter anywhere in it
saves and the submit is busy while the request is out. What it saves is one request:
`ProjectsApi.putShare` takes the visibility, the public link and the whole list
of members at once, and the page is handed the same three back as `ShareData`
so the header can say how the project is shared without loading it again.

**Two lists, one field.** Users and user groups are one `permissions` list in
the form, shown as two lists on the screen — the member's uuid says which of
them a row belongs to, exactly as the wizard did. Each list is added to by a
`Common.Components.TypeHint` over the suggestion endpoints, filtered by the
uuids the form already holds so nobody is offered twice. In a workspace a
project is shared only with its members — a share with anybody else could not
be added — so the users come from the members of the workspace the reader is
in (`appState.workspaceUuid`).

**The last owner cannot be removed.** A project with nobody who may administer
it cannot be shared, renamed or deleted again, so the row that is the only
owner keeps its permission. Its permission and its Remove button are both
unavailable with the reason as their tooltip (`Field.withDisabledReason`,
`Button.withDisabledReason`) — still focusable, so the reason reaches a keyboard
and a screen reader and not only a pointer.

**Inviting by email.** When the organization or the workspace allows it,
the users' picker also offers to invite the address typed into it: an
`InviteEmail` among the suggestions, after them, as the search matches parts
of names and addresses and a suggestion does not show its address. Choosing it
adds a pending row to a second list of the form, `invitations`, saved with the
same request. The pending invitations a project already has come only with its
detail, so the dialog loads them itself when it opens; until they are there, it
offers no invitations and sends none, since the server takes the list it is
sent as the whole of them.

**No selects inside sentences.** "Other logged-in users can [view] the
project." is not a `select` inside a sentence, which the design system has no
room for: a select is a labeled field. The words are the label instead,
and the toggle above it still decides whether the field is there at all.

-}

import ActionResult exposing (ActionResult(..))
import Browser.Dom as BrowserDom
import Common.Api.ApiError as ApiError exposing (ApiError)
import Common.Api.Models.Member as Member
import Common.Api.Models.Pagination exposing (Pagination)
import Common.Api.Models.Permission exposing (Permission)
import Common.Api.Models.Project.ProjectSharing as ProjectSharing exposing (ProjectSharing)
import Common.Api.Models.Project.ProjectVisibility as ProjectVisibility exposing (ProjectVisibility)
import Common.Api.Models.ProjectCommon exposing (ProjectCommon)
import Common.Api.Models.ProjectInvitation exposing (ProjectInvitation)
import Common.Api.Models.ProjectPermission as ProjectPermission
import Common.Api.Models.User as User
import Common.Api.Models.UserGroupSuggestion exposing (UserGroupSuggestion)
import Common.Api.Models.UserSuggestion exposing (UserSuggestion)
import Common.Api.Projects as ProjectsApi
import Common.Api.Request exposing (ToMsg)
import Common.Api.UserGroups as UserGroupsApi
import Common.Api.Users as UsersApi
import Common.Api.Workspaces as WorkspacesApi
import Common.Components.Copyable as Copyable
import Common.Components.Form as Form
import Common.Components.Form.Field as FormField
import Common.Components.GuideLink as GuideLink
import Common.Components.ItemSummary exposing (Item)
import Common.Components.TypeHint as TypeHint
import Common.Components.UserAvatar as UserAvatar
import Common.Data.AppState as AppState exposing (AppState)
import Common.Data.Feature as Feature
import Common.Data.Forms.ProjectShareForm as ProjectShareForm exposing (ProjectShareForm)
import Common.Data.Forms.ProjectShareFormMemberPermType as MemberPerms
import Common.Data.Forms.ProjectShareFormMemberType as MemberType exposing (ProjectShareFormMemberType(..))
import Common.Data.GuideLinks as GuideLinks
import Common.Data.PaginationQueryString exposing (PaginationQueryString)
import Common.Routes as Routes
import Common.Utils.Form.FormError exposing (FormError)
import Common.Utils.RequestHelpers as RequestHelpers
import Common.Utils.TimeUtils as TimeUtils
import Dict exposing (Dict)
import Form as ElmForm exposing (Form)
import Form.Field
import Form.Validate
import Gettext exposing (gettext)
import Html exposing (Html)
import List.Extra as List
import String.Format as String
import Task
import Task.Extra as Task
import Time
import Ui.Alert as Alert
import Ui.Badge as Badge
import Ui.Button as Button
import Ui.Copy as Copy
import Ui.Form as UiForm
import Ui.Icon as Icon
import Ui.ItemIcon as ItemIcon
import Ui.Layout as Layout
import Ui.ListItem as ListItem
import Ui.Modal as Modal
import Ui.Separator as Separator
import Ui.Text as Text
import Uuid exposing (Uuid)



-- MODEL


type alias Model =
    { visible : Bool
    , savingSharing : ActionResult String
    , projectShareForm : Form FormError ProjectShareForm
    , projectUuid : Uuid
    , userTypeHint : TypeHint.Model Candidate
    , userGroupTypeHint : TypeHint.Model UserGroupSuggestion
    , users : List UserSuggestion
    , userGroups : List UserGroupSuggestion
    , invitations : ActionResult (List ProjectInvitation)
    , resending : Dict String (ActionResult String)
    , copy : Copy.Model
    }


{-| What the users' picker offers: somebody who has an account, or to invite
the address that was typed.

`noMatch` is whether the search found nobody at all, which the option then
says: the owner may have expected the person to be there.

-}
type Candidate
    = ExistingUser UserSuggestion
    | InviteEmail { email : String, noMatch : Bool }


initialModel : Model
initialModel =
    { visible = False
    , savingSharing = Unset
    , projectShareForm = ProjectShareForm.initEmpty
    , projectUuid = Uuid.nil
    , userTypeHint = TypeHint.init
    , userGroupTypeHint = TypeHint.init
    , users = []
    , userGroups = []
    , invitations = Unset
    , resending = Dict.empty
    , copy = Copy.init
    }


{-| The dialog is filled from the project every time it is opened, so it never
shows what the project looked like the last time somebody shared it.

The members it knows about start as the ones the project already has: a row
shows a name and a picture, and the form field holds only a uuid.

-}
setProject : ProjectCommon -> Model -> Model
setProject project model =
    { model
        | projectShareForm = ProjectShareForm.init project
        , projectUuid = project.uuid
        , users = List.filterMap (.member >> Member.toUserSuggestion) project.permissions
        , userGroups = List.filterMap (.member >> Member.toUserGroupSuggestion) project.permissions
        , savingSharing = Unset
        , invitations = Unset
        , resending = Dict.empty
    }



-- UPDATE


type Msg
    = Open ProjectCommon
    | Close
    | FormMsg ElmForm.Msg
    | UserTypeHintMsg (TypeHint.Msg Candidate)
    | UserGroupTypeHintMsg (TypeHint.Msg UserGroupSuggestion)
    | AddCandidate Candidate
    | AddUserGroup UserGroupSuggestion
    | GetInvitationsCompleted Uuid (Result ApiError (List ProjectInvitation))
    | ResendInvitation Uuid
    | ResendInvitationCompleted Uuid (Result ApiError ())
    | PutShareCompleted Bool ShareData (Result ApiError ())
    | GetProjectCompleted ShareData (Result ApiError ProjectCommon)
    | CopyMsg Copy.Msg
    | NoOp


{-| Opened by the project's page, with the project to share.
-}
open : ProjectCommon -> Msg
open =
    Open


type alias UpdateConfig msg =
    { wrapMsg : Msg -> msg
    , logoutMsg : msg
    , projectUuid : Uuid
    , onSaveMsg : ShareData -> msg
    }


{-| What the page needs to redraw its header: the same three things
`ProjectCommon.updateWithShareData` takes.
-}
type alias ShareData =
    { permissions : List Permission
    , sharing : ProjectSharing
    , visibility : ProjectVisibility
    }


update : UpdateConfig msg -> AppState -> Msg -> Model -> ( Model, Cmd msg )
update cfg appState msg model =
    case msg of
        Open project ->
            let
                opened =
                    setProject project { model | visible = True }
            in
            if Feature.projectInvitations appState then
                ( { opened | invitations = Loading }
                , ProjectsApi.getInvitations appState project.uuid (cfg.wrapMsg << GetInvitationsCompleted project.uuid)
                )

            else
                ( { opened | invitations = Success [] }, Cmd.none )

        Close ->
            -- The dialog gives focus back to the button that opened it, so
            -- there is nothing to move here.
            ( { model | visible = False, savingSharing = Unset }, Cmd.none )

        FormMsg formMsg ->
            handleFormMsg cfg appState formMsg model

        UserTypeHintMsg typeHintMsg ->
            let
                ( userTypeHint, cmd ) =
                    TypeHint.update appState
                        { wrapMsg = cfg.wrapMsg << UserTypeHintMsg
                        , getTypeHints = getCandidates appState (canInvite appState model)
                        , getError = gettext "Unable to get users." appState.locale
                        , setReply = cfg.wrapMsg << AddCandidate
                        , clearReply = Nothing
                        , filterResults = Just (notInForm model)
                        , logoutMsg = cfg.logoutMsg
                        , id = usersFieldId
                        , toKey = candidateKey
                        }
                        typeHintMsg
                        model.userTypeHint
            in
            ( { model | userTypeHint = userTypeHint }, cmd )

        UserGroupTypeHintMsg typeHintMsg ->
            let
                ( userGroupTypeHint, cmd ) =
                    TypeHint.update appState
                        { wrapMsg = cfg.wrapMsg << UserGroupTypeHintMsg
                        , getTypeHints = UserGroupsApi.getUserGroupsSuggestions appState
                        , getError = gettext "Unable to get user groups." appState.locale
                        , setReply = cfg.wrapMsg << AddUserGroup
                        , clearReply = Nothing
                        , filterResults = Just (notAlreadyAMember model << .uuid)
                        , logoutMsg = cfg.logoutMsg
                        , id = userGroupsFieldId
                        , toKey = Uuid.toString << .uuid
                        }
                        typeHintMsg
                        model.userGroupTypeHint
            in
            ( { model | userGroupTypeHint = userGroupTypeHint }, cmd )

        AddCandidate candidate ->
            -- The picker is emptied again: it is the way to add somebody, not
            -- a field holding a value, and the person just added is now a row.
            let
                emptied =
                    { model | userTypeHint = TypeHint.setSelected Nothing model.userTypeHint }
            in
            case candidate of
                ExistingUser user ->
                    ( { emptied
                        | projectShareForm = appendMember UserProjectPermType user.uuid model.projectShareForm
                        , users = List.uniqueBy (Uuid.toString << .uuid) (user :: model.users)
                      }
                    , Cmd.none
                    )

                InviteEmail invite ->
                    ( { emptied | projectShareForm = appendInvitation invite.email MemberPerms.Viewer model.projectShareForm }
                    , Cmd.none
                    )

        AddUserGroup userGroup ->
            ( { model
                | userGroupTypeHint = TypeHint.setSelected Nothing model.userGroupTypeHint
                , projectShareForm = appendMember UserGroupProjectPermType userGroup.uuid model.projectShareForm
                , userGroups = List.uniqueBy (Uuid.toString << .uuid) (userGroup :: model.userGroups)
              }
            , Cmd.none
            )

        GetInvitationsCompleted projectUuid result ->
            if projectUuid == model.projectUuid && ActionResult.isLoading model.invitations then
                case result of
                    Ok invitations ->
                        ( { model
                            | invitations = Success invitations
                            , projectShareForm =
                                List.foldl
                                    (\invitation -> appendInvitation invitation.email (MemberPerms.fromPerms invitation.perms))
                                    model.projectShareForm
                                    invitations
                          }
                        , Cmd.none
                        )

                    Err error ->
                        ( { model | invitations = ApiError.toActionResult appState (gettext "Unable to get pending invitations." appState.locale) error }
                        , RequestHelpers.getResultCmd cfg.logoutMsg result
                        )

            else
                ( model, Cmd.none )

        ResendInvitation invitationUuid ->
            ( { model | resending = Dict.insert (Uuid.toString invitationUuid) Loading model.resending }
            , ProjectsApi.postInvitationResend appState model.projectUuid invitationUuid (cfg.wrapMsg << ResendInvitationCompleted invitationUuid)
            )

        ResendInvitationCompleted invitationUuid result ->
            case result of
                Ok _ ->
                    let
                        -- The server answers with nothing, so the new expiry
                        -- is the one it gives a new invitation; reopening
                        -- the dialog shows its exact value.
                        renewed invitation =
                            if invitation.uuid == invitationUuid then
                                { invitation | expiresAt = invitationExpiry appState }

                            else
                                invitation
                    in
                    ( { model
                        | resending = Dict.insert (Uuid.toString invitationUuid) (Success "") model.resending
                        , invitations = ActionResult.map (List.map renewed) model.invitations
                      }
                    , Cmd.none
                    )

                Err error ->
                    ( { model | resending = Dict.insert (Uuid.toString invitationUuid) (ApiError.toActionResult appState (gettext "The invitation could not be sent again." appState.locale) error) model.resending }
                    , RequestHelpers.getResultCmd cfg.logoutMsg result
                    )

        PutShareCompleted reload shareData result ->
            case result of
                Ok _ ->
                    if reload then
                        -- An invited address may have been somebody's in the
                        -- workspace, who is now a member this dialog never saw
                        -- as a suggestion: the header learns who from the
                        -- project itself.
                        ( model
                        , ProjectsApi.get appState cfg.projectUuid (cfg.wrapMsg << GetProjectCompleted shareData)
                        )

                    else
                        ( { model | visible = False, savingSharing = Unset }
                        , Task.dispatch (cfg.onSaveMsg shareData)
                        )

                Err error ->
                    ( { model | savingSharing = ApiError.toActionResult appState (gettext "Project sharing could not be saved." appState.locale) error }
                    , Cmd.batch
                        [ Form.focusErrorSummary
                        , RequestHelpers.getResultCmd cfg.logoutMsg result
                        ]
                    )

        GetProjectCompleted shareData result ->
            let
                -- The sharing was saved either way; without the project, the
                -- header has what the dialog knew.
                savedShareData =
                    case result of
                        Ok project ->
                            { permissions = project.permissions
                            , sharing = project.sharing
                            , visibility = project.visibility
                            }

                        Err _ ->
                            shareData
            in
            ( { model | visible = False, savingSharing = Unset }
            , Task.dispatch (cfg.onSaveMsg savedShareData)
            )

        CopyMsg copyMsg ->
            let
                ( copy, cmd ) =
                    Copy.update copyMsg model.copy
            in
            ( { model | copy = copy }, Cmd.map (cfg.wrapMsg << CopyMsg) cmd )

        NoOp ->
            ( model, Cmd.none )


handleFormMsg : UpdateConfig msg -> AppState -> ElmForm.Msg -> Model -> ( Model, Cmd msg )
handleFormMsg cfg appState formMsg model =
    case ( formMsg, ElmForm.getOutput model.projectShareForm ) of
        ( ElmForm.Submit, Just form ) ->
            let
                withInvitations =
                    canInvite appState model
            in
            ( { model | savingSharing = Loading }
            , ProjectsApi.putShare appState
                cfg.projectUuid
                (ProjectShareForm.encode withInvitations form)
                (cfg.wrapMsg << PutShareCompleted (withInvitations && not (List.isEmpty form.invitations)) (toShareData model form))
            )

        _ ->
            let
                projectShareForm =
                    ElmForm.update ProjectShareForm.validation formMsg model.projectShareForm
            in
            ( { model | projectShareForm = projectShareForm }
            , case formMsg of
                ElmForm.RemoveItem removedField index ->
                    if removedField == permissionsField || removedField == invitationsField then
                        -- The button that was pressed went with its row, so
                        -- focus moves to the row that took its place.
                        Cmd.map cfg.wrapMsg (focusAfterRemove removedField index projectShareForm)

                    else
                        Cmd.none

                _ ->
                    Cmd.none
            )


{-| A new row for somebody who has just been picked, as a viewer — the least a
member can be given, which is what the wizard added them as too.
-}
appendMember : ProjectShareFormMemberType -> Uuid -> Form FormError ProjectShareForm -> Form FormError ProjectShareForm
appendMember memberType memberUuid form =
    let
        index =
            List.length (ElmForm.getListIndexes permissionsField form)

        setString field value =
            ElmForm.Input (permissionPath index field) ElmForm.Text (Form.Field.String value)
    in
    List.foldl (ElmForm.update ProjectShareForm.validation)
        form
        [ ElmForm.Append permissionsField
        , setString "memberUuid" (Uuid.toString memberUuid)
        , setString "memberType" (MemberType.toString memberType)
        , setString "perms" (MemberPerms.toString MemberPerms.Viewer)
        ]


{-| A pending row for an address, as a viewer like a member just added. It is
sent when the dialog is saved.
-}
appendInvitation : String -> MemberPerms.ProjectShareFormMemberPermType -> Form FormError ProjectShareForm -> Form FormError ProjectShareForm
appendInvitation email perms form =
    let
        index =
            List.length (ElmForm.getListIndexes invitationsField form)

        setString field value =
            ElmForm.Input (invitationPath index field) ElmForm.Text (Form.Field.String value)
    in
    List.foldl (ElmForm.update ProjectShareForm.validation)
        form
        [ ElmForm.Append invitationsField
        , setString "email" email
        , setString "perms" (MemberPerms.toString perms)
        ]


{-| The permission of the row that is now where the removed one was, or of the
one before it when the last row went. Nothing to focus when no rows are left:
the dialog holds focus, and Tab from there reaches its first control.
-}
focusAfterRemove : String -> Int -> Form FormError ProjectShareForm -> Cmd Msg
focusAfterRemove listField removed form =
    let
        remaining =
            List.length (ElmForm.getListIndexes listField form)
    in
    if remaining == 0 then
        Cmd.none

    else
        Task.attempt (always NoOp)
            (BrowserDom.focus (FormField.fieldId (listField ++ "." ++ String.fromInt (min removed (remaining - 1)) ++ ".perms")))


notAlreadyAMember : Model -> Uuid -> Bool
notAlreadyAMember model uuid =
    List.notMember (Uuid.toString uuid) (ProjectShareForm.getMemberUuids model.projectShareForm)


notInForm : Model -> Candidate -> Bool
notInForm model candidate =
    case candidate of
        ExistingUser user ->
            notAlreadyAMember model user.uuid

        InviteEmail invite ->
            List.notMember invite.email (List.map String.toLower (ProjectShareForm.getInvitationEmails model.projectShareForm))


candidateKey : Candidate -> String
candidateKey candidate =
    case candidate of
        ExistingUser user ->
            Uuid.toString user.uuid

        InviteEmail invite ->
            "invite-" ++ invite.email


{-| New invitations may be added, and the save carries the invitations: they
are allowed, and the ones the project already has are loaded. Without them,
the list saved would revoke every invitation it left out.
-}
canInvite : AppState -> Model -> Bool
canInvite appState model =
    Feature.projectInvitations appState && ActionResult.isSuccess model.invitations


{-| The users the search finds and, when the query is an email address and
invitations may be added, the offer to invite it after them.
-}
getCandidates : AppState -> Bool -> PaginationQueryString -> ToMsg (Pagination Candidate) msg -> Cmd msg
getCandidates appState invitationsAllowed qs toMsg =
    let
        getSuggestions =
            case appState.workspaceUuid of
                Just workspaceUuid ->
                    WorkspacesApi.getMemberSuggestions appState workspaceUuid

                Nothing ->
                    UsersApi.getUsersSuggestions appState

        email =
            String.toLower (String.trim (Maybe.withDefault "" qs.q))

        invite users =
            if invitationsAllowed && isEmail email then
                [ InviteEmail { email = email, noMatch = List.isEmpty users } ]

            else
                []

        toCandidates pagination =
            { items = List.map ExistingUser pagination.items ++ invite pagination.items
            , page = pagination.page
            }
    in
    getSuggestions qs (toMsg << Result.map toCandidates)


{-| The form's own test of an address, so an address that may be invited is
also one the form accepts.
-}
isEmail : String -> Bool
isEmail value =
    case Form.Validate.email (Form.Field.value (Form.Field.String value)) of
        Ok _ ->
            True

        Err _ ->
            False


{-| When an invitation sent now would expire.
-}
invitationExpiry : AppState -> Time.Posix
invitationExpiry appState =
    Time.millisToPosix
        (Time.posixToMillis appState.currentTime
            + appState.config.project.projectSharing.invitationExpiration
            * 24
            * 60
            * 60
            * 1000
        )


toShareData : Model -> ProjectShareForm -> ShareData
toShareData model form =
    let
        toMember formPermission =
            case formPermission.memberType of
                UserProjectPermType ->
                    Maybe.map Member.userMember
                        (List.find (.uuid >> (==) formPermission.memberUuid) model.users)

                UserGroupProjectPermType ->
                    Maybe.map Member.userGroupMember
                        (List.find (.uuid >> (==) formPermission.memberUuid) model.userGroups)

        toPermission formPermission =
            Maybe.map
                (\member -> { member = member, perms = MemberPerms.toPerms formPermission.perms })
                (toMember formPermission)
    in
    { permissions = List.filterMap toPermission form.permissions
    , sharing = ProjectSharing.fromFormValues form.sharingEnabled form.sharingPermission
    , visibility = ProjectVisibility.fromFormValues form.visibilityEnabled form.visibilityPermission form.sharingEnabled form.sharingPermission
    }



-- FIELDS


permissionsField : String
permissionsField =
    "permissions"


permissionPath : Int -> String -> String
permissionPath index field =
    permissionsField ++ "." ++ String.fromInt index ++ "." ++ field


invitationsField : String
invitationsField =
    "invitations"


invitationPath : Int -> String -> String
invitationPath index field =
    invitationsField ++ "." ++ String.fromInt index ++ "." ++ field


usersFieldId : String
usersFieldId =
    "projectShareUsers"


userGroupsFieldId : String
userGroupsFieldId =
    "projectShareUserGroups"



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Sub.map UserTypeHintMsg (TypeHint.subscriptions model.userTypeHint)
        , Sub.map UserGroupTypeHintMsg (TypeHint.subscriptions model.userGroupTypeHint)
        ]



-- VIEW


view : AppState -> Model -> Html Msg
view appState model =
    Modal.plain
        { title = gettext "Share Project" appState.locale
        , open = model.visible
        , onClose = Close
        , body = body appState model
        }
        |> Modal.withForm
            { onSubmit = FormMsg ElmForm.Submit
            , submitLabel = gettext "Save" appState.locale
            }
        |> Modal.withLoading (ActionResult.isLoading model.savingSharing)
        |> Modal.withCancelLabel (gettext "Cancel" appState.locale)
        |> Modal.withHeaderAction (GuideLink.button appState (AppState.toServerInfo appState) GuideLinks.projectsSharing)
        -- Opened to see who has the project as much as to change it, and the
        -- first field is a picker that drops its suggestions over that list on
        -- focus.
        |> Modal.withFocusOnTitle
        |> Modal.withTestId "project-share"
        |> Modal.toHtml


{-| The people first, then what everybody else may do. The guide is the
header's, at the end of the title's line, as it is on a page.
-}
body : AppState -> Model -> List (Html Msg)
body appState model =
    let
        sections =
            List.filterNot List.isEmpty
                [ userGroupsSection appState model
                , usersSection appState model
                , permissionsSection appState model
                ]
    in
    [ Form.errorSummary model.savingSharing
    , Layout.stack
        (List.intersperse Separator.line (List.map Layout.stack sections))
    ]



-- VIEW - MEMBERS


{-| The groups a project is shared with, and the picker to add one.
-}
userGroupsSection : AppState -> Model -> List (Html Msg)
userGroupsSection appState model =
    TypeHint.view appState
        { id = userGroupsFieldId
        , label = gettext "User Groups" appState.locale
        , placeholder = gettext "Add user group" appState.locale
        , required = False
        , error = Nothing
        , hint = Nothing
        , clearable = False
        , viewItem =
            \userGroup ->
                { label = userGroup.name
                , code = Nothing
                , badges = []
                , description = userGroup.description
                , icon = Nothing
                }
        , toKey = Uuid.toString << .uuid
        , wrapMsg = UserGroupTypeHintMsg
        }
        model.userGroupTypeHint
        :: memberList (userGroupRow appState model) model


{-| The users a project is shared with and, after them, the people invited by
email who have not used their link yet: one list, as both are people.
-}
usersSection : AppState -> Model -> List (Html Msg)
usersSection appState model =
    let
        -- An invitation does not let anybody sign up where registration is
        -- closed, which the owner might expect it to.
        hint =
            if Feature.projectInvitations appState && not appState.config.authentication.registrationEnabled then
                Just (gettext "Only people who can already log in will be able to accept an invitation." appState.locale)

            else
                Nothing

        typeHint =
            TypeHint.view appState
                { id = usersFieldId
                , label = gettext "Users" appState.locale
                , placeholder =
                    if canInvite appState model then
                        gettext "Add users or invite by email" appState.locale

                    else
                        gettext "Add users" appState.locale
                , required = False
                , error = Nothing
                , hint = hint
                , clearable = False
                , viewItem = viewCandidate appState
                , toKey = candidateKey
                , wrapMsg = UserTypeHintMsg
                }
                model.userTypeHint

        rows =
            List.filterMap (userRow appState model) (ElmForm.getListIndexes permissionsField model.projectShareForm)
                ++ List.map (invitationRow appState model) (ElmForm.getListIndexes invitationsField model.projectShareForm)

        errors =
            List.map (Alert.toHtml << Alert.danger)
                (List.filterMap errorMessage (ActionResult.map (always "") model.invitations :: Dict.values model.resending))
    in
    typeHint
        :: errors
        ++ (if List.isEmpty rows then
                []

            else
                [ ListItem.tiles rows ]
           )


viewCandidate : AppState -> Candidate -> Item
viewCandidate appState candidate =
    case candidate of
        ExistingUser user ->
            { label = User.fullName user
            , code = Nothing
            , badges = []
            , description = user.affiliation
            , icon =
                Just
                    (UserAvatar.user
                        { firstName = user.firstName
                        , lastName = user.lastName
                        , imageUrl = user.imageUrl
                        , gravatarHash = Just user.gravatarHash
                        }
                    )
            }

        InviteEmail invite ->
            { label = String.format (gettext "Invite %s" appState.locale) [ invite.email ]
            , code = Nothing
            , badges = []
            , description =
                if invite.noMatch then
                    case appState.workspaceUuid of
                        Just _ ->
                            Just (gettext "No workspace member with this email found" appState.locale)

                        Nothing ->
                            Just (gettext "No user with this email found" appState.locale)

                else
                    Nothing
            , icon = Just (invitationIcon invite.email)
            }


errorMessage : ActionResult a -> Maybe String
errorMessage result =
    case result of
        Error message ->
            Just message

        _ ->
            Nothing


invitationIcon : String -> ItemIcon.ItemIcon
invitationIcon email =
    ItemIcon.view email
        |> ItemIcon.withGlyph (Icon.solid "fa-envelope")


{-| Somebody invited and not in yet: the address, that the invitation is
pending, and until when it is valid — or that it is sent on Save, for one
added just now.
-}
invitationRow : AppState -> Model -> Int -> ListItem.ListItem Msg
invitationRow appState model index =
    let
        email =
            Maybe.withDefault "" (ElmForm.getFieldAsString (invitationPath index "email") model.projectShareForm).value

        stored =
            storedInvitation email model

        status =
            case stored of
                Just invitation ->
                    String.format (gettext "Expires %s" appState.locale)
                        [ TimeUtils.toReadableDate appState.timeZone invitation.expiresAt ]

                Nothing ->
                    gettext "Sent when you save" appState.locale
    in
    ListItem.item (Html.text email)
        |> ListItem.withIcon (ItemIcon.toHtml (invitationIcon email))
        |> ListItem.withFragments
            [ Badge.toHtml (Badge.warning (gettext "Pending" appState.locale))
            , Text.muted status
            ]
        |> ListItem.withActions (invitationActions appState model index email stored)
        |> ListItem.withTestId ("share-invitations_item_" ++ email)


storedInvitation : String -> Model -> Maybe ProjectInvitation
storedInvitation email model =
    ActionResult.withDefault [] model.invitations
        |> List.find (.email >> String.toLower >> (==) (String.toLower email))


{-| The invited role, sending the invitation again, and revoking it. Sending
again is there only for an invitation already sent whose role has not been
changed: a changed one is sent again by Save anyway.
-}
invitationActions : AppState -> Model -> Int -> String -> Maybe ProjectInvitation -> Html Msg
invitationActions appState model index email stored =
    let
        permissionSelect =
            FormField.select appState
                model.projectShareForm
                (invitationPath index "perms")
                (String.format (gettext "Permissions for %s" appState.locale) [ email ])
                (MemberPerms.formOptions appState)
                |> FormField.withHiddenLabel
                |> FormField.toHtml
                |> Html.map FormMsg

        permsUnchanged invitation =
            (ElmForm.getFieldAsString (invitationPath index "perms") model.projectShareForm).value
                == Just (MemberPerms.toString (MemberPerms.fromPerms invitation.perms))

        resendButton =
            case stored of
                Just invitation ->
                    if permsUnchanged invitation then
                        let
                            state =
                                Maybe.withDefault Unset (Dict.get (Uuid.toString invitation.uuid) model.resending)
                        in
                        [ Button.iconOnly (Icon.solid "fa-paper-plane")
                            (gettext "Resend" appState.locale)
                            (ResendInvitation invitation.uuid)
                            |> Button.withLoading (ActionResult.isLoading state)
                            |> Button.withDone (ActionResult.isSuccess state)
                            |> Button.withAccessibleName
                                (if ActionResult.isSuccess state then
                                    String.format (gettext "Invitation to %s sent" appState.locale) [ email ]

                                 else
                                    String.format (gettext "Resend invitation to %s" appState.locale) [ email ]
                                )
                            |> Button.withTooltip
                            |> Button.withTestId ("share-invitations_resend_" ++ email)
                            |> Button.toHtml
                        ]

                    else
                        []

                Nothing ->
                    []

        revokeButton =
            Button.dangerIconOnly (Icon.solid "fa-xmark")
                (gettext "Revoke" appState.locale)
                (FormMsg (ElmForm.RemoveItem invitationsField index))
                |> Button.withAccessibleName (String.format (gettext "Revoke invitation for %s" appState.locale) [ email ])
                |> Button.withTooltip
                |> Button.toHtml
    in
    Layout.inline (permissionSelect :: resendButton ++ [ revokeButton ])


{-| The rows one kind of member has. Both kinds are indexes into the same form
field, so each row decides for itself whether it is one of its kind; an empty
list renders nothing rather than an empty list element.

Tiles, each member on a ground of its own: rules between the rows would look
like the rules between the dialog's sections, and the list would not read as
one thing.

-}
memberList : (Int -> Maybe (ListItem.ListItem Msg)) -> Model -> List (Html Msg)
memberList toRow model =
    case List.filterMap toRow (ElmForm.getListIndexes permissionsField model.projectShareForm) of
        [] ->
            []

        rows ->
            [ ListItem.tiles rows ]


userRow : AppState -> Model -> Int -> Maybe (ListItem.ListItem Msg)
userRow appState model index =
    let
        toRow user =
            let
                name =
                    User.fullName user

                lastOwner =
                    isLastOwner index model.projectShareForm
            in
            ListItem.item (Html.text name)
                |> ListItem.withIcon
                    (ItemIcon.toHtml
                        (UserAvatar.user
                            { firstName = user.firstName
                            , lastName = user.lastName
                            , imageUrl = user.imageUrl
                            , gravatarHash = Just user.gravatarHash
                            }
                        )
                    )
                |> ListItem.withFragments (List.filterMap (Maybe.map Text.muted) [ user.affiliation ])
                |> ListItem.withActions (memberActions appState model index name lastOwner)
                |> ListItem.withTestId ("share-members_item_" ++ Uuid.toString user.uuid)
    in
    Maybe.map toRow (memberAt index model.projectShareForm model.users)


userGroupRow : AppState -> Model -> Int -> Maybe (ListItem.ListItem Msg)
userGroupRow appState model index =
    let
        toRow userGroup =
            let
                fragments =
                    if userGroup.private then
                        [ Badge.toHtml (Badge.neutral (gettext "private" appState.locale)) ]

                    else
                        []
            in
            ListItem.item (Html.text userGroup.name)
                |> ListItem.withIcon (ItemIcon.toHtml (UserAvatar.group userGroup.name))
                |> ListItem.withFragments fragments
                |> ListItem.withActions (memberActions appState model index userGroup.name False)
                |> ListItem.withTestId ("share-user-groups_item_" ++ Uuid.toString userGroup.uuid)
    in
    Maybe.map toRow (memberAt index model.projectShareForm model.userGroups)


{-| The member a row stands for, when the uuid in the form is one of the ones
this list knows about. A row whose uuid belongs to the other kind of member
returns nothing, which is how one form field becomes two lists.
-}
memberAt : Int -> Form FormError ProjectShareForm -> List { a | uuid : Uuid } -> Maybe { a | uuid : Uuid }
memberAt index form members =
    let
        memberUuid =
            (ElmForm.getFieldAsString (permissionPath index "memberUuid") form).value
    in
    List.find (.uuid >> Uuid.toString >> Just >> (==) memberUuid) members


{-| What this member may do, and the way to take them off the project.

The permission is a field with a hidden label: the row already shows whose
permission it is, and a visible "Permissions" on every row would be the same
word down the list. The name is in the label all the same, so a screen reader
reads which member the select belongs to.

-}
memberActions : AppState -> Model -> Int -> String -> Bool -> Html Msg
memberActions appState model index name lastOwner =
    let
        permissionSelect =
            FormField.select appState
                model.projectShareForm
                (permissionPath index "perms")
                (String.format (gettext "Permissions for %s" appState.locale) [ name ])
                (MemberPerms.formOptions appState)
                |> FormField.withHiddenLabel
                |> (if lastOwner then
                        FormField.withDisabledReason
                            { id = FormField.fieldId (permissionPath index "perms-reason")
                            , reason = gettext "Last owner cannot be changed." appState.locale
                            }

                    else
                        identity
                   )
                |> FormField.toHtml
                |> Html.map FormMsg

        removeButton =
            Button.dangerIconOnly (Icon.solid "fa-xmark")
                (gettext "Remove" appState.locale)
                (FormMsg (ElmForm.RemoveItem permissionsField index))
                |> Button.withAccessibleName (String.format (gettext "Remove %s" appState.locale) [ name ])
                |> Button.withTooltip

        -- The last owner's Remove is there and unavailable, with the reason
        -- as its tooltip, rather than gone: a missing button says nothing
        -- about why, and a disabled one cannot take the focus the reason is
        -- read on.
        removeControl =
            if lastOwner then
                Button.withDisabledReason
                    { id = FormField.fieldId (permissionPath index "remove-reason")
                    , reason = gettext "Last owner cannot be removed." appState.locale
                    }
                    removeButton

            else
                removeButton
    in
    Layout.inline [ permissionSelect, Button.toHtml removeControl ]


{-| The one row that may not be changed: this row is an owner and the only one.
-}
isLastOwner : Int -> Form FormError ProjectShareForm -> Bool
isLastOwner index form =
    let
        owners =
            List.filter
                (\other ->
                    (ElmForm.getFieldAsString (permissionPath other "perms") form).value
                        == Just (MemberPerms.toString MemberPerms.Owner)
                )
                (ElmForm.getListIndexes permissionsField form)
    in
    owners == [ index ]



-- VIEW - VISIBILITY AND THE PUBLIC LINK


permissionsSection : AppState -> Model -> List (Html Msg)
permissionsSection appState model =
    visibilityFields appState model ++ sharingFields appState model


{-| What every other signed-in user may do without being invited.

Its choices stop at the one the public link already gives: a project anyone
with the link may edit cannot also be one signed-in users may only view.

-}
visibilityFields : AppState -> Model -> List (Html Msg)
visibilityFields appState model =
    if appState.config.project.projectVisibility.enabled then
        let
            visibilityToggle =
                toggle appState model "visibilityEnabled" (gettext "Visible by all other logged-in users" appState.locale)
        in
        if isEnabled "visibilityEnabled" model then
            let
                filterPermission =
                    if isEnabled "sharingEnabled" model then
                        (ElmForm.getFieldAsString "sharingPermission" model.projectShareForm).value

                    else
                        Nothing
            in
            [ visibilityToggle
            , UiForm.nested
                [ select appState model "visibilityPermission" (gettext "What other logged-in users can do" appState.locale) (ProjectPermission.formOptions appState filterPermission) ]
            ]

        else
            [ visibilityToggle ]

    else
        []


{-| The link anyone may open, and under it a "Copy
link", which turns to "Copied!" once pressed — the link itself is there to be
passed on, not read, so it is not written out.
-}
sharingFields : AppState -> Model -> List (Html Msg)
sharingFields appState model =
    if appState.config.project.projectSharing.enabled then
        let
            sharingToggle =
                toggle appState model "sharingEnabled" (gettext "Public link" appState.locale)
        in
        if isEnabled "sharingEnabled" model then
            [ sharingToggle
            , UiForm.nested
                [ select appState model "sharingPermission" (gettext "What anyone with the link can do" appState.locale) (ProjectPermission.formOptions appState Nothing)
                , Copyable.link appState
                    { key = "project-public-link"
                    , label = gettext "Copy link" appState.locale
                    , value = publicLink appState model
                    , model = model.copy
                    , toMsg = CopyMsg
                    }
                ]
            ]

        else
            [ sharingToggle ]

    else
        []


publicLink : AppState -> Model -> String
publicLink appState model =
    AppState.getClientUrlRoot appState ++ Routes.toUrl appState (Routes.projectsDetail model.projectUuid)


isEnabled : String -> Model -> Bool
isEnabled path model =
    Maybe.withDefault False (ElmForm.getFieldAsBool path model.projectShareForm).value


toggle : AppState -> Model -> String -> String -> Html Msg
toggle appState model path label =
    FormField.toggle appState model.projectShareForm path label
        |> FormField.toHtml
        |> Html.map FormMsg


select : AppState -> Model -> String -> String -> List ( String, String ) -> Html Msg
select appState model path label options =
    FormField.select appState model.projectShareForm path label options
        |> FormField.toHtml
        |> Html.map FormMsg
