module Dsw.Pages.Tenants.Detail exposing
    ( Model
    , Msg
    , entityName
    , init
    , initialModel
    , subscriptions
    , update
    , view
    )

{-| One tenant of the instance: its usage and limits, its URLs and admins, and
editing it and its limits.

The tenant and its usage are two requests, loaded side by side: a
usage that cannot be had says so where the usage would be, and the tenant is
shown all the same.

-}

import ActionResult exposing (ActionResult(..))
import Common.Api.ApiError as ApiError exposing (ApiError)
import Common.Api.Models.Usage exposing (Usage)
import Common.Api.Models.User as User exposing (User)
import Common.Api.Tenants as CommonTenantsApi
import Common.Components.DetailPage as DetailPage
import Common.Components.Form as FormLayout
import Common.Components.Form.Field as Field
import Common.Components.Page as Page
import Common.Components.UsageTable as UsageTable
import Common.Components.UserAvatar as UserAvatar
import Common.Data.AppState exposing (AppState)
import Common.Data.NotFound exposing (NotFound)
import Common.Data.UpdateConfig as UpdateConfig exposing (UpdateConfig)
import Common.Data.UuidOrCurrent as UuidOrCurrent
import Common.Utils.Form as FormUtils
import Common.Utils.Form.FormError exposing (FormError)
import Common.Utils.RequestHelpers as RequestHelpers
import Common.Utils.TimeUtils as TimeUtils
import Dsw.Api.Models.TenantDetail exposing (TenantDetail)
import Dsw.Api.Models.TenantState as TenantState exposing (TenantState)
import Dsw.Api.Tenants as TenantsApi
import Dsw.Data.Forms.TenantEditForm as TenantEditForm exposing (TenantEditForm)
import Dsw.Data.Forms.TenantLimitsForm as TenantLimitsForm exposing (TenantLimitsForm)
import Form exposing (Form)
import Gettext exposing (gettext)
import Html exposing (Html, div)
import Maybe.Extra as Maybe
import Ui.Alert as Alert
import Ui.Badge as Badge
import Ui.Button as Button
import Ui.DescriptionList as DescriptionList
import Ui.Icon as Icon
import Ui.ItemIcon as ItemIcon
import Ui.Layout as Layout
import Ui.Link as Link
import Ui.ListItem as ListItem
import Ui.Modal as Modal
import Ui.Resizer as Resizer
import Ui.Text as Text
import Uuid exposing (Uuid)


type alias Model =
    { uuid : Uuid
    , tenant : ActionResult TenantDetail
    , usage : ActionResult Usage
    , editForm : Maybe (Form FormError TenantEditForm)
    , limitsForm : Maybe (Form FormError TenantLimitsForm)
    , savingTenant : ActionResult String
    , resizer : Resizer.Model
    }


type Msg
    = GetTenantComplete (Result ApiError TenantDetail)
    | GetUsageComplete (Result ApiError Usage)
    | EditModalOpen
    | EditModalClose
    | EditModalFormMsg Form.Msg
    | PutTenantComplete (Result ApiError ())
    | EditLimitsModalOpen
    | EditLimitsModalClose
    | EditLimitsModalFormMsg Form.Msg
    | PutTenantLimitsComplete (Result ApiError ())
    | ResizerMsg Resizer.Msg


initialModel : AppState -> Uuid -> Model
initialModel appState uuid =
    { uuid = uuid
    , tenant = Loading
    , usage = Loading
    , editForm = Nothing
    , limitsForm = Nothing
    , savingTenant = Unset
    , resizer = Resizer.init (DetailPage.resizerConfig appState)
    }


init : AppState -> Uuid -> ( Model, Cmd Msg )
init appState uuid =
    ( initialModel appState uuid
    , Cmd.batch
        [ TenantsApi.getTenant appState uuid GetTenantComplete
        , getUsage appState uuid
        ]
    )


{-| What the shell says when the tenant is not there. The way out to the list
of tenants is the shell's to add (`Dsw.elm`): `back` names only shared pages.
-}
notFound : AppState -> NotFound
notFound appState =
    { message = gettext "The tenant you are looking for was not found." appState.locale
    , back = Nothing
    }


update : UpdateConfig Msg msg -> AppState -> Msg -> Model -> ( Model, Cmd msg )
update cfg appState msg model =
    case msg of
        GetTenantComplete result ->
            case result of
                Ok tenant ->
                    ( { model | tenant = Success tenant }, Cmd.none )

                Err error ->
                    if ApiError.isNotFound error then
                        ( model
                        , UpdateConfig.notFound cfg (notFound appState)
                        )

                    else
                        ( { model | tenant = ApiError.toActionResult appState "Unable to get tenant." error }
                        , RequestHelpers.getResultCmd cfg.logoutMsg result
                        )

        GetUsageComplete result ->
            case result of
                Ok usage ->
                    ( { model | usage = Success usage }, Cmd.none )

                Err error ->
                    ( { model | usage = ApiError.toActionResult appState "Unable to get usage." error }
                    , RequestHelpers.getResultCmd cfg.logoutMsg result
                    )

        EditModalOpen ->
            ( { model
                | editForm = ActionResult.unwrap Nothing (Just << TenantEditForm.init) model.tenant
                , savingTenant = Unset
              }
            , Cmd.none
            )

        EditModalClose ->
            ( { model | editForm = Nothing }, Cmd.none )

        EditModalFormMsg formMsg ->
            case model.editForm of
                Just form ->
                    case ( formMsg, Form.getOutput form ) of
                        ( Form.Submit, Just tenantEditForm ) ->
                            ( { model | savingTenant = Loading }
                            , TenantsApi.putTenant appState model.uuid (TenantEditForm.encode tenantEditForm) (cfg.wrapMsg << PutTenantComplete)
                            )

                        _ ->
                            ( { model | editForm = Just (Form.update TenantEditForm.validation formMsg form) }
                            , Cmd.none
                            )

                Nothing ->
                    ( model, Cmd.none )

        PutTenantComplete result ->
            case result of
                Ok _ ->
                    reloadTenant appState cfg { model | editForm = Nothing }

                Err error ->
                    ( { model
                        | savingTenant = ApiError.toActionResult appState "Tenant could not be saved." error
                        , editForm = Maybe.map (FormUtils.setFormErrors appState error) model.editForm
                      }
                    , Cmd.batch [ RequestHelpers.getResultCmd cfg.logoutMsg result, FormLayout.focusErrorSummary ]
                    )

        EditLimitsModalOpen ->
            ( { model
                | limitsForm = ActionResult.unwrap Nothing (Just << TenantLimitsForm.init) model.usage
                , savingTenant = Unset
              }
            , Cmd.none
            )

        EditLimitsModalClose ->
            ( { model | limitsForm = Nothing }, Cmd.none )

        EditLimitsModalFormMsg formMsg ->
            case model.limitsForm of
                Just form ->
                    case ( formMsg, Form.getOutput form ) of
                        ( Form.Submit, Just tenantLimitsForm ) ->
                            ( { model | savingTenant = Loading }
                            , TenantsApi.putTenantLimits appState model.uuid (TenantLimitsForm.encode tenantLimitsForm) (cfg.wrapMsg << PutTenantLimitsComplete)
                            )

                        _ ->
                            ( { model | limitsForm = Just (Form.update TenantLimitsForm.validation formMsg form) }
                            , Cmd.none
                            )

                Nothing ->
                    ( model, Cmd.none )

        PutTenantLimitsComplete result ->
            case result of
                Ok _ ->
                    -- The limits are the usage's maxima: the usage is what changed.
                    ( { model | limitsForm = Nothing, savingTenant = Unset }
                    , Cmd.map cfg.wrapMsg (getUsage appState model.uuid)
                    )

                Err error ->
                    ( { model
                        | savingTenant = ApiError.toActionResult appState "Tenant limits could not be saved." error
                        , limitsForm = Maybe.map (FormUtils.setFormErrors appState error) model.limitsForm
                      }
                    , Cmd.batch [ RequestHelpers.getResultCmd cfg.logoutMsg result, FormLayout.focusErrorSummary ]
                    )

        ResizerMsg resizerMsg ->
            ( { model | resizer = Resizer.update resizerMsg model.resizer }, Cmd.none )


{-| After a save the wizard navigated to the same detail route, which fetched
the tenant again. Here the modal closes (returning focus to the button that
opened it) and the tenant is fetched in place, without the page going through
its loading state.
-}
reloadTenant : AppState -> UpdateConfig Msg msg -> Model -> ( Model, Cmd msg )
reloadTenant appState cfg model =
    ( { model | savingTenant = Unset }
    , Cmd.map cfg.wrapMsg (TenantsApi.getTenant appState model.uuid GetTenantComplete)
    )


getUsage : AppState -> Uuid -> Cmd Msg
getUsage appState uuid =
    CommonTenantsApi.getTenantUsage appState (UuidOrCurrent.uuid uuid) GetUsageComplete


subscriptions : AppState -> Model -> Sub Msg
subscriptions appState model =
    let
        formShortcut =
            case ( model.editForm, model.limitsForm ) of
                ( Just _, _ ) ->
                    FormLayout.submitShortcut appState { result = model.savingTenant, onSubmit = EditModalFormMsg Form.Submit }

                ( _, Just _ ) ->
                    FormLayout.submitShortcut appState { result = model.savingTenant, onSubmit = EditLimitsModalFormMsg Form.Submit }

                _ ->
                    Sub.none
    in
    Sub.batch
        [ Sub.map ResizerMsg (Resizer.subscriptions model.resizer)
        , formShortcut
        ]



-- VIEW


view : AppState -> Model -> Html Msg
view appState model =
    DetailPage.view appState (detailPage appState model) model.tenant


detailPage : AppState -> Model -> TenantDetail -> DetailPage.DetailPage Msg
detailPage appState model tenant =
    let
        editLimits =
            Button.secondary "Edit limits" EditLimitsModalOpen
                |> Button.withIcon (Icon.solid "fa-sliders")
                |> Button.withTestId "tenant-detail_edit-limits"
                |> (if ActionResult.isSuccess model.usage then
                        identity

                    else
                        -- The form starts from the limits the usage says.
                        Button.withDisabledReason
                            { id = "tenant-detail_edit-limits-reason"
                            , reason = "The limits can be edited once the usage has loaded."
                            }
                   )

        actions =
            [ Button.secondary "Edit" EditModalOpen
                |> Button.withIcon (Icon.solid "fa-pen-to-square")
                |> Button.withTestId "tenant-detail_edit"
            , editLimits
            ]

        modals =
            [ viewEditModal appState model
            , viewEditLimitsModal appState model
            ]
    in
    DetailPage.detailPage
        { title = tenant.name
        , content =
            [ Layout.stack
                ([ Text.title "Usage"
                 , case model.usage of
                    Success usage ->
                        UsageTable.view appState
                            { showSoftLimits = True
                            , rows = usageRows usage
                            }

                    -- Said in its part of the page: the tenant is shown all the same.
                    Error message ->
                        Alert.toHtml (Alert.danger message)

                    _ ->
                        Page.actionResultWithinPage appState (always (Html.text "")) model.usage
                 ]
                    ++ modals
                )
            ]
        }
        |> DetailPage.withTitleIcon (ItemIcon.toHtml (UserAvatar.tenant { name = tenant.name, logoUrl = tenant.logoUrl }))
        |> DetailPage.withBadges (enabledBadge tenant.enabled :: stateBadges tenant.state)
        |> DetailPage.withActions actions
        |> DetailPage.withSidePanel
            { resizer = model.resizer
            , toMsg = ResizerMsg
            , sections =
                [ sidePanelInfo appState tenant
                , sidePanelUrls tenant
                , sidePanelAdmins tenant
                ]
            }


usageRows : Usage -> List UsageTable.Row
usageRows usage =
    [ UsageTable.count "users" "Users" usage.users
    , UsageTable.count "active-users" "Active Users" usage.activeUsers
    , UsageTable.count "knowledge-model-editors" "Knowledge Model Editors" usage.knowledgeModelEditors
    , UsageTable.count "knowledge-models" "Knowledge Models" usage.knowledgeModels
    , UsageTable.count "document-template-editors" "Document Template Editors" usage.documentTemplateDrafts
    , UsageTable.count "document-templates" "Document Templates" usage.documentTemplates
    , UsageTable.count "projects" "Projects" usage.projects
    , UsageTable.count "documents" "Documents" usage.documents
    , UsageTable.bytes "storage" "Storage" usage.storage
    ]


enabledBadge : Bool -> Badge.Badge msg
enabledBadge enabled =
    if enabled then
        Badge.success "Enabled"

    else
        Badge.danger "Disabled"


{-| Only a state that is not the normal one is worth a badge beside the name;
the side panel always says which state it is.
-}
stateBadges : TenantState -> List (Badge.Badge msg)
stateBadges state =
    if state == TenantState.ReadyForUse then
        []

    else
        [ Badge.warning (stateLabel state) ]


stateLabel : TenantState -> String
stateLabel state =
    case state of
        TenantState.NotSeeded ->
            "Not seeded"

        TenantState.PendingHousekeeping ->
            "Pending housekeeping"

        TenantState.HousekeepingInProgress ->
            "Housekeeping in progress"

        TenantState.ReadyForUse ->
            "Ready for use"


sidePanelInfo : AppState -> TenantDetail -> DetailPage.Section msg
sidePanelInfo appState tenant =
    DetailPage.section "Info"
        [ DescriptionList.entry { term = "Tenant ID", description = tenant.tenantId }
        , DescriptionList.withHtml
            { term = "Enabled"
            , description = [ Badge.toHtml (enabledBadge tenant.enabled) ]
            }
        , DescriptionList.entry { term = "State", description = stateLabel tenant.state }
        , DescriptionList.entry { term = "Created at", description = TimeUtils.toReadableDateTime appState.timeZone tenant.createdAt }
        , DescriptionList.entry { term = "Updated at", description = TimeUtils.toReadableDateTime appState.timeZone tenant.updatedAt }
        ]


sidePanelUrls : TenantDetail -> DetailPage.Section msg
sidePanelUrls tenant =
    let
        externalLink url =
            Link.link { label = url, url = url }
                |> Link.external
                |> Link.withExternalNotice "(opens in a new tab)"
                |> Link.toHtml
    in
    DetailPage.section "URLs"
        [ DescriptionList.withHtml { term = "Client URL", description = [ externalLink tenant.clientUrl ] }
        , DescriptionList.withHtml { term = "Server URL", description = [ externalLink tenant.serverUrl ] }
        ]


sidePanelAdmins : TenantDetail -> DetailPage.Section msg
sidePanelAdmins tenant =
    let
        viewUser : User -> ListItem.ListItem msg
        viewUser user =
            let
                inactiveBadge =
                    if user.active then
                        []

                    else
                        [ Badge.toHtml (Badge.danger "inactive") ]
            in
            ListItem.item (Layout.inline (Html.text (User.fullName user) :: inactiveBadge))
                |> ListItem.withIcon
                    (UserAvatar.user
                        { firstName = user.firstName
                        , lastName = user.lastName
                        , imageUrl = user.imageUrl
                        , gravatarHash = UserAvatar.emailHash user.email
                        }
                        |> ItemIcon.toHtml
                    )
                |> ListItem.withFragments [ Html.text user.email ]
                |> ListItem.withTestId ("tenant-admins_item_" ++ Uuid.toString user.uuid)

        users =
            List.sortWith User.compare tenant.users
    in
    DetailPage.sectionHtml "Admins"
        (if List.isEmpty users then
            []

         else
            [ ListItem.list (List.map viewUser users) ]
        )


{-| Both modals share the request state; only the open one shows it, so the
error summary's id is on one element at a time.
-}
resultWhen : Bool -> ActionResult String -> ActionResult String
resultWhen open result =
    if open then
        result

    else
        Unset


{-| The modal's children stay the same for its whole life (`Ui.Modal`): the
error slot and the fields are always there, over an empty form while closed.
-}
viewEditModal : AppState -> Model -> Html Msg
viewEditModal appState model =
    let
        form =
            Maybe.withDefault (Form.initial [] TenantEditForm.validation) model.editForm

        field toField path label =
            toField appState form path label
                |> Field.withRequired True
                |> Field.toHtml
                |> Html.map EditModalFormMsg
    in
    Modal.plain
        { title = "Edit tenant"
        , open = Maybe.isJust model.editForm
        , onClose = EditModalClose
        , body =
            [ div [] [ FormLayout.errorSummary (resultWhen (Maybe.isJust model.editForm) model.savingTenant) ]
            , field Field.input "tenantId" "Tenant ID"
            , field Field.input "name" "Name"
            ]
        }
        |> Modal.withForm { onSubmit = EditModalFormMsg Form.Submit, submitLabel = "Save" }
        |> Modal.withLoading (ActionResult.isLoading model.savingTenant)
        |> Modal.withCancelLabel "Cancel"
        |> Modal.withTestId "tenant-edit"
        |> Modal.toHtml


viewEditLimitsModal : AppState -> Model -> Html Msg
viewEditLimitsModal appState model =
    let
        form =
            Maybe.withDefault (Form.initial [] TenantLimitsForm.validation) model.limitsForm

        field toField path label =
            toField appState form path label
                |> Field.withRequired True
                |> Field.toHtml
                |> Html.map EditLimitsModalFormMsg
    in
    Modal.plain
        { title = "Edit limits"
        , open = Maybe.isJust model.limitsForm
        , onClose = EditLimitsModalClose
        , body =
            [ div [] [ FormLayout.errorSummary (resultWhen (Maybe.isJust model.limitsForm) model.savingTenant) ]
            , field Field.number "users" "Users"
            , field Field.number "activeUsers" "Active Users"
            , field Field.number "knowledgeModelEditors" "Knowledge Model Editors"
            , field Field.number "knowledgeModels" "Knowledge Models"
            , field Field.number "documentTemplateDrafts" "Document Template Editors"
            , field Field.number "documentTemplates" "Document Templates"
            , field Field.number "questionnaires" "Projects"
            , field Field.number "documents" "Documents"
            , field Field.fileSize "storage" "Storage"
            ]
        }
        |> Modal.withForm { onSubmit = EditLimitsModalFormMsg Form.Submit, submitLabel = "Save" }
        |> Modal.withLoading (ActionResult.isLoading model.savingTenant)
        |> Modal.withCancelLabel "Cancel"
        |> Modal.withTestId "tenant-edit-limits"
        |> Modal.toHtml


{-| What the page is about, by name, for the window's title, once it has
arrived.
-}
entityName : Model -> Maybe String
entityName model =
    Maybe.map .name (ActionResult.toMaybe model.tenant)
