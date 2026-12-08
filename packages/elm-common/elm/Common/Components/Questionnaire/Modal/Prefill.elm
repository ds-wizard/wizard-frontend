module Common.Components.Questionnaire.Modal.Prefill exposing
    ( Model
    , Msg
    , Pending
    , State
    , UpdateConfig
    , init
    , open
    , update
    , view
    )

{-| The preview of what picking an item in a source question would fill in.

It asks the server what would change (`/prefill`), and shows every target with
its current and proposed answer, grouped by where it is. Empty targets are
ticked, answers somebody gave are not, locked targets are applied as they are,
and a row with a warning says why it gets no value. Nothing is saved until
Apply, which saves the source's own change and the applied rows in one batch.

Before saving, the answers the preview was computed against are compared with
the questionnaire as it is now; when somebody changed one in the meantime, the
preview is asked for again and shown with a note instead of saving. Cancel saves
nothing.

-}

import ActionResult exposing (ActionResult(..))
import Common.Api.ApiError as ApiError exposing (ApiError)
import Common.Api.Models.BootstrapConfig.UserConfig as UserConfig
import Common.Api.Models.KnowledgeModel as KnowledgeModel
import Common.Api.Models.KnowledgeModel.Question as Question exposing (Question(..))
import Common.Api.Models.ProjectDetail.ProjectEvent exposing (ProjectEvent)
import Common.Api.Models.ProjectDetail.Reply.ReplyValue as ReplyValue exposing (ReplyValue(..))
import Common.Api.Models.ProjectPrefill as ProjectPrefill exposing (Change, ChangeKind(..), ProjectPrefill)
import Common.Api.Models.ProjectQuestionnaire as ProjectQuestionnaire exposing (ProjectQuestionnaire)
import Common.Api.Projects as ProjectsApi
import Common.Api.ServerError as ServerError
import Common.Components.ApiErrorAlert as ApiErrorAlert
import Common.Components.Questionnaire.Prefill as Prefill exposing (Ticks)
import Common.Components.Questionnaire.ReplyValueView as ReplyValueView
import Common.Data.AppState exposing (AppState)
import Gettext exposing (gettext, ngettext)
import Html exposing (Html, div, input, label, li, span, text, ul)
import Html.Attributes exposing (attribute, checked, class, disabled, id, type_)
import Html.Events exposing (onClick)
import List.Extra as List
import Maybe.Extra as Maybe
import Random exposing (Seed)
import String.Format as String
import Task
import Ui.Alert as Alert
import Ui.Icon as Icon exposing (Icon)
import Ui.Modal as Modal
import Ui.TestId as TestId
import Uuid exposing (Uuid)



-- MODEL


{-| What the source would change to, and what to ask the server about it: a
picked item (`sourceValue` is its reply) or a clear (`Nothing`, or a custom
answer, which clears the locked targets too).
-}
type alias Pending =
    { sourcePath : String
    , sourceValue : Maybe ReplyValue
    , request : ProjectPrefill.Request
    , integrationUuid : String
    }


type State
    = Closed
    | Fetching { pending : Pending, stale : Bool }
    | Failed { pending : Pending, error : ActionResult () }
    | Preview PreviewData


type alias PreviewData =
    { pending : Pending
    , prefill : ProjectPrefill
    , ticks : Ticks
    , stale : Bool
    , saving : ActionResult ()
    }


type alias Model =
    { projectUuid : Uuid
    , state : State
    }


init : Uuid -> Model
init projectUuid =
    { projectUuid = projectUuid
    , state = Closed
    }



-- UPDATE


type Msg
    = Open Pending
    | Loaded Pending Bool (Result ApiError ProjectPrefill)
    | Toggle Int
    | Apply
    | Saved String (Result ApiError (List ProjectEvent))
    | Cancel


open : Pending -> Msg
open =
    Open


type alias UpdateConfig msg =
    { wrapMsg : Msg -> msg
    , questionnaire : ProjectQuestionnaire

    -- The batch was saved: the source's path and the events as the server stored them.
    , appliedMsg : String -> List ProjectEvent -> msg

    -- Nothing was saved; the source keeps its reply.
    , cancelledMsg : String -> msg
    }


update : AppState -> UpdateConfig msg -> Msg -> Model -> ( Seed, Model, Cmd msg )
update appState cfg msg model =
    let
        plain newModel cmd =
            ( appState.seed, newModel, cmd )

        fetch pending stale =
            ProjectsApi.postPrefill appState model.projectUuid pending.request (cfg.wrapMsg << Loaded pending stale)

        cancel sourcePath =
            plain { model | state = Closed } (Task.perform (always (cfg.cancelledMsg sourcePath)) (Task.succeed ()))

        save data =
            let
                ( events, seed ) =
                    batch appState cfg data
            in
            if List.length events > Prefill.batchLimit then
                plain model Cmd.none

            else
                ( seed
                , { model | state = Preview { data | saving = Loading } }
                , ProjectsApi.postEventsBatch appState model.projectUuid events (cfg.wrapMsg << Saved data.pending.sourcePath)
                )
    in
    case msg of
        Open pending ->
            plain { model | state = Fetching { pending = pending, stale = False } } (fetch pending False)

        Loaded pending stale result ->
            case ( model.state, result ) of
                ( Fetching loading, Ok prefill ) ->
                    if loading.pending /= pending then
                        plain model Cmd.none

                    else
                        let
                            data =
                                { pending = pending
                                , prefill = prefill
                                , ticks = Prefill.initialTicks prefill.changes
                                , stale = stale
                                , saving = Unset
                                }
                        in
                        if List.isEmpty prefill.changes then
                            -- Nothing to fill in this project: the source's own change is the whole batch.
                            save data

                        else
                            plain { model | state = Preview data } Cmd.none

                ( Fetching loading, Err error ) ->
                    if loading.pending /= pending then
                        plain model Cmd.none

                    else
                        plain { model | state = Failed { pending = pending, error = ApiError.toActionResult appState (gettext "Unable to get the answers to prefill." appState.locale) error } } Cmd.none

                _ ->
                    plain model Cmd.none

        Toggle i ->
            case model.state of
                Preview data ->
                    plain { model | state = Preview { data | ticks = Prefill.toggle data.prefill.changes i data.ticks } } Cmd.none

                _ ->
                    plain model Cmd.none

        Apply ->
            case model.state of
                Preview data ->
                    if ActionResult.isLoading data.saving then
                        plain model Cmd.none

                    else if Prefill.isFresh data.pending.sourcePath data.prefill.freshness cfg.questionnaire.replies then
                        save data

                    else
                        plain { model | state = Fetching { pending = data.pending, stale = True } } (fetch data.pending True)

                _ ->
                    plain model Cmd.none

        Saved sourcePath result ->
            case ( model.state, result ) of
                ( Preview data, Ok events ) ->
                    if data.pending.sourcePath == sourcePath then
                        plain { model | state = Closed } (Task.perform (always (cfg.appliedMsg sourcePath events)) (Task.succeed ()))

                    else
                        plain model Cmd.none

                ( Preview data, Err error ) ->
                    plain { model | state = Preview { data | saving = ApiError.toActionResult appState (gettext "Unable to save the answers." appState.locale) error } } Cmd.none

                _ ->
                    plain model Cmd.none

        Cancel ->
            case model.state of
                Preview data ->
                    if ActionResult.isLoading data.saving then
                        plain model Cmd.none

                    else
                        cancel data.pending.sourcePath

                Fetching loading ->
                    cancel loading.pending.sourcePath

                Failed failed ->
                    cancel failed.pending.sourcePath

                Closed ->
                    plain model Cmd.none


batch : AppState -> UpdateConfig msg -> PreviewData -> ( List ProjectEvent, Seed )
batch appState cfg data =
    Prefill.toBatch
        { questionnaire = cfg.questionnaire
        , sourcePath = data.pending.sourcePath
        , sourceValue = data.pending.sourceValue
        , integrationUuid = Uuid.fromUuidString data.pending.integrationUuid
        , changes = data.prefill.changes
        , ticks = data.ticks
        , seed = appState.seed
        , now = appState.currentTime
        , user = Maybe.map UserConfig.toUserSuggestion appState.config.user
        }



-- VIEW


view : AppState -> ProjectQuestionnaire -> Model -> Html Msg
view appState questionnaire model =
    case model.state of
        Closed ->
            Modal.plain { title = gettext "Prefill" appState.locale, open = False, onClose = Cancel, body = [] }
                |> Modal.toHtml

        Fetching loading ->
            Modal.plain
                { title = sourceTitle appState questionnaire loading.pending
                , open = True
                , onClose = Cancel
                , body = []
                }
                |> Modal.withLoading True
                |> Modal.withCancelLabel (gettext "Cancel" appState.locale)
                |> Modal.withTestId "prefill"
                |> Modal.toHtml

        Failed failed ->
            Modal.plain
                { title = sourceTitle appState questionnaire failed.pending
                , open = True
                , onClose = Cancel
                , body = [ ApiErrorAlert.view appState failed.error ]
                }
                |> Modal.withCancelLabel (gettext "Cancel" appState.locale)
                |> Modal.withTestId "prefill"
                |> Modal.toHtml

        Preview data ->
            viewPreview appState questionnaire data


viewPreview : AppState -> ProjectQuestionnaire -> PreviewData -> Html Msg
viewPreview appState questionnaire data =
    let
        changes =
            data.prefill.changes

        name =
            integrationName appState questionnaire data.pending

        answerCount =
            List.length (List.filter (\change -> List.member change.kind [ FillChange, OverwriteChange, AddItemChange, LockedChange ]) changes)

        title =
            case data.pending.request of
                ProjectPrefill.ClearRequest _ ->
                    String.format (ngettext ( "Clear %s answer filled from %s?", "Clear %s answers filled from %s?" ) answerCount appState.locale) [ String.fromInt answerCount, name ]

                ProjectPrefill.SingleRequest _ ->
                    String.format (ngettext ( "Fill %s answer from %s?", "Fill %s answers from %s?" ) answerCount appState.locale) [ String.fromInt answerCount, name ]

        ( events, _ ) =
            batch appState { wrapMsg = identity, questionnaire = questionnaire, appliedMsg = \_ _ -> Cancel, cancelledMsg = always Cancel } data

        eventCount =
            List.length events

        tooMany =
            if eventCount > Prefill.batchLimit then
                Alert.toHtml
                    (Alert.danger
                        (String.format (gettext "These are too many changes to save at once (%s, at most %s). Untick some of them." appState.locale)
                            [ String.fromInt eventCount, String.fromInt Prefill.batchLimit ]
                        )
                        |> Alert.withTestId "prefill_too-many"
                    )

            else
                text ""

        staleNote =
            if data.stale then
                Alert.toHtml (Alert.info (gettext "The answers changed while you were deciding. Check the changes again." appState.locale) |> Alert.withTestId "prefill_stale")

            else
                text ""

        rows =
            List.indexedMap Tuple.pair changes

        groups =
            List.groupWhile (\( _, a ) ( _, b ) -> location a.path == location b.path) rows
                |> List.map (\( first, rest ) -> viewGroup appState questionnaire data (first :: rest))
    in
    Modal.plain
        { title = title
        , open = True
        , onClose = Cancel
        , body =
            [ staleNote
            , ApiErrorAlert.view appState data.saving
            , tooMany
            , div [ class "c-questionnaire-prefill" ] groups
            ]
        }
        |> Modal.withForm { onSubmit = Apply, submitLabel = gettext "Apply" appState.locale }
        |> Modal.withLoading (ActionResult.isLoading data.saving)
        |> Modal.withCancelLabel (gettext "Cancel" appState.locale)
        |> Modal.withWide
        |> Modal.withTestId "prefill"
        |> Modal.toHtml


{-| Where a row's question is: the path it sits under.
-}
location : String -> String
location path =
    String.split "." path
        |> List.init
        |> Maybe.withDefault []
        |> String.join "."


viewGroup : AppState -> ProjectQuestionnaire -> PreviewData -> List ( Int, Change ) -> Html Msg
viewGroup appState questionnaire data rows =
    let
        heading =
            case List.head rows of
                Just ( _, change ) ->
                    locationLabel appState questionnaire data.prefill.changes (location change.path)

                Nothing ->
                    ""
    in
    div [ class "c-questionnaire-prefill__group" ]
        [ div [ class "c-questionnaire-prefill__location" ] [ text heading ]
        , ul [ class "c-questionnaire-prefill__rows" ] (List.map (viewRow appState questionnaire data) rows)
        ]


{-| The chapter, questions, items and answers a path goes through, as the reader
knows them: an item by its title, or as new when the preview adds it.
-}
locationLabel : AppState -> ProjectQuestionnaire -> List Change -> String -> String
locationLabel appState questionnaire changes path =
    let
        km =
            questionnaire.knowledgeModel

        segments =
            String.split "." path

        walk prefix remaining acc =
            case remaining of
                questionUuid :: childUuid :: rest ->
                    let
                        questionPrefix =
                            prefix ++ [ questionUuid ]

                        childLabel =
                            case KnowledgeModel.getQuestion questionUuid km of
                                Just (ListQuestion _ _) ->
                                    itemLabel appState questionnaire changes (String.join "." questionPrefix) childUuid

                                _ ->
                                    Maybe.unwrap "" .label (KnowledgeModel.getAnswer childUuid km)
                    in
                    walk (questionPrefix ++ [ childUuid ]) rest (childLabel :: KnowledgeModel.getQuestionName km questionUuid :: acc)

                _ ->
                    acc
    in
    case segments of
        chapterUuid :: rest ->
            walk [ chapterUuid ] rest [ KnowledgeModel.getChapterName km chapterUuid ]
                |> List.filter (not << String.isEmpty)
                |> List.reverse
                |> String.join " › "

        [] ->
            ""


{-| An item by its title; a new one by the first answer the preview gives it.
-}
itemLabel : AppState -> ProjectQuestionnaire -> List Change -> String -> String -> String
itemLabel appState questionnaire changes listPath itemUuid =
    let
        itemPath =
            listPath ++ "." ++ itemUuid

        isNew =
            List.any (\change -> change.kind == AddItemChange && change.path == listPath && change.value == Just (ItemListReply [ itemUuid ])) changes
                || List.any (\change -> change.kind == LockedChange && change.path == listPath && List.member itemUuid (Maybe.unwrap [] ReplyValue.getItemUuids change.value)) changes
    in
    if isNew then
        case newItemTitle changes itemPath of
            Just title ->
                String.format (gettext "New item %s" appState.locale) [ title ]

            Nothing ->
                gettext "New item" appState.locale

    else
        let
            listQuestionUuid =
                Maybe.withDefault "" (List.last (String.split "." listPath))
        in
        ProjectQuestionnaire.getItemTitle questionnaire
            (String.split "." itemPath)
            (KnowledgeModel.getQuestionItemTemplateQuestions listQuestionUuid questionnaire.knowledgeModel)
            |> Maybe.withDefault (gettext "Item" appState.locale)


newItemTitle : List Change -> String -> Maybe String
newItemTitle changes itemPath =
    changes
        |> List.filter (\change -> String.startsWith (itemPath ++ ".") change.path)
        |> List.filterMap (.value >> Maybe.andThen textOf)
        |> List.head


textOf : ReplyValue -> Maybe String
textOf value =
    case ReplyValue.getStringReply value of
        "" ->
            Nothing

        string ->
            Just string


viewRow : AppState -> ProjectQuestionnaire -> PreviewData -> ( Int, Change ) -> Html Msg
viewRow appState questionnaire data ( i, change ) =
    let
        changes =
            data.prefill.changes

        questionUuid =
            Maybe.withDefault "" (List.last (String.split "." change.path))

        questionTitle =
            KnowledgeModel.getQuestion questionUuid questionnaire.knowledgeModel
                |> Maybe.unwrap questionUuid Question.getTitle

        controlId =
            "prefill-change-" ++ String.fromInt i

        applied =
            Prefill.isApplied changes data.ticks i

        markIcon icon labelText =
            span [ class "c-questionnaire-prefill__mark" ]
                [ Icon.toHtml (Icon.labeled labelText icon) ]

        control =
            if Prefill.isSelectable change then
                input
                    [ type_ "checkbox"
                    , id controlId
                    , checked applied
                    , disabled (not (Prefill.isEnabled changes data.ticks i))
                    , onClick (Toggle i)
                    , TestId.attribute ("prefill_change-checkbox_" ++ String.fromInt i)
                    ]
                    []

            else
                case change.kind of
                    LockedChange ->
                        markIcon (Icon.solid "fa-lock") (gettext "Filled only from the integration, always applied" appState.locale)

                    ClearReferenceChange ->
                        markIcon (Icon.solid "fa-link-slash") (gettext "Always applied" appState.locale)

                    _ ->
                        markIcon (Icon.solid "fa-triangle-exclamation") (gettext "Not filled" appState.locale)

        rowTitle =
            case change.kind of
                AddItemChange ->
                    String.format (gettext "New item in %s" appState.locale) [ questionTitle ]

                _ ->
                    questionTitle

        values =
            case change.kind of
                AddItemChange ->
                    [ viewValues "c-questionnaire-prefill__proposed" [ ( Icon.solid "fa-plus", itemLabel appState questionnaire changes change.path (Maybe.withDefault "" (List.head (Maybe.unwrap [] ReplyValue.getItemUuids change.value))) ) ] ]

                WarningChange ->
                    [ viewCurrent appState questionnaire questionUuid change.current ]

                _ ->
                    [ viewCurrent appState questionnaire questionUuid change.current
                    , span [ class "c-questionnaire-prefill__arrow", attribute "aria-hidden" "true" ] [ Icon.toHtml (Icon.solid "fa-arrow-right") ]
                    , viewValues "c-questionnaire-prefill__proposed" (valueParts appState questionnaire questionUuid change.value)
                    ]

        warnings =
            if List.isEmpty change.warnings then
                text ""

            else
                ul [ class "c-questionnaire-prefill__warnings" ]
                    (List.map
                        (\warning ->
                            li [ class "c-questionnaire-prefill__warning" ]
                                [ Icon.toHtml (Icon.solid "fa-triangle-exclamation")
                                , text (Maybe.withDefault warning.code (ServerError.messageToText appState warning))
                                ]
                        )
                        change.warnings
                    )

        titleElement =
            if Prefill.isSelectable change then
                label [ class "c-questionnaire-prefill__title", Html.Attributes.for controlId ] [ text rowTitle ]

            else
                span [ class "c-questionnaire-prefill__title" ] [ text rowTitle ]
    in
    li
        [ class "c-questionnaire-prefill__row"
        , Html.Attributes.classList [ ( "is-applied", applied ) ]
        , attribute "data-path" change.path
        , attribute "data-kind" (kindName change.kind)
        , TestId.attribute ("prefill_change_" ++ String.fromInt i)
        ]
        [ div [ class "c-questionnaire-prefill__control" ] [ control ]
        , div [ class "c-questionnaire-prefill__body" ]
            [ titleElement
            , div [ class "c-questionnaire-prefill__values" ] values
            , warnings
            ]
        ]


viewCurrent : AppState -> ProjectQuestionnaire -> String -> Maybe ReplyValue -> Html Msg
viewCurrent appState questionnaire questionUuid current =
    viewValues "c-questionnaire-prefill__current" (valueParts appState questionnaire questionUuid current)


{-| An answer in a row: what it says, a list's items by their count, and no
answer as such.
-}
valueParts : AppState -> ProjectQuestionnaire -> String -> Maybe ReplyValue -> List ( Icon, String )
valueParts appState questionnaire questionUuid mbValue =
    case mbValue of
        Just (ItemListReply itemUuids) ->
            let
                count =
                    List.length itemUuids
            in
            [ ( Icon.solid "fa-list-ul", String.format (ngettext ( "%s item", "%s items" ) count appState.locale) [ String.fromInt count ] ) ]

        Just value ->
            case ReplyValueView.parts appState questionnaire (Just questionUuid) value of
                [] ->
                    [ ( Icon.regular "fa-circle", gettext "No answer" appState.locale ) ]

                parts ->
                    parts

        Nothing ->
            [ ( Icon.regular "fa-circle", gettext "No answer" appState.locale ) ]


viewValues : String -> List ( Icon, String ) -> Html Msg
viewValues className parts =
    span [ class className ]
        (List.map
            (\( icon, content ) ->
                span [ class "c-questionnaire-prefill__value" ]
                    [ span [ attribute "aria-hidden" "true" ] [ Icon.toHtml icon ]
                    , text content
                    ]
            )
            parts
        )


kindName : ChangeKind -> String
kindName kind =
    case kind of
        FillChange ->
            "fill"

        OverwriteChange ->
            "overwrite"

        AddItemChange ->
            "add-item"

        LockedChange ->
            "locked"

        ClearReferenceChange ->
            "clear-reference"

        WarningChange ->
            "warning"


integrationName : AppState -> ProjectQuestionnaire -> Pending -> String
integrationName appState questionnaire pending =
    case Prefill.integrationName questionnaire.knowledgeModel pending.integrationUuid of
        "" ->
            gettext "the integration" appState.locale

        name ->
            name


sourceTitle : AppState -> ProjectQuestionnaire -> Pending -> String
sourceTitle appState questionnaire pending =
    String.format (gettext "Prefill from %s" appState.locale) [ integrationName appState questionnaire pending ]
