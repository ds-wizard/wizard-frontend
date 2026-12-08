module Common.Components.Questionnaire.ReplyValueView exposing (parts)

{-| An answer as it is read, with a mark saying what kind of answer it is — the
wizard's icons: a written one, a chosen one, each of several chosen ones, one
picked from an integration, a file, an item picked from a list. The version
history and the prefill preview show answers the same way.
-}

import Common.Api.Models.ProjectDetail.Reply.ReplyValue exposing (ReplyValue(..))
import Common.Api.Models.ProjectDetail.Reply.ReplyValue.IntegrationReplyType as IntegrationReplyType
import Common.Api.Models.ProjectQuestionnaire as ProjectQuestionnaire exposing (ProjectQuestionnaire)
import Common.Data.AppState exposing (AppState)
import Common.Utils.Markdown as Markdown
import Dict
import Gettext exposing (gettext)
import Maybe.Extra as Maybe
import Ui.Icon as Icon exposing (Icon)


{-| The parts of an answer to the question (`mbQuestionUuid`, which only an item
select needs). A list's items are not an answer of their own: none.
-}
parts : AppState -> ProjectQuestionnaire -> Maybe String -> ReplyValue -> List ( Icon, String )
parts appState questionnaire mbQuestionUuid replyValue =
    let
        answerLabel answerUuid =
            Dict.get answerUuid questionnaire.knowledgeModel.entities.answers
                |> Maybe.unwrap (gettext "Deleted answer" appState.locale) .label

        choiceLabel choiceUuid =
            Dict.get choiceUuid questionnaire.knowledgeModel.entities.choices
                |> Maybe.unwrap (gettext "Deleted choice" appState.locale) .label
    in
    case replyValue of
        StringReply reply ->
            [ ( Icon.regular "fa-pen-to-square", reply ) ]

        AnswerReply answerUuid ->
            [ ( Icon.regular "fa-circle-dot", answerLabel answerUuid ) ]

        MultiChoiceReply choiceUuids ->
            List.map (\choiceUuid -> ( Icon.regular "fa-square-check", choiceLabel choiceUuid )) choiceUuids

        IntegrationReply integrationReply ->
            case integrationReply of
                IntegrationReplyType.PlainType reply ->
                    [ ( Icon.regular "fa-pen-to-square", reply ) ]

                IntegrationReplyType.IntegrationType reply _ ->
                    [ ( Icon.solid "fa-link", Markdown.toString reply ) ]

        ItemSelectReply itemUuid ->
            case mbQuestionUuid of
                Just questionUuid ->
                    [ ( Icon.regular "fa-square-caret-down", ProjectQuestionnaire.getItemSelectQuestionValueLabel appState questionnaire questionUuid itemUuid ) ]

                Nothing ->
                    [ ( Icon.regular "fa-square-caret-down", gettext "Item" appState.locale ) ]

        FileReply fileUuid ->
            case ProjectQuestionnaire.getFile questionnaire fileUuid of
                Just file ->
                    [ ( Icon.solid "fa-file", file.fileName ) ]

                Nothing ->
                    [ ( Icon.solid "fa-file", gettext "Deleted file" appState.locale ) ]

        ItemListReply _ ->
            []
