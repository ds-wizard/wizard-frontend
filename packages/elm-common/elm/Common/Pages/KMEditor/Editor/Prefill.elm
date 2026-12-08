module Common.Pages.KMEditor.Editor.Prefill exposing
    ( canBePrefilled
    , isSource
    , isValidSource
    , sampleItem
    , targetsOf
    , warnings
    )

{-| The rules of prefilling a question from another, as the server checks them
when the question is saved, and what the editor's preview and warnings need.

A **source** is an integration question that is not prefilled itself, or a list
question that is prefilled (for the questions of its items). It reaches its
neighbours — the other questions of its chapter, list item or answer — and their
follow-ups at any depth, but nothing inside a list item that is not its own: a
list item is a scope of its own. An integration question that something is
prefilled from can't be prefilled itself, so a prefilled reply never prefills
anything further.

-}

import Common.Api.Models.KnowledgeModel as KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModel.Integration as Integration exposing (Integration(..))
import Common.Api.Models.KnowledgeModel.Question as Question exposing (Question(..))
import Common.Api.Models.TypeHintTestResponse as TypeHintTestResponse
import Dict
import Gettext exposing (gettext)
import Json.Decode as D
import Json.Value as JsonValue exposing (JsonValue)
import List.Extra as List
import Maybe.Extra as Maybe
import String.Format as String


{-| Item select and file questions can't be prefilled.
-}
canBePrefilled : Question -> Bool
canBePrefilled question =
    case question of
        ItemSelectQuestion _ _ ->
            False

        FileQuestion _ _ ->
            False

        _ ->
            True


{-| A question others can be prefilled from.
-}
isSource : Question -> Bool
isSource question =
    case question of
        IntegrationQuestion _ _ ->
            True

        ListQuestion commonData _ ->
            Maybe.isJust commonData.prefill

        _ ->
            False


isPrefilledIntegration : Question -> Bool
isPrefilledIntegration question =
    case question of
        IntegrationQuestion commonData _ ->
            Maybe.isJust commonData.prefill

        _ ->
            False


{-| The target can be prefilled from the source: what the server accepts.
-}
isValidSource : KnowledgeModel -> KnowledgeModel.ParentMap -> Question -> Question -> Bool
isValidSource km parentMap target source =
    canBePrefilled target
        && isSource source
        && not (isPrefilledIntegration source)
        && isInScope km parentMap target source
        && not (isChained km target)


{-| An integration question something is prefilled from can't be prefilled.
-}
isChained : KnowledgeModel -> Question -> Bool
isChained km target =
    case target of
        IntegrationQuestion _ _ ->
            not (List.isEmpty (targetsOf km (Question.getUuid target)))

        _ ->
            False


isInScope : KnowledgeModel -> KnowledgeModel.ParentMap -> Question -> Question -> Bool
isInScope km parentMap target source =
    let
        sourceUuid =
            Question.getUuid source

        container =
            case source of
                ListQuestion _ _ ->
                    Just sourceUuid

                _ ->
                    Dict.get sourceUuid parentMap

        isList uuid =
            Maybe.unwrap False Question.isList (KnowledgeModel.getQuestion uuid km)
    in
    Question.getUuid target
        /= sourceUuid
        && (case container of
                Just containerUuid ->
                    let
                        ancestors =
                            ancestorUuids parentMap (Question.getUuid target)
                    in
                    case List.splitWhen ((==) containerUuid) ancestors of
                        Just ( between, _ ) ->
                            not (List.any isList between)

                        Nothing ->
                            False

                Nothing ->
                    False
           )


ancestorUuids : KnowledgeModel.ParentMap -> String -> List String
ancestorUuids parentMap uuid =
    let
        walk current acc depth =
            if depth > 64 then
                List.reverse acc

            else
                case Dict.get current parentMap of
                    Just parent ->
                        walk parent (parent :: acc) (depth + 1)

                    Nothing ->
                        List.reverse acc
    in
    walk uuid [] 0


{-| The questions prefilled from the source.
-}
targetsOf : KnowledgeModel -> String -> List Question
targetsOf km sourceUuid =
    KnowledgeModel.getAllQuestions km
        |> List.filter (\question -> Maybe.map .sourceQuestionUuid (Question.getPrefill question) == Just sourceUuid)


{-| What `item` is in the preview of the question's template: the first item of
its integration's stored test response, or, for a question of a prefilled list's
item, the first element of the list's own preview output (`listOutput`).
-}
sampleItem : KnowledgeModel -> (String -> Maybe String) -> Question -> Maybe JsonValue
sampleItem km listOutput question =
    Question.getPrefill question
        |> Maybe.andThen (\prefill -> KnowledgeModel.getQuestion prefill.sourceQuestionUuid km)
        |> Maybe.andThen
            (\source ->
                case source of
                    IntegrationQuestion _ data ->
                        KnowledgeModel.getIntegration data.integrationUuid km
                            |> Maybe.andThen integrationSample

                    ListQuestion _ _ ->
                        listOutput (Question.getUuid source)
                            |> Maybe.andThen (Result.toMaybe << D.decodeString JsonValue.decoder)
                            |> Maybe.andThen
                                (\json ->
                                    case json of
                                        JsonValue.ArrayValue (first :: _) ->
                                            Just first

                                        _ ->
                                            Nothing
                                )

                    _ ->
                        Nothing
            )


integrationSample : Integration -> Maybe JsonValue
integrationSample integration =
    case integration of
        ApiIntegration data ->
            case Maybe.map .response data.testResponse of
                Just (TypeHintTestResponse.SuccessTypeHintResponse responseData) ->
                    TypeHintTestResponse.getFirstItem (Maybe.withDefault "" data.responseListField) responseData

                _ ->
                    Nothing

        PluginIntegration _ ->
            Nothing


{-| What is worth knowing about a question's prefill, never blocking: a locked
target whose source takes a custom answer, and a locked target some selection of
question tags would include without its source.
-}
warnings : Gettext.Locale -> KnowledgeModel -> Question -> List String
warnings locale km question =
    case Question.getPrefill question of
        Just prefill ->
            if prefill.integrationOnly then
                case originatingSource km 0 prefill.sourceQuestionUuid of
                    Just ( source, integration ) ->
                        let
                            sourceTitle =
                                Question.getTitle source

                            customReply =
                                if Integration.getAllowCustomReply integration == Just True then
                                    [ String.format (gettext "This question can only be filled by picking an item in %s. A custom answer there clears it." locale) [ sourceTitle ] ]

                                else
                                    []

                            sourceTags =
                                Question.getTagUuids source

                            targetTags =
                                Question.getTagUuids question

                            tags =
                                if not (List.isEmpty sourceTags) && (List.isEmpty targetTags || List.any (\tag -> not (List.member tag sourceTags)) targetTags) then
                                    [ String.format (gettext "In projects without %s, this question is editable." locale) [ sourceTitle ] ]

                                else
                                    []
                        in
                        customReply ++ tags

                    Nothing ->
                        []

            else
                []

        Nothing ->
            []


{-| The integration question a source starts at, through prefilled lists.
-}
originatingSource : KnowledgeModel -> Int -> String -> Maybe ( Question, Integration )
originatingSource km depth sourceUuid =
    if depth > 32 then
        Nothing

    else
        case KnowledgeModel.getQuestion sourceUuid km of
            Just ((IntegrationQuestion _ data) as source) ->
                Maybe.map (Tuple.pair source) (KnowledgeModel.getIntegration data.integrationUuid km)

            Just (ListQuestion commonData _) ->
                commonData.prefill
                    |> Maybe.andThen (\prefill -> originatingSource km (depth + 1) prefill.sourceQuestionUuid)

            _ ->
                Nothing
