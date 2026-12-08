module Common.Pages.KMEditor.Editor.PrefillTest exposing (applyTest, sampleTest, scopeTest, warningsTest)

import Common.Api.Models.Event.EditQuestionEventData as EditQuestionEventData exposing (EditQuestionEventData(..))
import Common.Api.Models.Event.EditQuestionFileEventData as EditQuestionFileEventData
import Common.Api.Models.Event.EditQuestionValueEventData as EditQuestionValueEventData
import Common.Api.Models.Event.EventField as EventField
import Common.Api.Models.KnowledgeModel as KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModel.Question as Question exposing (Question)
import Common.Pages.KMEditor.Editor.Prefill as Prefill
import Expect
import Gettext
import Json.Decode as D
import Json.Value as JsonValue
import Test exposing (Test, describe, test)


question : String -> String -> String -> String -> String -> String
question uuid questionType tags prefill extra =
    """
    "UUID": {
        "uuid": "UUID", "questionType": "TYPE", "title": "Title of UUID", "text": null, "requiredPhaseUuid": null,
        "tagUuids": TAGS, "referenceUuids": [], "expertUuids": [], "annotations": [], "prefill": PREFILL EXTRA
    }
    """
        |> String.replace "UUID" uuid
        |> String.replace "TYPE" questionType
        |> String.replace "TAGS" tags
        |> String.replace "PREFILL" prefill
        |> String.replace "EXTRA" extra


from : String -> Bool -> String
from source locked =
    "{ \"sourceQuestionUuid\": \""
        ++ source
        ++ "\", \"template\": \"t\", \"integrationOnly\": "
        ++ (if locked then
                "true"

            else
                "false"
           )
        ++ " }"


value : String
value =
    """, "valueType": "StringQuestionValueType", "validations": [] """


integration : String
integration =
    """, "integrationUuid": "int", "variables": {} """


{-| A chapter with a source, its neighbours, an options question whose answer has
a follow-up, a prefilled list (with a question and another source in its items),
a list that is not prefilled, and a prefilled integration question; and a second
chapter.
-}
km : KnowledgeModel
km =
    let
        json =
            """
            {
                "uuid": "8a703cfa-450f-421a-8819-875619ccb54d",
                "chapterUuids": ["c", "c2"],
                "tagUuids": ["t1"], "integrationUuids": ["int"], "metricUuids": [], "phaseUuids": [], "resourceCollectionUuids": [], "annotations": [],
                "entities": {
                    "chapters": {
                        "c": { "uuid": "c", "title": "C", "text": null, "questionUuids": ["src", "n1", "locked", "opts", "list", "list2", "pi", "file"], "annotations": [] },
                        "c2": { "uuid": "c2", "title": "C2", "text": null, "questionUuids": ["far"], "annotations": [] }
                    },
                    "questions": { QUESTIONS },
                    "answers": { "a": { "uuid": "a", "label": "A", "advice": null, "metricMeasures": [], "followUpUuids": ["f1"], "annotations": [] } },
                    "choices": {}, "experts": {}, "references": {}, "resourceCollections": {}, "resourcePages": {},
                    "integrations": {
                        "int": {
                            "integrationType": "ApiIntegration", "uuid": "int", "name": "ORCID", "annotations": [],
                            "allowCustomReply": true, "variables": [], "requestAllowEmptySearch": true, "requestBody": null, "requestHeaders": [],
                            "requestMethod": "GET", "requestUrl": "https://example.com", "responseItemTemplate": "{{ item.name }}",
                            "responseItemTemplateForSelection": null, "responseListField": "items", "testQ": "",
                            "testResponse": {
                                "request": { "method": "GET", "url": "https://example.com", "headers": [], "body": null },
                                "response": { "responseType": "SuccessTypeHintResponse", "status": 200, "contentType": "application/json", "body": "{\\"items\\": [{\\"name\\": \\"Jane\\"}, {\\"name\\": \\"Joe\\"}]}" }
                            },
                            "testVariables": {}
                        }
                    },
                    "tags": { "t1": { "uuid": "t1", "name": "Core", "description": null, "color": "#000000", "annotations": [] } },
                    "metrics": {}, "phases": {}
                }
            }
            """
                |> String.replace "QUESTIONS"
                    (String.join ", "
                        [ question "src" "IntegrationQuestion" "[\"t1\"]" "null" integration
                        , question "n1" "ValueQuestion" "[]" (from "src" False) value
                        , question "locked" "ValueQuestion" "[]" (from "src" True) value
                        , question "opts" "OptionsQuestion" "[]" "null" ", \"answerUuids\": [\"a\"]"
                        , question "f1" "ValueQuestion" "[]" "null" value
                        , question "list" "ListQuestion" "[]" (from "src" False) ", \"itemTemplateQuestionUuids\": [\"li\", \"innerSrc\"]"
                        , question "li" "ValueQuestion" "[]" (from "list" False) value
                        , question "innerSrc" "IntegrationQuestion" "[]" "null" integration
                        , question "list2" "ListQuestion" "[]" "null" ", \"itemTemplateQuestionUuids\": [\"l2i\"]"
                        , question "l2i" "ValueQuestion" "[]" "null" value
                        , question "pi" "IntegrationQuestion" "[]" (from "src" False) integration
                        , question "file" "FileQuestion" "[]" "null" ", \"maxSize\": null, \"fileTypes\": null"
                        , question "far" "ValueQuestion" "[]" "null" value
                        ]
                    )
    in
    Result.withDefault KnowledgeModel.empty (D.decodeString KnowledgeModel.decoder json)


get : String -> Maybe Question
get uuid =
    KnowledgeModel.getQuestion uuid km


valid : String -> String -> Bool
valid target source =
    Maybe.map2 (Prefill.isValidSource km (KnowledgeModel.createParentMap km)) (get target) (get source)
        |> Maybe.withDefault False


scopeTest : Test
scopeTest =
    describe "Prefill.isValidSource"
        [ test "the knowledge model decodes" <|
            \_ -> List.length (KnowledgeModel.getAllQuestions km) |> Expect.equal 13
        , test "the source's neighbours" <|
            \_ -> valid "n1" "src" |> Expect.equal True
        , test "the follow-ups of its neighbours" <|
            \_ -> valid "f1" "src" |> Expect.equal True
        , test "a list question as a target" <|
            \_ -> valid "list" "src" |> Expect.equal True
        , test "a prefilled list for the questions of its items" <|
            \_ -> valid "li" "list" |> Expect.equal True
        , test "not inside a list item from outside it" <|
            \_ -> ( valid "li" "src", valid "l2i" "src" ) |> Expect.equal ( False, False )
        , test "not in another chapter" <|
            \_ -> valid "far" "src" |> Expect.equal False
        , test "not from a list that is not prefilled" <|
            \_ -> valid "n1" "list2" |> Expect.equal False
        , test "a source inside a list item reaches only that item" <|
            \_ -> ( valid "li" "innerSrc", valid "n1" "innerSrc" ) |> Expect.equal ( True, False )
        , test "not from a prefilled integration question" <|
            \_ -> valid "n1" "pi" |> Expect.equal False
        , test "not an integration question others are prefilled from" <|
            \_ -> valid "src" "innerSrc" |> Expect.equal False
        , test "not a file question, nor from a value question, nor from itself" <|
            \_ -> ( valid "file" "src", valid "n1" "far", valid "src" "src" ) |> Expect.equal ( False, False, False )
        , test "the questions prefilled from a source" <|
            \_ ->
                Prefill.targetsOf km "src"
                    |> List.map Question.getUuid
                    |> List.sort
                    |> Expect.equal [ "list", "locked", "n1", "pi" ]
        ]


warningsTest : Test
warningsTest =
    describe "Prefill.warnings"
        [ test "a locked target of a source that takes a custom answer, with tags the source has and it has not" <|
            \_ ->
                Maybe.map (Prefill.warnings Gettext.defaultLocale km) (get "locked")
                    |> Expect.equal
                        (Just
                            [ "This question can only be filled by picking an item in Title of src. A custom answer there clears it."
                            , "In projects without Title of src, this question is editable."
                            ]
                        )
        , test "nothing for an editable target" <|
            \_ ->
                Maybe.map (Prefill.warnings Gettext.defaultLocale km) (get "n1")
                    |> Expect.equal (Just [])
        ]


sampleTest : Test
sampleTest =
    describe "Prefill.sampleItem"
        [ test "the first item of the integration's test response" <|
            \_ ->
                Maybe.andThen (Prefill.sampleItem km (always Nothing)) (get "n1")
                    |> Expect.equal (Just (JsonValue.ObjectValue [ ( "name", JsonValue.StringValue "Jane" ) ]))
        , test "the first element of the list's own preview output" <|
            \_ ->
                Maybe.andThen (Prefill.sampleItem km (always (Just "[{\"org\": \"CU\"}, {\"org\": \"MU\"}]"))) (get "li")
                    |> Expect.equal (Just (JsonValue.ObjectValue [ ( "org", JsonValue.StringValue "CU" ) ]))
        , test "none for a list without a preview" <|
            \_ ->
                Maybe.andThen (Prefill.sampleItem km (always Nothing)) (get "li")
                    |> Expect.equal Nothing
        ]


applyTest : Test
applyTest =
    let
        prefill =
            Just { sourceQuestionUuid = "src", template = "{{ item.name }}", integrationOnly = True }

        setPrefill =
            { changed = True, value = Just prefill }

        init =
            EditQuestionValueEventData.init
    in
    describe "prefill in question events"
        [ test "an edit sets it" <|
            \_ ->
                get "far"
                    |> Maybe.map (EditQuestionEventData.apply (EditQuestionValueEvent { init | prefill = setPrefill }))
                    |> Maybe.andThen Question.getPrefill
                    |> Expect.equal prefill
        , test "an edit that does not touch it keeps it" <|
            \_ ->
                get "n1"
                    |> Maybe.map (EditQuestionEventData.apply (EditQuestionValueEvent EditQuestionValueEventData.init))
                    |> Maybe.andThen Question.getPrefill
                    |> Maybe.map .sourceQuestionUuid
                    |> Expect.equal (Just "src")
        , test "changing the question to a file question drops it" <|
            \_ ->
                get "n1"
                    |> Maybe.map (EditQuestionEventData.apply (EditQuestionFileEvent EditQuestionFileEventData.init) >> Question.getPrefill)
                    |> Expect.equal (Just Nothing)
        , test "squashing keeps the later change" <|
            \_ ->
                EditQuestionValueEventData.squash { init | prefill = setPrefill } { init | prefill = { changed = True, value = Just Nothing } }
                    |> .prefill
                    |> EventField.getValue
                    |> Expect.equal (Just Nothing)
        ]
