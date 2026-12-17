module Common.Pages.KMEditor.Editor.QuestionOptionsTest exposing (suite)

{-| The questions a field can point at, grouped by chapter: what Item Select,
Prefill and a cross reference's Target Question choose from.
-}

import Common.Api.Models.Event exposing (Event)
import Common.Api.Models.Event.AddQuestionEventData as AddQuestionEventData
import Common.Api.Models.Event.EventContent exposing (EventContent(..))
import Common.Api.Models.KnowledgeModel as KnowledgeModel
import Common.Api.Models.KnowledgeModel.Question as Question
import Common.Api.Models.KnowledgeModelEditor.KnowledgeModelEditorState exposing (KnowledgeModelEditorState(..))
import Common.Pages.KMEditor.Editor.EditorContext as EditorContext exposing (EditorContext)
import Common.Pages.KMEditor.Editor.QuestionOptions as QuestionOptions
import Dict
import Expect
import Gettext
import Test exposing (Test, describe, test)
import Time
import Uuid
import Version



-- FIXTURES


kmUuid : String
kmUuid =
    "00000000-0000-4000-8000-000000000000"


context : List Event -> EditorContext
context events =
    EditorContext.init
        { uuid = Uuid.fromUuidString "11111111-1111-4111-8111-111111111111"
        , name = "Editor"
        , description = ""
        , id = "editor"
        , language = "en"
        , license = ""
        , readme = ""
        , version = Version.create 1 0 0
        , knowledgeModel =
            { uuid = Uuid.fromUuidString kmUuid
            , chapterUuids = []
            , tagUuids = []
            , integrationUuids = []
            , metricUuids = []
            , phaseUuids = []
            , resourceCollectionUuids = []
            , entities = KnowledgeModel.empty.entities
            , annotations = []
            }
        , forkOfPackage = Nothing
        , previousPackage = Nothing
        , events = events
        , state = Edited
        , replies = Dict.empty
        , workspaceUuid = Nothing
        }
        Nothing


event : String -> String -> EventContent -> Event
event parentUuid entityUuid content =
    { uuid = "event-" ++ entityUuid
    , parentUuid = parentUuid
    , entityUuid = entityUuid
    , content = content
    , createdAt = Time.millisToPosix 0
    }


chapter : String -> String -> Event
chapter uuid title =
    event kmUuid uuid (AddChapterEvent { title = title, text = Nothing, annotations = [] })


question : String -> String -> String -> Event
question parentUuid uuid title =
    event parentUuid
        uuid
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionOptionsEvent
                { title = title, text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )


list : String -> String -> String -> Event
list parentUuid uuid title =
    event parentUuid
        uuid
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionListEvent
                { title = title, text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )


answer : String -> String -> String -> Event
answer parentUuid uuid label =
    event parentUuid uuid (AddAnswerEvent { label = label, advice = Nothing, metricMeasures = [], annotations = [] })


delete : EventContent -> String -> Event
delete content uuid =
    event "" uuid content


options : (Question.Question -> Bool) -> List Event -> List ( String, List ( String, String ) )
options wanted events =
    QuestionOptions.chapterQuestionOptions Gettext.defaultLocale (context events) wanted


all : List Event -> List ( String, List ( String, String ) )
all =
    options (always True)


labels : List Event -> List ( String, List String )
labels =
    List.map (Tuple.mapSecond (List.map Tuple.second)) << all



-- TESTS


suite : Test
suite =
    describe "Common.Pages.KMEditor.Editor.QuestionOptions"
        [ describe "chapters"
            [ test "are numbered, and keep their number when the one above has nothing to offer" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , chapter "c2" "Second"
                        , question "c2" "q1" "Question"
                        ]
                        |> Expect.equal [ ( "2. Second", [ "Question" ] ) ]
            , test "an untitled chapter and an untitled question get a fallback" <|
                \_ ->
                    labels [ chapter "c1" "", question "c1" "q1" "" ]
                        |> Expect.equal [ ( "1. Untitled chapter", [ "Untitled question" ] ) ]
            , test "a deleted chapter is left out, and the chapters after it are numbered as the questionnaire numbers them" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "One"
                        , chapter "c2" "Second"
                        , question "c2" "q2" "Two"
                        , delete DeleteChapterEvent "c1"
                        ]
                        |> Expect.equal [ ( "1. Second", [ "Two" ] ) ]
            ]
        , describe "questions"
            [ test "come in questionnaire order, with follow-ups and item questions after their parent" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Options"
                        , answer "q1" "a1" "Yes"
                        , question "a1" "f1" "Follow-up"
                        , list "c1" "l1" "List"
                        , question "l1" "i1" "Item"
                        , question "c1" "q2" "Last"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Options", "Follow-up", "List", "Item", "Last" ] ) ]
            , test "a deleted question and its follow-ups are left out" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Options"
                        , answer "q1" "a1" "Yes"
                        , question "a1" "f1" "Follow-up"
                        , question "c1" "q2" "Kept"
                        , delete DeleteQuestionEvent "q1"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Kept" ] ) ]
            , test "the follow-ups of a deleted answer are left out" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Options"
                        , answer "q1" "a1" "Yes"
                        , question "a1" "f1" "Follow-up"
                        , delete DeleteAnswerEvent "a1"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Options" ] ) ]
            , test "the test picks the questions" <|
                \_ ->
                    options Question.isList
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Options"
                        , list "c1" "l1" "List"
                        ]
                        |> Expect.equal [ ( "1. First", [ ( "l1", "List" ) ] ) ]
            , test "the values are the questions' uuids" <|
                \_ ->
                    all [ chapter "c1" "First", question "c1" "q1" "One", question "c1" "q2" "Two" ]
                        |> Expect.equal [ ( "1. First", [ ( "q1", "One" ), ( "q2", "Two" ) ] ) ]
            ]
        , describe "repeated titles"
            [ test "are told apart by the question they sit under" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Is the data shared?"
                        , answer "q1" "a1" "Yes"
                        , question "a1" "f1" "Other?"
                        , list "c1" "l1" "Datasets"
                        , question "l1" "i1" "Other?"
                        ]
                        |> Expect.equal
                            [ ( "1. First"
                              , [ "Is the data shared?", "Other? (Is the data shared?)", "Datasets", "Other? (Datasets)" ]
                              )
                            ]
            , test "under the same question, they are numbered as well" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Shared?"
                        , answer "q1" "a1" "Yes"
                        , question "a1" "f1" "Other?"
                        , answer "q1" "a2" "No"
                        , question "a2" "f2" "Other?"
                        ]
                        |> Expect.equal
                            [ ( "1. First", [ "Shared?", "Other? (Shared?) (1)", "Other? (Shared?) (2)" ] ) ]
            , test "right in the chapter, they are numbered" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Same"
                        , question "c1" "q2" "Same"
                        , question "c1" "q3" "Other"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Same (1)", "Same (2)", "Other" ] ) ]
            , test "in two different chapters, they are left as they are" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Same"
                        , chapter "c2" "Second"
                        , question "c2" "q2" "Same"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Same" ] ), ( "2. Second", [ "Same" ] ) ]
            , test "a deleted question does not make a title repeated" <|
                \_ ->
                    labels
                        [ chapter "c1" "First"
                        , question "c1" "q1" "Same"
                        , question "c1" "q2" "Same"
                        , delete DeleteQuestionEvent "q2"
                        ]
                        |> Expect.equal [ ( "1. First", [ "Same" ] ) ]
            ]
        ]
