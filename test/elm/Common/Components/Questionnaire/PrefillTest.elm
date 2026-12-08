module Common.Components.Questionnaire.PrefillTest exposing (batchTest, freshnessTest, indexTest, nodesTest, ticksTest)

import Common.Api.Models.KnowledgeModel as KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModelPackage as KnowledgeModelPackage
import Common.Api.Models.ProjectDetail.ProjectEvent as ProjectEvent exposing (ProjectEvent)
import Common.Api.Models.ProjectDetail.Provenance exposing (Provenance(..))
import Common.Api.Models.ProjectDetail.Reply exposing (Reply)
import Common.Api.Models.ProjectDetail.Reply.ReplyValue exposing (ReplyValue(..))
import Common.Api.Models.ProjectDetail.Reply.ReplyValue.IntegrationReplyType exposing (IntegrationReplyType(..))
import Common.Api.Models.ProjectPrefill exposing (Change, ChangeKind(..))
import Common.Api.Models.ProjectQuestionnaire as ProjectQuestionnaire exposing (ProjectQuestionnaire)
import Common.Components.Questionnaire.Nodes as Nodes exposing (ContentNode(..))
import Common.Components.Questionnaire.Prefill as Prefill
import Common.Components.Questionnaire.ViewSettings as ViewSettings
import Dict exposing (Dict)
import Expect
import Gettext
import Json.Decode as D
import Json.Value as JsonValue
import Random
import Set
import Test exposing (Test, describe, test)
import Time
import Uuid



-- FIXTURE


integrationUuid : String
integrationUuid =
    "f0000000-0000-4000-8000-000000000001"


question : { uuid : String, questionType : String, title : String, prefill : String, extra : String } -> String
question q =
    """
    "UUID": {
        "uuid": "UUID", "questionType": "TYPE", "title": "TITLE", "text": null, "requiredPhaseUuid": null,
        "tagUuids": [], "referenceUuids": [], "expertUuids": [], "annotations": [], "prefill": PREFILL EXTRA
    }
    """
        |> String.replace "UUID" q.uuid
        |> String.replace "TYPE" q.questionType
        |> String.replace "TITLE" q.title
        |> String.replace "PREFILL" q.prefill
        |> String.replace "EXTRA" q.extra


prefillFrom : String -> Bool -> String
prefillFrom source locked =
    "{ \"sourceQuestionUuid\": \"" ++ source ++ "\", \"template\": \"{{ item.x }}\", \"integrationOnly\": " ++ boolJson locked ++ " }"


boolJson : Bool -> String
boolJson value =
    if value then
        "true"

    else
        "false"


valueExtra : String
valueExtra =
    """, "valueType": "StringQuestionValueType", "validations": [] """


integration : String
integration =
    ", \"integrationUuid\": \"" ++ integrationUuid ++ "\", \"variables\": {}"


{-| A chapter with a person picked from an integration, prefilling a name, a
locked role, an editable list of affiliations (whose organization comes from each
affiliation) and a locked list; another source with an editable target only.
-}
kmJson : List String -> String
kmJson chapterQuestions =
    """
    {
        "uuid": "8a703cfa-450f-421a-8819-875619ccb54d",
        "chapterUuids": ["c"],
        "tagUuids": [], "integrationUuids": ["INTEGRATION"], "metricUuids": [], "phaseUuids": [], "resourceCollectionUuids": [], "annotations": [],
        "entities": {
            "chapters": { "c": { "uuid": "c", "title": "Contributors", "text": null, "questionUuids": CHAPTER_QUESTIONS, "annotations": [] } },
            "questions": { QUESTIONS },
            "answers": { "a1": { "uuid": "a1", "label": "PI", "advice": null, "metricMeasures": [], "followUpUuids": [], "annotations": [] } },
            "choices": {}, "experts": {}, "references": {}, "resourceCollections": {}, "resourcePages": {},
            "integrations": {
                "INTEGRATION": {
                    "integrationType": "ApiIntegration", "uuid": "INTEGRATION", "name": "ORCID", "annotations": [],
                    "allowCustomReply": true, "variables": [], "requestAllowEmptySearch": true, "requestBody": null, "requestHeaders": [],
                    "requestMethod": "GET", "requestUrl": "https://example.com", "responseItemTemplate": "{{ item.name }}",
                    "responseItemTemplateForSelection": null, "responseListField": "items", "testQ": "", "testResponse": null, "testVariables": {}
                }
            },
            "tags": {}, "metrics": {}, "phases": {}
        }
    }
    """
        |> String.replace "INTEGRATION" integrationUuid
        |> String.replace "CHAPTER_QUESTIONS" ("[" ++ String.join ", " (List.map (\uuid -> "\"" ++ uuid ++ "\"") chapterQuestions) ++ "]")
        |> String.replace "QUESTIONS"
            (String.join ", "
                [ question { uuid = "person", questionType = "IntegrationQuestion", title = "Person", prefill = "null", extra = integration }
                , question { uuid = "name", questionType = "ValueQuestion", title = "Name", prefill = prefillFrom "person" False, extra = valueExtra }
                , question { uuid = "role", questionType = "OptionsQuestion", title = "Role", prefill = prefillFrom "person" True, extra = ", \"answerUuids\": [\"a1\"]" }
                , question { uuid = "affs", questionType = "ListQuestion", title = "Affiliations", prefill = prefillFrom "person" False, extra = ", \"itemTemplateQuestionUuids\": [\"org\"]" }
                , question { uuid = "org", questionType = "ValueQuestion", title = "Organization", prefill = prefillFrom "affs" True, extra = valueExtra }
                , question { uuid = "lockedList", questionType = "ListQuestion", title = "Grants", prefill = prefillFrom "person" True, extra = ", \"itemTemplateQuestionUuids\": [\"grant\"]" }
                , question { uuid = "grant", questionType = "ValueQuestion", title = "Grant", prefill = prefillFrom "lockedList" False, extra = valueExtra }
                , question { uuid = "other", questionType = "IntegrationQuestion", title = "Other source", prefill = "null", extra = integration }
                , question { uuid = "note", questionType = "ValueQuestion", title = "Note", prefill = prefillFrom "other" False, extra = valueExtra }
                , question { uuid = "sel", questionType = "ItemSelectQuestion", title = "Main grant", prefill = "null", extra = ", \"listQuestionUuid\": \"lockedList\"" }
                ]
            )


allQuestions : List String
allQuestions =
    [ "person", "name", "role", "affs", "lockedList", "other", "note", "sel" ]


km : KnowledgeModel
km =
    kmWith allQuestions


kmWith : List String -> KnowledgeModel
kmWith chapterQuestions =
    case D.decodeString KnowledgeModel.decoder (kmJson chapterQuestions) of
        Ok decoded ->
            decoded

        Err _ ->
            KnowledgeModel.empty


index : KnowledgeModel -> Prefill.Index
index knowledgeModel =
    Prefill.index knowledgeModel (KnowledgeModel.createParentMap knowledgeModel)


info : Bool -> KnowledgeModel -> String -> Maybe Prefill.Info
info enabled knowledgeModel path =
    String.split "." path
        |> List.reverse
        |> List.head
        |> Maybe.andThen (\questionUuid -> KnowledgeModel.getQuestion questionUuid knowledgeModel)
        |> Maybe.andThen (Prefill.info enabled knowledgeModel (KnowledgeModel.createParentMap knowledgeModel) path)


reply : ReplyValue -> Reply
reply replyValue =
    { value = replyValue, createdAt = Time.millisToPosix 0, createdBy = Nothing, provenance = Nothing }


questionnaire : Dict String Reply -> ProjectQuestionnaire
questionnaire replies =
    let
        base =
            ProjectQuestionnaire.createQuestionnaireDetail KnowledgeModelPackage.dummy km
    in
    { base | replies = replies }


change : ChangeKind -> String -> Maybe ReplyValue -> Maybe ReplyValue -> Maybe String -> Change
change kind path current replyValue group =
    { path = path, kind = kind, current = current, value = replyValue, group = group, warnings = [] }



-- INDEX


indexTest : Test
indexTest =
    describe "Prefill.index and info"
        [ test "an integration question with targets is a source" <|
            \_ ->
                List.map (Prefill.isSource (index km)) [ "person", "other", "name", "affs" ]
                    |> Expect.equal [ True, True, False, False ]
        , test "a source with a locked target has locked dependants" <|
            \_ ->
                List.map (Prefill.hasLockedDependants (index km)) [ "person", "other" ]
                    |> Expect.equal [ True, False ]
        , test "a locked target says where it is filled from" <|
            \_ ->
                info True km "c.role"
                    |> Expect.equal (Just { integrationName = "ORCID", sourceTitle = "Person", locked = True, sourcePath = Just "c.person" })
        , test "a target is not locked where prefilling does not run" <|
            \_ ->
                info False km "c.role"
                    |> Maybe.map .locked
                    |> Expect.equal (Just False)
        , test "an editable target is not locked" <|
            \_ ->
                info True km "c.name"
                    |> Maybe.map .locked
                    |> Expect.equal (Just False)
        , test "a question in a prefilled list's item goes back to the integration question" <|
            \_ ->
                info True km "c.affs.i1.org"
                    |> Expect.equal (Just { integrationName = "ORCID", sourceTitle = "Person", locked = True, sourcePath = Just "c.person" })
        , test "a source filtered out of the project neither prefills nor locks" <|
            \_ ->
                let
                    filtered =
                        kmWith (List.filter ((/=) "person") allQuestions)
                in
                ( Prefill.isSource (index filtered) "person", Maybe.map .locked (info True filtered "c.role") )
                    |> Expect.equal ( False, Just False )
        , test "the source of a question in a list item is where the list is filled from" <|
            \_ ->
                List.map (Prefill.originatingSourcePath km) [ "c.name", "c.affs", "c.affs.i1.org", "c.lockedList.n1.grant", "c.sel", "c.note" ]
                    |> Expect.equal [ Just "c.person", Just "c.person", Just "c.person", Just "c.person", Nothing, Just "c.other" ]
        , test "an importer can't change a locked question" <|
            \_ ->
                List.map (Prefill.isLockedPath km (KnowledgeModel.createParentMap km)) [ "c.role", "c.lockedList", "c.name", "c.affs.i1.org", "c.missing" ]
                    |> Expect.equal [ True, True, False, True, False ]
        , test "a question without prefill has no info" <|
            \_ ->
                info True km "c.sel"
                    |> Expect.equal Nothing
        ]



-- TICKS


rows : List Change
rows =
    [ change FillChange "c.name" Nothing (Just (StringReply "Jane")) Nothing
    , change OverwriteChange "c.note" (Just (StringReply "Mine")) (Just (StringReply "Theirs")) Nothing
    , change AddItemChange "c.affs" Nothing (Just (ItemListReply [ "i1" ])) (Just "i1")
    , change FillChange "c.affs.i1.org" Nothing (Just (StringReply "CU")) (Just "i1")
    , change LockedChange "c.role" Nothing (Just (AnswerReply "a1")) Nothing
    , change WarningChange "c.x" Nothing Nothing Nothing
    , change ClearReferenceChange "c.sel" (Just (ItemSelectReply "old")) Nothing Nothing
    , change LockedChange "c.affs.i1.locked" Nothing (Just (StringReply "L")) (Just "i1")
    ]


applied : Prefill.Ticks -> List Bool
applied ticks =
    List.map (Prefill.isApplied rows ticks) (List.range 0 (List.length rows - 1))


ticksTest : Test
ticksTest =
    describe "Prefill ticks"
        [ test "empty targets and new items are ticked, other answers are not" <|
            \_ ->
                Prefill.initialTicks rows
                    |> Set.toList
                    |> Expect.equal [ 0, 2, 3 ]
        , test "locked and reference rows are applied, warnings never" <|
            \_ ->
                applied (Prefill.initialTicks rows)
                    |> Expect.equal [ True, False, True, True, True, False, True, True ]
        , test "unticking a new item drops everything in it, locked rows included" <|
            \_ ->
                applied (Prefill.toggle rows 2 (Prefill.initialTicks rows))
                    |> Expect.equal [ True, False, False, False, True, False, True, False ]
        , test "a row inside an unticked item can't be ticked" <|
            \_ ->
                let
                    unticked =
                        Prefill.toggle rows 2 (Prefill.initialTicks rows)
                in
                ( Prefill.isEnabled rows unticked 3, Prefill.toggle rows 3 unticked == unticked )
                    |> Expect.equal ( False, True )
        , test "an answer somebody gave can be ticked to overwrite it" <|
            \_ ->
                applied (Prefill.toggle rows 1 (Prefill.initialTicks rows))
                    |> List.take 2
                    |> Expect.equal [ True, True ]
        , test "rows without a checkbox can't be toggled" <|
            \_ ->
                List.map (\i -> Prefill.toggle rows i (Prefill.initialTicks rows) == Prefill.initialTicks rows) [ 4, 5, 6 ]
                    |> Expect.equal [ True, True, True ]
        ]



-- FRESHNESS


freshnessTest : Test
freshnessTest =
    describe "Prefill.isFresh"
        [ test "fresh when the replies are as the preview saw them" <|
            \_ ->
                Prefill.isFresh "c.person"
                    [ { path = "c.name", current = Just (StringReply "Jane") }, { path = "c.affs", current = Nothing } ]
                    (Dict.fromList [ ( "c.name", reply (StringReply "Jane") ) ])
                    |> Expect.equal True
        , test "stale when somebody changed a target" <|
            \_ ->
                Prefill.isFresh "c.person"
                    [ { path = "c.name", current = Nothing } ]
                    (Dict.fromList [ ( "c.name", reply (StringReply "Joe") ) ])
                    |> Expect.equal False
        , test "stale when an item was added to a list" <|
            \_ ->
                Prefill.isFresh "c.person"
                    [ { path = "c.affs", current = Just (ItemListReply [ "e1" ]) } ]
                    (Dict.fromList [ ( "c.affs", reply (ItemListReply [ "e1", "e2" ]) ) ])
                    |> Expect.equal False
        , test "the source's own reply, which can be still typed, is left out" <|
            \_ ->
                Prefill.isFresh "c.person"
                    [ { path = "c.person", current = Nothing } ]
                    (Dict.fromList [ ( "c.person", reply (IntegrationReply (PlainType "typed")) ) ])
                    |> Expect.equal True
        ]



-- BATCH


sourceValue : ReplyValue
sourceValue =
    IntegrationReply (IntegrationType "Jane" (JsonValue.ObjectValue []))


batchRows : List Change
batchRows =
    [ change FillChange "c.name" Nothing (Just (StringReply "Jane")) Nothing
    , change LockedChange "c.lockedList" (Just (ItemListReply [ "old1", "kept" ])) (Just (ItemListReply [ "kept", "n1" ])) Nothing
    , change FillChange "c.lockedList.n1.grant" Nothing (Just (StringReply "G-1")) (Just "n1")
    , change AddItemChange "c.affs" Nothing (Just (ItemListReply [ "i1" ])) (Just "i1")
    , change FillChange "c.affs.i1.org" Nothing (Just (StringReply "CU")) (Just "i1")
    , change AddItemChange "c.affs" Nothing (Just (ItemListReply [ "i2" ])) (Just "i2")
    , change LockedChange "c.role" (Just (AnswerReply "a1")) Nothing Nothing
    , change ClearReferenceChange "c.sel" (Just (ItemSelectReply "old1")) Nothing Nothing
    , change OverwriteChange "c.note" (Just (StringReply "Mine")) (Just (StringReply "Theirs")) Nothing
    , change WarningChange "c.x" Nothing Nothing Nothing
    ]


toBatch : Maybe ReplyValue -> List Change -> Prefill.Ticks -> List ProjectEvent
toBatch source changes ticks =
    Prefill.toBatch
        { questionnaire = questionnaire (Dict.fromList [ ( "c.affs", reply (ItemListReply [ "e1" ]) ), ( "c.lockedList", reply (ItemListReply [ "old1", "kept" ]) ) ])
        , sourcePath = "c.person"
        , sourceValue = source
        , integrationUuid = Uuid.fromUuidString integrationUuid
        , changes = changes
        , ticks = ticks
        , seed = Random.initialSeed 1
        , now = Time.millisToPosix 0
        , user = Nothing
        }
        |> Tuple.first


describeEvent : ProjectEvent -> ( String, String, Maybe ReplyValue )
describeEvent event =
    case event of
        ProjectEvent.SetReply data ->
            ( "set", data.path, Just data.value )

        ProjectEvent.ClearReply data ->
            ( "clear", data.path, Nothing )

        ProjectEvent.DeleteItem data ->
            ( "delete " ++ data.itemUuid, data.path, Nothing )

        _ ->
            ( "other", "", Nothing )


provenanceOf : ProjectEvent -> Maybe Provenance
provenanceOf event =
    case event of
        ProjectEvent.SetReply data ->
            data.provenance

        ProjectEvent.ClearReply data ->
            data.provenance

        ProjectEvent.DeleteItem data ->
            data.provenance

        _ ->
            Nothing


batchTest : Test
batchTest =
    describe "Prefill.toBatch"
        [ test "saves the source, the deleted items, the lists, the answers and the cleared references, in that order" <|
            \_ ->
                toBatch (Just sourceValue) batchRows (Prefill.initialTicks batchRows)
                    |> List.map describeEvent
                    |> Expect.equal
                        [ ( "set", "c.person", Just sourceValue )
                        , ( "delete old1", "c.lockedList", Nothing )
                        , ( "set", "c.lockedList", Just (ItemListReply [ "kept", "n1" ]) )
                        , ( "set", "c.affs", Just (ItemListReply [ "e1", "i1", "i2" ]) )
                        , ( "set", "c.name", Just (StringReply "Jane") )
                        , ( "set", "c.lockedList.n1.grant", Just (StringReply "G-1") )
                        , ( "set", "c.affs.i1.org", Just (StringReply "CU") )
                        , ( "clear", "c.role", Nothing )
                        , ( "clear", "c.sel", Nothing )
                        ]
        , test "every prefill event has the provenance, the source's own does not" <|
            \_ ->
                toBatch (Just sourceValue) batchRows (Prefill.initialTicks batchRows)
                    |> List.map provenanceOf
                    |> Expect.equal
                        (Nothing :: List.repeat 8 (Just (PrefillProvenance { sourcePath = "c.person", integrationUuid = Uuid.fromUuidString integrationUuid })))
        , test "an unticked new item is not added, and nothing inside it is saved" <|
            \_ ->
                toBatch (Just sourceValue) batchRows (Prefill.toggle batchRows 3 (Prefill.initialTicks batchRows))
                    |> List.map describeEvent
                    |> List.filter (\( _, path, _ ) -> String.startsWith "c.affs" path)
                    |> Expect.equal [ ( "set", "c.affs", Just (ItemListReply [ "e1", "i2" ]) ) ]
        , test "a ticked overwrite is saved" <|
            \_ ->
                toBatch (Just sourceValue) batchRows (Prefill.toggle batchRows 8 (Prefill.initialTicks batchRows))
                    |> List.map describeEvent
                    |> List.member ( "set", "c.note", Just (StringReply "Theirs") )
                    |> Expect.equal True
        , test "clearing the source clears it first" <|
            \_ ->
                let
                    clearRows =
                        [ change LockedChange "c.lockedList" (Just (ItemListReply [ "old1" ])) (Just (ItemListReply [])) Nothing
                        , change LockedChange "c.role" (Just (AnswerReply "a1")) Nothing Nothing
                        ]
                in
                toBatch Nothing clearRows (Prefill.initialTicks clearRows)
                    |> List.map describeEvent
                    |> Expect.equal
                        [ ( "clear", "c.person", Nothing )
                        , ( "delete old1", "c.lockedList", Nothing )
                        , ( "set", "c.lockedList", Just (ItemListReply []) )
                        , ( "clear", "c.role", Nothing )
                        ]
        , test "a custom answer in the source is set with the clears" <|
            \_ ->
                toBatch (Just (IntegrationReply (PlainType "Someone"))) [] Set.empty
                    |> List.map describeEvent
                    |> Expect.equal [ ( "set", "c.person", Just (IntegrationReply (PlainType "Someone")) ) ]
        , test "one event per applied row, which is what the limit counts" <|
            \_ ->
                let
                    many =
                        List.map (\i -> change FillChange ("c.q" ++ String.fromInt i) Nothing (Just (StringReply "x")) Nothing) (List.range 1 1000)
                in
                ( List.length (toBatch (Just sourceValue) many (Prefill.initialTicks many)), Prefill.batchLimit )
                    |> Expect.equal ( 1001, 1000 )
        ]



-- NODES


nodesTest : Test
nodesTest =
    let
        build prefillIndex replies =
            Nodes.build
                { chapterUuid = "c"
                , questionnaire = questionnaire replies
                , collapsedPaths = Set.empty
                , resourcePageUrl = always ""
                , questionUrl = \path -> "/projects/q?questionPath=" ++ path
                , viewSettings = ViewSettings.all
                , locale = Gettext.defaultLocale
                , knowledgeModelParentMap = KnowledgeModel.createParentMap km
                , integrationPlugins = []
                , builtInIntegrations = []
                , prefillIndex = prefillIndex
                }

        questionNode path nodes =
            List.filterMap
                (\node ->
                    case node of
                        QuestionNode data ->
                            if data.questionPath == path then
                                Just data

                            else
                                Nothing

                        _ ->
                            Nothing
                )
                nodes
                |> List.head

        itemsEnd path nodes =
            List.filterMap
                (\node ->
                    case node of
                        ItemsEndNode data ->
                            if data.questionPath == path then
                                Just data.locked

                            else
                                Nothing

                        _ ->
                            Nothing
                )
                nodes
                |> List.head
    in
    describe "Nodes.build with prefill"
        [ test "a locked target's node is locked where prefilling runs" <|
            \_ ->
                build (Just (index km)) Dict.empty
                    |> questionNode "c.role"
                    |> Maybe.andThen .prefill
                    |> Maybe.map .locked
                    |> Expect.equal (Just True)
        , test "a prefilled question links to the question it is filled from" <|
            \_ ->
                build (Just (index km)) Dict.empty
                    |> questionNode "c.role"
                    |> Maybe.andThen .prefillSourceUrl
                    |> Expect.equal (Just "/projects/q?questionPath=c.person")
        , test "and not elsewhere" <|
            \_ ->
                build Nothing Dict.empty
                    |> questionNode "c.role"
                    |> Maybe.andThen .prefill
                    |> Maybe.map .locked
                    |> Expect.equal (Just False)
        , test "a locked list's items can't be added by hand" <|
            \_ ->
                ( itemsEnd "c.lockedList" (build (Just (index km)) Dict.empty), itemsEnd "c.affs" (build (Just (index km)) Dict.empty) )
                    |> Expect.equal ( Just True, Just False )
        , test "a source with locked targets holds a custom answer" <|
            \_ ->
                let
                    nodes =
                        build (Just (index km)) Dict.empty
                in
                ( Maybe.map .holdsCustomReply (questionNode "c.person" nodes), Maybe.map .holdsCustomReply (questionNode "c.other" nodes) )
                    |> Expect.equal ( Just True, Just False )
        ]
