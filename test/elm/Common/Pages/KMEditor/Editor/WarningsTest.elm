module Common.Pages.KMEditor.Editor.WarningsTest exposing (suite)

{-| What each warning is about.

A warning names the entity it belongs to and, where it is about one field, that
field — which is what lets following a warning put the caret on the thing that
has to change rather than at the top of a form. The names here are the form's
own (`Entity.fieldId`), so a field renamed in the form and not here would send
the reader nowhere; that is what these tests are for.

A warning about the shape of an entity rather than one of its values — an
options question with no answers — is about the button that makes the first one,
because that is the only thing on the form that can be done about it.

-}

import Common.Api.Models.Event exposing (Event)
import Common.Api.Models.Event.AddIntegrationApiEventData as AddIntegrationApiEventData
import Common.Api.Models.Event.AddIntegrationEventData as AddIntegrationEventData
import Common.Api.Models.Event.AddQuestionEventData as AddQuestionEventData
import Common.Api.Models.Event.AddReferenceEventData as AddReferenceEventData
import Common.Api.Models.Event.EventContent exposing (EventContent(..))
import Common.Api.Models.KnowledgeModel as KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModelEditor.KnowledgeModelEditorState exposing (KnowledgeModelEditorState(..))
import Common.Pages.KMEditor.Editor.EditorContext as EditorContext
import Common.Pages.KMEditor.Editor.Warnings as Warnings
import Dict
import Expect
import Gettext
import List.Extra as List
import Test exposing (Test, describe, test)
import Time
import Uuid
import Version


uuidOf : String -> String
uuidOf suffix =
    "00000000-0000-4000-8000-00000000000" ++ suffix


emptyKm : KnowledgeModel
emptyKm =
    { uuid = Uuid.fromUuidString (uuidOf "0")
    , chapterUuids = []
    , tagUuids = []
    , integrationUuids = []
    , metricUuids = []
    , phaseUuids = []
    , resourceCollectionUuids = []
    , entities = KnowledgeModel.empty.entities
    , annotations = []
    }


event : String -> String -> EventContent -> Event
event parentUuid entityUuid content =
    { uuid = "event-" ++ entityUuid
    , parentUuid = parentUuid
    , entityUuid = entityUuid
    , content = content
    , createdAt = Time.millisToPosix 0
    }


{-| A chapter with four things wrong under it: an options question with no
answers, an expert whose address is not one, a reference with no URL and an
integration question with no integration chosen.
-}
events : List Event
events =
    [ event (uuidOf "0") (uuidOf "c") (AddChapterEvent { title = "Chapter", text = Nothing, annotations = [] })
    , event (uuidOf "c")
        (uuidOf "q")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionOptionsEvent
                { title = "Question", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )
    , event (uuidOf "q") (uuidOf "e") (AddExpertEvent { name = "Expert", email = "not-an-address", annotations = [] })
    , event (uuidOf "q")
        (uuidOf "r")
        (AddReferenceEvent
            (AddReferenceEventData.AddReferenceURLEvent { url = "", label = "A reference", annotations = [] })
        )
    , event (uuidOf "c")
        (uuidOf "i")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionIntegrationEvent
                { title = "Integration question", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], integrationUuid = "", variables = Dict.empty, annotations = [] }
            )
        )
    , event (uuidOf "0") (uuidOf "m") (AddMetricEvent { title = "", abbreviation = Nothing, description = Nothing, annotations = [] })
    ]


warnings : List Warnings.Warning
warnings =
    warningsFor events


{-| The warnings about the request URL of an API integration with this URL.
-}
requestUrlWarnings : String -> List String
requestUrlWarnings requestUrl =
    let
        integration =
            AddIntegrationApiEventData.init
    in
    warningsFor
        [ event (uuidOf "0")
            (uuidOf "n")
            (AddIntegrationEvent (AddIntegrationEventData.AddIntegrationApiEvent { integration | name = "Integration", requestUrl = requestUrl }))
        ]
        |> List.filter (\warning -> warning.field == Just "requestUrl")
        |> List.map .message


warningsFor : List Event -> List Warnings.Warning
warningsFor kmEvents =
    Warnings.compute
        { locale = Gettext.defaultLocale
        , builtIns = []
        , secrets = []
        , isDeleted = always False
        }
        (EditorContext.getFilteredKM (editorContextFor kmEvents))


{-| The warnings as the editor computes them, with what is deleted in it.
-}
editorWarningsFor : List Event -> List Warnings.Warning
editorWarningsFor kmEvents =
    (EditorContext.computeWarnings { locale = Gettext.defaultLocale, builtIns = [], secrets = [] } (editorContextFor kmEvents)).warnings


editorContextFor : List Event -> EditorContext.EditorContext
editorContextFor kmEvents =
    EditorContext.init
        { uuid = Uuid.fromUuidString "11111111-1111-4111-8111-111111111111"
        , name = "Editor"
        , description = ""
        , id = "editor"
        , language = "en"
        , license = ""
        , readme = ""
        , version = Version.create 1 0 0
        , knowledgeModel = emptyKm
        , forkOfPackage = Nothing
        , previousPackage = Nothing
        , events = kmEvents
        , state = Edited
        , replies = Dict.empty
        , workspaceUuid = Nothing
        }
        Nothing


{-| A chapter with an options question whose answer has a list question as a
follow-up, and, right in the chapter, an item select of that list with a
reference to it.
-}
pointingAtFollowUpList : List Event
pointingAtFollowUpList =
    referenceTo (uuidOf "l")


referenceTo : String -> List Event
referenceTo targetUuid =
    [ event (uuidOf "0") (uuidOf "c") (AddChapterEvent { title = "Chapter", text = Nothing, annotations = [] })
    , event (uuidOf "c")
        (uuidOf "q")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionOptionsEvent
                { title = "Question", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )
    , event (uuidOf "q") (uuidOf "a") (AddAnswerEvent { label = "Yes", advice = Nothing, metricMeasures = [], annotations = [] })
    , event (uuidOf "a")
        (uuidOf "l")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionListEvent
                { title = "List", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )
    , event (uuidOf "l")
        (uuidOf "v")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionOptionsEvent
                { title = "Item", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], annotations = [] }
            )
        )
    , event (uuidOf "v") (uuidOf "b") (AddAnswerEvent { label = "Yes", advice = Nothing, metricMeasures = [], annotations = [] })
    , event (uuidOf "c")
        (uuidOf "s")
        (AddQuestionEvent
            (AddQuestionEventData.AddQuestionItemSelectEvent
                { title = "Select", text = Nothing, requiredPhaseUuid = Nothing, prefill = Nothing, tagUuids = [], listQuestionUuid = Just (uuidOf "l"), annotations = [] }
            )
        )
    , event (uuidOf "s")
        (uuidOf "r")
        (AddReferenceEvent
            (AddReferenceEventData.AddReferenceCrossEvent { targetUuid = targetUuid, description = "", annotations = [] })
        )
    ]


{-| What the editor warns about the item select and its reference.
-}
pointerWarnings : List Event -> List ( String, Maybe String )
pointerWarnings kmEvents =
    editorWarningsFor kmEvents
        |> List.filter (\warning -> List.member warning.editorUuid [ uuidOf "s", uuidOf "r" ])
        |> List.map (\warning -> ( warning.editorUuid, warning.field ))


{-| The field named by the warning about this entity.
-}
fieldFor : String -> Maybe (Maybe String)
fieldFor entityUuid =
    warnings
        |> List.find (\warning -> warning.editorUuid == entityUuid)
        |> Maybe.map .field


suite : Test
suite =
    describe "Common.Pages.KMEditor.Editor.Warnings"
        [ describe "what a warning is about"
            [ test "an options question with no answers is about the button that adds one" <|
                \_ -> Expect.equal (Just (Just "answers-add")) (fieldFor (uuidOf "q"))
            , test "an address that is not one is about the address" <|
                \_ -> Expect.equal (Just (Just "email")) (fieldFor (uuidOf "e"))
            , test "a reference with no URL is about the URL" <|
                \_ -> Expect.equal (Just (Just "url")) (fieldFor (uuidOf "r"))
            , test "an integration question with no integration is about the integration" <|
                \_ -> Expect.equal (Just (Just "integration")) (fieldFor (uuidOf "i"))
            , test "an unnamed metric is about its title" <|
                \_ -> Expect.equal (Just (Just "title")) (fieldFor (uuidOf "m"))
            ]
        , describe "and every one of them"
            [ test "belongs to an entity" <|
                \_ ->
                    warnings
                        |> List.filter (\warning -> String.isEmpty warning.editorUuid)
                        |> Expect.equalLists []
            , test "says something" <|
                \_ ->
                    warnings
                        |> List.filter (\warning -> String.isEmpty warning.message)
                        |> Expect.equalLists []
            , test "and there is one for each thing wrong, and no more" <|
                \_ -> Expect.equal 5 (List.length warnings)
            ]
        , describe "a question pointed at"
            [ test "is no warning while it is there" <|
                \_ -> Expect.equalLists [] (pointerWarnings pointingAtFollowUpList)
            , test "is one for the item select and for the reference once the answer it hangs under is deleted" <|
                \_ ->
                    pointerWarnings (pointingAtFollowUpList ++ [ event (uuidOf "q") (uuidOf "a") DeleteAnswerEvent ])
                        |> Expect.equalLists [ ( uuidOf "s", Just "listQuestion" ), ( uuidOf "r", Just "targetQuestion" ) ]
            , test "is one when it is not in the knowledge model at all" <|
                \_ ->
                    pointerWarnings (referenceTo "missing")
                        |> Expect.equalLists [ ( uuidOf "r", Just "targetQuestion" ) ]
            ]
        , describe "an integration's request URL"
            [ test "with {{ q }} is fine" <|
                \_ -> Expect.equalLists [] (requestUrlWarnings "https://example.com/?q={{ q }}")
            , test "with {{ rawQ }} through filters is fine" <|
                \_ ->
                    requestUrlWarnings "https://example.com/?q={{ rawQ | replace(\"https://orcid.org/\", \"\") | urlencode }}"
                        |> Expect.equalLists []
            , test "with neither is missing {{ q }}" <|
                \_ ->
                    requestUrlWarnings "https://example.com/"
                        |> Expect.equalLists [ "Missing {{ q }} in request URL for integration" ]
            , test "with an unknown property names it, and no filter" <|
                \_ ->
                    requestUrlWarnings "https://example.com/?q={{ q }}&p={{ page | int }}"
                        |> Expect.equalLists [ "Unknown Jinja property in request URL for integration: page" ]
            ]
        ]
