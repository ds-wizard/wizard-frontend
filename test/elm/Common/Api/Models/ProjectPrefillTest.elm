module Common.Api.Models.ProjectPrefillTest exposing (prefillTestResultTest, projectPrefillTest, questionPrefillTest)

import Common.Api.Models.KnowledgeModel.Question.QuestionPrefill as QuestionPrefill
import Common.Api.Models.KnowledgeModelEditorPrefillTestResult as PrefillTestResult
import Common.Api.Models.ProjectDetail.Reply.ReplyValue exposing (ReplyValue(..))
import Common.Api.Models.ProjectPrefill as ProjectPrefill exposing (ChangeKind(..), Request(..))
import Expect
import Json.Decode as D
import Json.Encode as E
import Json.Value as JsonValue
import Test exposing (Test, describe, test)


questionPrefillTest : Test
questionPrefillTest =
    describe "QuestionPrefill"
        [ test "decodes and encodes" <|
            \_ ->
                let
                    json =
                        """{"sourceQuestionUuid":"q","template":"{{ item.name }}","integrationOnly":true}"""
                in
                D.decodeString QuestionPrefill.decoder json
                    |> Result.map (QuestionPrefill.encode >> E.encode 0)
                    |> Expect.equal (Ok json)
        ]


projectPrefillTest : Test
projectPrefillTest =
    describe "ProjectPrefill"
        [ test "encodes a single request" <|
            \_ ->
                ProjectPrefill.encodeRequest (SingleRequest { sourcePath = "c.q", item = { value = "Jane", raw = JsonValue.ObjectValue [ ( "id", JsonValue.StringValue "1" ) ] } })
                    |> E.encode 0
                    |> Expect.equal """{"mode":"SinglePrefillMode","sourcePath":"c.q","item":{"value":"Jane","raw":{"id":"1"}}}"""
        , test "encodes a clear request" <|
            \_ ->
                ProjectPrefill.encodeRequest (ClearRequest { sourcePath = "c.q" })
                    |> E.encode 0
                    |> Expect.equal """{"mode":"ClearPrefillMode","sourcePath":"c.q"}"""
        , test "decodes the response" <|
            \_ ->
                let
                    json =
                        """
                        { "changes": [
                            { "path": "c.email", "kind": "OverwritePrefillChangeKind",
                              "current": { "type": "StringReply", "value": "old" },
                              "value": { "type": "StringReply", "value": "new" },
                              "group": null, "warnings": [] },
                            { "path": "c.list", "kind": "AddItemPrefillChangeKind", "current": null,
                              "value": { "type": "ItemListReply", "value": ["i1"] }, "group": "i1", "warnings": [] },
                            { "path": "c.role", "kind": "WarningPrefillChangeKind", "current": null, "value": null, "group": null,
                              "warnings": [ { "code": "warning.prefill.unknown_answer", "defaultMessage": "x", "params": ["PI", "Role"] } ] }
                          ],
                          "freshness": [ { "path": "c.email", "current": { "type": "StringReply", "value": "old" } }, { "path": "c.list", "current": null } ] }
                        """
                in
                D.decodeString ProjectPrefill.decoder json
                    |> Result.map (\prefill -> ( List.map (\c -> ( c.path, c.kind, ( c.current, c.value, c.group ) )) prefill.changes, List.map (.warnings >> List.map .code) prefill.changes, prefill.freshness ))
                    |> Expect.equal
                        (Ok
                            ( [ ( "c.email", OverwriteChange, ( Just (StringReply "old"), Just (StringReply "new"), Nothing ) )
                              , ( "c.list", AddItemChange, ( Nothing, Just (ItemListReply [ "i1" ]), Just "i1" ) )
                              , ( "c.role", WarningChange, ( Nothing, Nothing, Nothing ) )
                              ]
                            , [ [], [], [ "warning.prefill.unknown_answer" ] ]
                            , [ { path = "c.email", current = Just (StringReply "old") }, { path = "c.list", current = Nothing } ]
                            )
                        )
        , test "decodes every kind" <|
            \_ ->
                [ "Fill", "Overwrite", "AddItem", "Locked", "ClearReference", "Warning" ]
                    |> List.map (\kind -> "{\"changes\":[{\"path\":\"p\",\"kind\":\"" ++ kind ++ "PrefillChangeKind\"}],\"freshness\":[]}")
                    |> List.map (D.decodeString ProjectPrefill.decoder >> Result.map (.changes >> List.map .kind))
                    |> Expect.equal (List.map (\kind -> Ok [ kind ]) [ FillChange, OverwriteChange, AddItemChange, LockedChange, ClearReferenceChange, WarningChange ])
        ]


prefillTestResultTest : Test
prefillTestResultTest =
    describe "KnowledgeModelEditorPrefillTestResult"
        [ test "decodes a result" <|
            \_ ->
                D.decodeString PrefillTestResult.decoder """{"output":"PI","value":{"type":"AnswerReply","value":"a"},"warnings":[]}"""
                    |> Expect.equal (Ok { output = Just "PI", value = Just (AnswerReply "a"), warnings = [] })
        , test "decodes a failure" <|
            \_ ->
                D.decodeString PrefillTestResult.decoder """{"output":null,"value":null,"warnings":[{"code":"warning.prefill.template_failed","defaultMessage":"","params":["boom"]}]}"""
                    |> Result.map (\result -> ( result.output, List.map .params result.warnings ))
                    |> Expect.equal (Ok ( Nothing, [ [ "boom" ] ] ))
        ]
