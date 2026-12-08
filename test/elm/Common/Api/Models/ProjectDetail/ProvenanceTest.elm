module Common.Api.Models.ProjectDetail.ProvenanceTest exposing (eventTest, provenanceTest, replyTest)

import Common.Api.Models.ProjectDetail.ProjectEvent as ProjectEvent exposing (ProjectEvent)
import Common.Api.Models.ProjectDetail.Provenance as Provenance exposing (Provenance(..))
import Common.Api.Models.ProjectDetail.Reply as Reply
import Common.Api.Models.ProjectDetail.Reply.ReplyValue exposing (ReplyValue(..))
import Expect
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)
import Time
import Uuid


provenance : Provenance
provenance =
    PrefillProvenance
        { sourcePath = "chapter.person"
        , integrationUuid = Uuid.fromUuidString "00000000-0000-4000-8000-000000000002"
        }


provenanceJson : String
provenanceJson =
    """{"type":"PrefillProvenanceType","sourcePath":"chapter.person","integrationUuid":"00000000-0000-4000-8000-000000000002"}"""


provenanceTest : Test
provenanceTest =
    describe "Provenance"
        [ test "decodes a prefill provenance" <|
            \_ ->
                D.decodeString Provenance.decoder provenanceJson
                    |> Expect.equal (Ok provenance)
        , test "encodes it as the server expects it" <|
            \_ ->
                Provenance.encode provenance
                    |> E.encode 0
                    |> Expect.equal provenanceJson
        , test "fails on an unknown type" <|
            \_ ->
                D.decodeString Provenance.decoder """{"type":"ImporterProvenanceType"}"""
                    |> Expect.err
        ]


setReplyJson : String -> String
setReplyJson provenanceField =
    """
    {
        "type": "SetReplyEvent",
        "uuid": "00000000-0000-4000-8000-000000000001",
        "path": "chapter.name",
        "value": { "type": "StringReply", "value": "Jane" },
        "createdAt": "2026-11-19T10:00:00Z",
        "createdBy": null
        PROVENANCE
    }
    """
        |> String.replace "PROVENANCE" provenanceField


setReply : Maybe Provenance -> ProjectEvent
setReply mbProvenance =
    ProjectEvent.SetReply
        { uuid = Uuid.fromUuidString "00000000-0000-4000-8000-000000000001"
        , path = "chapter.name"
        , value = StringReply "Jane"
        , createdAt = Time.millisToPosix 1795082400000
        , createdBy = Nothing
        , provenance = mbProvenance
        }


eventTest : Test
eventTest =
    describe "events with provenance"
        [ test "decode the provenance" <|
            \_ ->
                D.decodeString ProjectEvent.decoder (setReplyJson (", \"provenance\": " ++ provenanceJson))
                    |> Expect.equal (Ok (setReply (Just provenance)))
        , test "decode a null provenance" <|
            \_ ->
                D.decodeString ProjectEvent.decoder (setReplyJson ", \"provenance\": null")
                    |> Expect.equal (Ok (setReply Nothing))
        , test "decode without provenance" <|
            \_ ->
                D.decodeString ProjectEvent.decoder (setReplyJson "")
                    |> Expect.equal (Ok (setReply Nothing))
        , test "encode the provenance" <|
            \_ ->
                ProjectEvent.encode (setReply (Just provenance))
                    |> D.decodeValue (D.field "provenance" Provenance.decoder)
                    |> Expect.equal (Ok provenance)
        , test "encode no provenance field without one" <|
            \_ ->
                ProjectEvent.encode (setReply Nothing)
                    |> D.decodeValue (D.maybe (D.field "provenance" D.value))
                    |> Expect.equal (Ok Nothing)
        , test "every reply event carries it" <|
            \_ ->
                let
                    events =
                        [ """{"type":"ClearReplyEvent","uuid":"00000000-0000-4000-8000-000000000001","path":"a","createdAt":"2026-11-19T10:00:00Z","createdBy":null,"provenance":PROVENANCE}"""
                        , """{"type":"DeleteItemEvent","uuid":"00000000-0000-4000-8000-000000000001","path":"a","itemUuid":"i","itemTitle":null,"createdAt":"2026-11-19T10:00:00Z","createdBy":null,"provenance":PROVENANCE}"""
                        , """{"type":"SetPhaseEvent","uuid":"00000000-0000-4000-8000-000000000001","phaseUuid":null,"createdAt":"2026-11-19T10:00:00Z","createdBy":null,"provenance":PROVENANCE}"""
                        , """{"type":"SetLabelsEvent","uuid":"00000000-0000-4000-8000-000000000001","path":"a","value":[],"createdAt":"2026-11-19T10:00:00Z","createdBy":null,"provenance":PROVENANCE}"""
                        ]
                in
                events
                    |> List.map (String.replace "PROVENANCE" provenanceJson >> D.decodeString ProjectEvent.decoder >> Result.map (ProjectEvent.encode >> D.decodeValue (D.field "provenance" Provenance.decoder)))
                    |> Expect.equal (List.repeat 4 (Ok (Ok provenance)))
        ]


replyTest : Test
replyTest =
    describe "Reply"
        [ test "decodes and encodes the provenance" <|
            \_ ->
                let
                    json =
                        """{"value":{"type":"StringReply","value":"Jane"},"createdAt":"2026-11-19T10:00:00Z","createdBy":null,"provenance":PROVENANCE}"""
                            |> String.replace "PROVENANCE" provenanceJson
                in
                D.decodeString Reply.decoder json
                    |> Result.map (Reply.encode >> D.decodeValue Reply.decoder >> Result.map .provenance)
                    |> Expect.equal (Ok (Ok (Just provenance)))
        , test "decodes without provenance" <|
            \_ ->
                D.decodeString Reply.decoder """{"value":{"type":"StringReply","value":"Jane"},"createdAt":"2026-11-19T10:00:00Z","createdBy":null}"""
                    |> Result.map .provenance
                    |> Expect.equal (Ok Nothing)
        ]
