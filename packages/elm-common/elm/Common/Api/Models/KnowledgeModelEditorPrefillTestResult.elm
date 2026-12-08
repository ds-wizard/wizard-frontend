module Common.Api.Models.KnowledgeModelEditorPrefillTestResult exposing
    ( KnowledgeModelEditorPrefillTestResult
    , decoder
    )

import Common.Api.Models.ProjectDetail.Reply.ReplyValue as ReplyValue exposing (ReplyValue)
import Common.Api.ServerError as ServerError
import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D


{-| A prefill template rendered against a sample item: the output (none when rendering failed), the reply it means and
why it means none.
-}
type alias KnowledgeModelEditorPrefillTestResult =
    { output : Maybe String
    , value : Maybe ReplyValue
    , warnings : List ServerError.Message
    }


decoder : Decoder KnowledgeModelEditorPrefillTestResult
decoder =
    D.succeed KnowledgeModelEditorPrefillTestResult
        |> D.optional "output" (D.nullable D.string) Nothing
        |> D.optional "value" (D.nullable ReplyValue.decoder) Nothing
        |> D.optional "warnings" (D.list ServerError.messageDecoder) []
