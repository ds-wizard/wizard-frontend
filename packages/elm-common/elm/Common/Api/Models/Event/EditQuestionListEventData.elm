module Common.Api.Models.Event.EditQuestionListEventData exposing
    ( EditQuestionListEventData
    , decoder
    , encode
    , init
    , squash
    )

import Common.Api.Models.Event.EventField as EventField exposing (EventField)
import Common.Api.Models.KnowledgeModel.Annotation as Annotation exposing (Annotation)
import Common.Api.Models.KnowledgeModel.Question.QuestionPrefill as QuestionPrefill exposing (QuestionPrefill)
import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D
import Json.Encode as E
import Json.Encode.Extra as E


type alias EditQuestionListEventData =
    { title : EventField String
    , text : EventField (Maybe String)
    , requiredPhaseUuid : EventField (Maybe String)
    , prefill : EventField (Maybe QuestionPrefill)
    , tagUuids : EventField (List String)
    , referenceUuids : EventField (List String)
    , expertUuids : EventField (List String)
    , itemTemplateQuestionUuids : EventField (List String)
    , annotations : EventField (List Annotation)
    }


decoder : Decoder EditQuestionListEventData
decoder =
    D.succeed EditQuestionListEventData
        |> D.required "title" (EventField.decoder D.string)
        |> D.required "text" (EventField.decoder (D.nullable D.string))
        |> D.required "requiredPhaseUuid" (EventField.decoder (D.nullable D.string))
        |> D.optional "prefill" (EventField.decoder (D.nullable QuestionPrefill.decoder)) EventField.empty
        |> D.required "tagUuids" (EventField.decoder (D.list D.string))
        |> D.required "referenceUuids" (EventField.decoder (D.list D.string))
        |> D.required "expertUuids" (EventField.decoder (D.list D.string))
        |> D.required "itemTemplateQuestionUuids" (EventField.decoder (D.list D.string))
        |> D.required "annotations" (EventField.decoder (D.list Annotation.decoder))


encode : EditQuestionListEventData -> List ( String, E.Value )
encode data =
    [ ( "questionType", E.string "ListQuestion" )
    , ( "title", EventField.encode E.string data.title )
    , ( "text", EventField.encode (E.maybe E.string) data.text )
    , ( "requiredPhaseUuid", EventField.encode (E.maybe E.string) data.requiredPhaseUuid )
    , ( "prefill", EventField.encode (E.maybe QuestionPrefill.encode) data.prefill )
    , ( "tagUuids", EventField.encode (E.list E.string) data.tagUuids )
    , ( "referenceUuids", EventField.encode (E.list E.string) data.referenceUuids )
    , ( "expertUuids", EventField.encode (E.list E.string) data.expertUuids )
    , ( "itemTemplateQuestionUuids", EventField.encode (E.list E.string) data.itemTemplateQuestionUuids )
    , ( "annotations", EventField.encode (E.list Annotation.encode) data.annotations )
    ]


init : EditQuestionListEventData
init =
    { title = EventField.empty
    , text = EventField.empty
    , requiredPhaseUuid = EventField.empty
    , prefill = EventField.empty
    , tagUuids = EventField.empty
    , referenceUuids = EventField.empty
    , expertUuids = EventField.empty
    , itemTemplateQuestionUuids = EventField.empty
    , annotations = EventField.empty
    }


squash : EditQuestionListEventData -> EditQuestionListEventData -> EditQuestionListEventData
squash oldData newData =
    { title = EventField.squash oldData.title newData.title
    , text = EventField.squash oldData.text newData.text
    , requiredPhaseUuid = EventField.squash oldData.requiredPhaseUuid newData.requiredPhaseUuid
    , prefill = EventField.squash oldData.prefill newData.prefill
    , tagUuids = EventField.squash oldData.tagUuids newData.tagUuids
    , referenceUuids = EventField.squash oldData.referenceUuids newData.referenceUuids
    , expertUuids = EventField.squash oldData.expertUuids newData.expertUuids
    , itemTemplateQuestionUuids = EventField.squash oldData.itemTemplateQuestionUuids newData.itemTemplateQuestionUuids
    , annotations = EventField.squash oldData.annotations newData.annotations
    }
