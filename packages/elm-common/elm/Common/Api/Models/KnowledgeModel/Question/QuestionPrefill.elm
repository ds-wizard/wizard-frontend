module Common.Api.Models.KnowledgeModel.Question.QuestionPrefill exposing
    ( QuestionPrefill
    , decoder
    , encode
    )

import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D
import Json.Encode as E


{-| A question filled from the item picked in another (source) question, by a Jinja template over `item`.
-}
type alias QuestionPrefill =
    { sourceQuestionUuid : String
    , template : String
    , integrationOnly : Bool
    }


decoder : Decoder QuestionPrefill
decoder =
    D.succeed QuestionPrefill
        |> D.required "sourceQuestionUuid" D.string
        |> D.required "template" D.string
        |> D.required "integrationOnly" D.bool


encode : QuestionPrefill -> E.Value
encode prefill =
    E.object
        [ ( "sourceQuestionUuid", E.string prefill.sourceQuestionUuid )
        , ( "template", E.string prefill.template )
        , ( "integrationOnly", E.bool prefill.integrationOnly )
        ]
