module Common.Api.Models.ProjectDetail.Provenance exposing
    ( PrefillProvenanceData
    , Provenance(..)
    , decoder
    , encode
    , prefillData
    )

import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D
import Json.Encode as E
import Uuid exposing (Uuid)


{-| Where a reply or an event came from, when it was not typed by a user.
-}
type Provenance
    = PrefillProvenance PrefillProvenanceData


type alias PrefillProvenanceData =
    { sourcePath : String
    , integrationUuid : Uuid
    }


decoder : Decoder Provenance
decoder =
    D.field "type" D.string
        |> D.andThen decoderByType


decoderByType : String -> Decoder Provenance
decoderByType provenanceType =
    case provenanceType of
        "PrefillProvenanceType" ->
            D.succeed PrefillProvenanceData
                |> D.required "sourcePath" D.string
                |> D.required "integrationUuid" Uuid.decoder
                |> D.map PrefillProvenance

        _ ->
            D.fail ("Unknown provenance type: " ++ provenanceType)


encode : Provenance -> E.Value
encode provenance =
    case provenance of
        PrefillProvenance data ->
            E.object
                [ ( "type", E.string "PrefillProvenanceType" )
                , ( "sourcePath", E.string data.sourcePath )
                , ( "integrationUuid", Uuid.encode data.integrationUuid )
                ]


prefillData : Provenance -> Maybe PrefillProvenanceData
prefillData provenance =
    case provenance of
        PrefillProvenance data ->
            Just data
