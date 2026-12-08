module Common.Api.Models.ProjectDetail.ProjectEvent.ClearReplyData exposing
    ( ClearReplyData
    , decoder
    , encode
    )

import Common.Api.Models.ProjectDetail.Provenance as Provenance exposing (Provenance)
import Common.Api.Models.UserSuggestion as UserSuggestion exposing (UserSuggestion)
import Json.Decode as D exposing (Decoder)
import Json.Decode.Extra as D
import Json.Decode.Pipeline as D
import Json.Encode as E
import Maybe.Extra as Maybe
import Time
import Uuid exposing (Uuid)


type alias ClearReplyData =
    { uuid : Uuid
    , path : String
    , createdAt : Time.Posix
    , createdBy : Maybe UserSuggestion
    , provenance : Maybe Provenance
    }


encode : ClearReplyData -> E.Value
encode data =
    E.object
        ([ ( "type", E.string "ClearReplyEvent" )
         , ( "uuid", Uuid.encode data.uuid )
         , ( "path", E.string data.path )
         ]
            ++ encodeProvenance data.provenance
        )


decoder : Decoder ClearReplyData
decoder =
    D.succeed ClearReplyData
        |> D.required "uuid" Uuid.decoder
        |> D.required "path" D.string
        |> D.required "createdAt" D.datetime
        |> D.required "createdBy" (D.maybe UserSuggestion.decoder)
        |> D.optional "provenance" (D.maybe Provenance.decoder) Nothing


encodeProvenance : Maybe Provenance -> List ( String, E.Value )
encodeProvenance =
    Maybe.unwrap [] (\provenance -> [ ( "provenance", Provenance.encode provenance ) ])
