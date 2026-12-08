module Common.Api.Models.ProjectPrefill exposing
    ( Change
    , ChangeKind(..)
    , Freshness
    , Item
    , ProjectPrefill
    , Request(..)
    , decoder
    , encodeRequest
    , getSourcePath
    )

import Common.Api.Models.ProjectDetail.Reply.ReplyValue as ReplyValue exposing (ReplyValue)
import Common.Api.ServerError as ServerError
import Json.Decode as D exposing (Decoder)
import Json.Decode.Pipeline as D
import Json.Encode as E
import Json.Value as JsonValue exposing (JsonValue)


{-| What prefilling from a source question would change, computed by the server and saved by nothing yet.
-}
type alias ProjectPrefill =
    { changes : List Change
    , freshness : List Freshness
    }


type alias Change =
    { path : String
    , kind : ChangeKind
    , current : Maybe ReplyValue
    , value : Maybe ReplyValue
    , group : Maybe String
    , warnings : List ServerError.Message
    }


type ChangeKind
    = FillChange
    | OverwriteChange
    | AddItemChange
    | LockedChange
    | ClearReferenceChange
    | WarningChange


type alias Freshness =
    { path : String
    , current : Maybe ReplyValue
    }


type alias Item =
    { value : String
    , raw : JsonValue
    }


type Request
    = SingleRequest { sourcePath : String, item : Item }
    | ClearRequest { sourcePath : String }


getSourcePath : Request -> String
getSourcePath request =
    case request of
        SingleRequest data ->
            data.sourcePath

        ClearRequest data ->
            data.sourcePath


encodeRequest : Request -> E.Value
encodeRequest request =
    case request of
        SingleRequest data ->
            E.object
                [ ( "mode", E.string "SinglePrefillMode" )
                , ( "sourcePath", E.string data.sourcePath )
                , ( "item"
                  , E.object
                        [ ( "value", E.string data.item.value )
                        , ( "raw", JsonValue.encode data.item.raw )
                        ]
                  )
                ]

        ClearRequest data ->
            E.object
                [ ( "mode", E.string "ClearPrefillMode" )
                , ( "sourcePath", E.string data.sourcePath )
                ]


decoder : Decoder ProjectPrefill
decoder =
    D.succeed ProjectPrefill
        |> D.required "changes" (D.list changeDecoder)
        |> D.required "freshness" (D.list freshnessDecoder)


changeDecoder : Decoder Change
changeDecoder =
    D.succeed Change
        |> D.required "path" D.string
        |> D.required "kind" changeKindDecoder
        |> D.optional "current" (D.nullable ReplyValue.decoder) Nothing
        |> D.optional "value" (D.nullable ReplyValue.decoder) Nothing
        |> D.optional "group" (D.nullable D.string) Nothing
        |> D.optional "warnings" (D.list ServerError.messageDecoder) []


changeKindDecoder : Decoder ChangeKind
changeKindDecoder =
    D.string
        |> D.andThen
            (\kind ->
                case kind of
                    "FillPrefillChangeKind" ->
                        D.succeed FillChange

                    "OverwritePrefillChangeKind" ->
                        D.succeed OverwriteChange

                    "AddItemPrefillChangeKind" ->
                        D.succeed AddItemChange

                    "LockedPrefillChangeKind" ->
                        D.succeed LockedChange

                    "ClearReferencePrefillChangeKind" ->
                        D.succeed ClearReferenceChange

                    "WarningPrefillChangeKind" ->
                        D.succeed WarningChange

                    _ ->
                        D.fail ("Unknown prefill change kind: " ++ kind)
            )


freshnessDecoder : Decoder Freshness
freshnessDecoder =
    D.succeed Freshness
        |> D.required "path" D.string
        |> D.optional "current" (D.nullable ReplyValue.decoder) Nothing
