module Common.Api.Models.WebSockets.SetProjectDataTest exposing (setProjectDataTests)

import Common.Api.Models.ProjectCommon as ProjectCommon exposing (ProjectCommon)
import Common.Api.Models.WebSockets.ProjectMessage.SetProjectData exposing (SetProjectData)
import Common.Api.Models.WebSockets.ServerProjectMessage as ServerProjectMessage exposing (ServerProjectMessage)
import Common.Api.Models.WebSockets.WebSocketServerAction as WebSocketServerAction exposing (WebSocketServerAction)
import Expect
import Json.Decode as D
import Test exposing (Test, describe, test)
import Uuid


decode : String -> Result D.Error (WebSocketServerAction ServerProjectMessage)
decode =
    D.decodeString (WebSocketServerAction.decoder ServerProjectMessage.decoder)


setProject : String -> Maybe SetProjectData
setProject json =
    case decode json of
        Ok (WebSocketServerAction.Success (ServerProjectMessage.SetProject data)) ->
            Just data

        _ ->
            Nothing


message : { documentTemplate : String, format : String } -> String
message { documentTemplate, format } =
    """
    {"type":"Success_ServerAction","data":{"type":"SetProject_ServerProjectMessage","data":{
      "name":"Renamed project",
      "description":null,
      "projectTags":[],
      "isTemplate":false,
      "visibility":"PrivateProjectVisibility",
      "sharing":"RestrictedProjectSharing",
      "documentTemplateUuid":"""
        ++ (if documentTemplate == "null" then
                "null"

            else
                "\"5f7a6e1a-1ce3-4b8a-9c3b-2d6c1a0b9e41\""
           )
        ++ """,
      "documentTemplate":"""
        ++ documentTemplate
        ++ """,
      "formatUuid":"""
        ++ (if format == "null" then
                "null"

            else
                "\"d3e98eb6-344d-481f-8e37-6a67b6cd1ad2\""
           )
        ++ """,
      "format":"""
        ++ format
        ++ """,
      "documentTemplateLanguage":null,
      "permissions":[],
      "labels":{},
      "unresolvedCommentCounts":{},
      "resolvedCommentCounts":{}
    }}}
    """


{-| `DocumentTemplateDTO` as the backend sends it in the message: with `phase`,
without `locales`.
-}
backendDocumentTemplate : String
backendDocumentTemplate =
    """
    {
      "uuid":"5f7a6e1a-1ce3-4b8a-9c3b-2d6c1a0b9e41",
      "name":"Science Europe DMP Template",
      "id":"myorg:science-europe:1.0.0",
      "version":"1.0.0",
      "phase":"ReleasedDocumentTemplatePhase",
      "description":"Exports a DMP in the Science Europe format.",
      "language":"en",
      "formats":[{"uuid":"d3e98eb6-344d-481f-8e37-6a67b6cd1ad2","name":"PDF","icon":"far fa-file-pdf","isPdf":true}]
    }
    """


backendFormat : String
backendFormat =
    """{"uuid":"d3e98eb6-344d-481f-8e37-6a67b6cd1ad2","name":"PDF","icon":"far fa-file-pdf","isPdf":true}"""


setProjectDataTests : Test
setProjectDataTests =
    describe "SetProject_ServerProjectMessage"
        [ test "is read when the project has a document template" <|
            \_ ->
                message { documentTemplate = backendDocumentTemplate, format = backendFormat }
                    |> setProject
                    |> Maybe.map (\data -> ( data.name, Maybe.map Uuid.toString data.formatUuid ))
                    |> Expect.equal (Just ( "Renamed project", Just "d3e98eb6-344d-481f-8e37-6a67b6cd1ad2" ))
        , test "is read when the project has no document template" <|
            \_ ->
                message { documentTemplate = "null", format = "null" }
                    |> setProject
                    |> Maybe.map (\data -> ( data.name, data.documentTemplateUuid, data.formatUuid ))
                    |> Expect.equal (Just ( "Renamed project", Nothing, Nothing ))
        , test "gives the project its new name" <|
            \_ ->
                message { documentTemplate = backendDocumentTemplate, format = backendFormat }
                    |> setProject
                    |> Maybe.map (\data -> (ProjectCommon.updateWithQuestionnaireData data oldProject).name)
                    |> Expect.equal (Just "Renamed project")
        ]


oldProject : ProjectCommon
oldProject =
    let
        dummy =
            ProjectCommon.dummy
    in
    { dummy | name = "Old name" }
