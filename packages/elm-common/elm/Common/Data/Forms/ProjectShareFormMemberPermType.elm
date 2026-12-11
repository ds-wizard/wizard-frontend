module Common.Data.Forms.ProjectShareFormMemberPermType exposing
    ( ProjectShareFormMemberPermType(..)
    , encode
    , formOptions
    , fromPerms
    , initFromPerms
    , toLabel
    , toPerms
    , toString
    , validation
    )

import Common.Api.Models.ProjectPerm as ProjectPerm
import Common.Data.AppState exposing (AppState)
import Common.Data.Context exposing (WithLocale)
import Common.Utils.Form.FormError exposing (FormError)
import Form.Error as Error exposing (ErrorValue(..))
import Form.Field as Field exposing (Field)
import Form.Validate as V exposing (Validation)
import Gettext exposing (gettext)
import Json.Encode as E


type ProjectShareFormMemberPermType
    = Viewer
    | Commenter
    | Editor
    | Owner


initFromPerms : List String -> Field
initFromPerms =
    Field.string << toString << fromPerms


{-| The role a list of permissions amounts to: the highest of them.
-}
fromPerms : List String -> ProjectShareFormMemberPermType
fromPerms perms =
    if List.member ProjectPerm.admin perms then
        Owner

    else if List.member ProjectPerm.edit perms then
        Editor

    else if List.member ProjectPerm.comment perms then
        Commenter

    else
        Viewer


toString : ProjectShareFormMemberPermType -> String
toString perms =
    case perms of
        Viewer ->
            "Viewer"

        Commenter ->
            "Commenter"

        Editor ->
            "Editor"

        Owner ->
            "Owner"


toLabel : WithLocale a -> ProjectShareFormMemberPermType -> String
toLabel appState perms =
    case perms of
        Viewer ->
            gettext "Viewer" appState.locale

        Commenter ->
            gettext "Commenter" appState.locale

        Editor ->
            gettext "Editor" appState.locale

        Owner ->
            gettext "Owner" appState.locale


formOptions : AppState -> List ( String, String )
formOptions appState =
    List.map (\perms -> ( toString perms, toLabel appState perms )) [ Viewer, Commenter, Editor, Owner ]


validation : Validation FormError ProjectShareFormMemberPermType
validation =
    V.string
        |> V.andThen
            (\formPerms ->
                case formPerms of
                    "Viewer" ->
                        V.succeed Viewer

                    "Commenter" ->
                        V.succeed Commenter

                    "Editor" ->
                        V.succeed Editor

                    "Owner" ->
                        V.succeed Owner

                    _ ->
                        V.fail <| Error.value InvalidString
            )


toPerms : ProjectShareFormMemberPermType -> List String
toPerms perms =
    case perms of
        Owner ->
            [ ProjectPerm.view, ProjectPerm.comment, ProjectPerm.edit, ProjectPerm.admin ]

        Editor ->
            [ ProjectPerm.view, ProjectPerm.comment, ProjectPerm.edit ]

        Commenter ->
            [ ProjectPerm.view, ProjectPerm.comment ]

        Viewer ->
            [ ProjectPerm.view ]


encode : ProjectShareFormMemberPermType -> E.Value
encode =
    E.list E.string << toPerms
