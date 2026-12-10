module Common.Components.UpdateAvailableBadge exposing (documentTemplate, knowledgeModel)

{-| "update available", when the registry has a newer version of a knowledge
model or a document template: a link to its import for those who can import, a
plain badge otherwise. The same in the listings and on the dashboard.

The caller says how the import's route becomes a URL, as a thing may be shown
outside its own workspace.

-}

import Common.Data.Feature as Feature exposing (AppStateLike)
import Common.Routes as Routes
import Gettext exposing (Locale, gettext)
import String.Format as String
import Ui.Badge as Badge exposing (Badge)
import Version exposing (Version)


type alias Outdatable a =
    { a | id : String, version : Version, remoteLatestVersion : Maybe Version }


knowledgeModel : AppStateLike { b | locale : Locale } -> (Routes.Route -> String) -> Outdatable a -> Maybe (Badge msg)
knowledgeModel appState toUrl =
    badge appState (Feature.knowledgeModelsImport appState) (toUrl << Routes.knowledgeModelsImport << Just)


documentTemplate : AppStateLike { b | locale : Locale } -> (Routes.Route -> String) -> Outdatable a -> Maybe (Badge msg)
documentTemplate appState toUrl =
    badge appState (Feature.documentTemplatesImport appState) (toUrl << Routes.documentTemplatesImport << Just)


badge : { b | locale : Locale } -> Bool -> (String -> String) -> Outdatable a -> Maybe (Badge msg)
badge appState canImport importUrl item =
    case item.remoteLatestVersion of
        Just remoteLatestVersion ->
            if Version.greaterThan item.version remoteLatestVersion then
                let
                    withImport =
                        if canImport then
                            Badge.withUrl (importUrl (item.id ++ ":" ++ Version.toString remoteLatestVersion))

                        else
                            identity
                in
                Badge.warning (gettext "update available" appState.locale)
                    |> Badge.withDescription (String.format (gettext "There is a newer version (%s) available." appState.locale) [ Version.toString remoteLatestVersion ])
                    |> Badge.withTestId "listing-item_badge_update-available"
                    |> withImport
                    |> Just

            else
                Nothing

        Nothing ->
            Nothing
