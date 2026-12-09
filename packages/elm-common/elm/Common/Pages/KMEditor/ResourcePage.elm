module Common.Pages.KMEditor.ResourcePage exposing
    ( Model
    , Msg
    , init
    , initialModel
    , update
    , view
    )

{-| One resource page of a knowledge model editor, as a page of its own.

What the editor's preview links to: the page as the editor has it now, with the
changes not yet published, which the knowledge model's own resource page cannot
show — the editor has no package of its own until it is published.

-}

import ActionResult exposing (ActionResult)
import Common.Api.ApiError exposing (ApiError)
import Common.Api.KnowledgeModelEditors as KnowledgeModelEditorsApi
import Common.Api.Models.KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModelEditorDetail exposing (KnowledgeModelEditorDetail)
import Common.Components.Page as Page
import Common.Data.AppState exposing (AppState)
import Common.Data.NotFound as NotFound
import Common.Data.UpdateConfig as UpdateConfig exposing (UpdateConfig)
import Common.Pages.KMEditor.Editor.EditorContext as EditorContext
import Common.Pages.KnowledgeModels.ResourcePage as KnowledgeModelsResourcePage
import Common.Utils.RequestHelpers as RequestHelpers
import Gettext exposing (gettext)
import Html exposing (Html)
import Uuid exposing (Uuid)


type alias Model =
    { knowledgeModel : ActionResult KnowledgeModel
    , resourcePageUuid : String
    }


initialModel : String -> Model
initialModel resourcePageUuid =
    { knowledgeModel = ActionResult.Loading
    , resourcePageUuid = resourcePageUuid
    }


init : AppState -> Uuid -> String -> ( Model, Cmd Msg )
init appState kmEditorUuid resourcePageUuid =
    ( initialModel resourcePageUuid
    , KnowledgeModelEditorsApi.getKnowledgeModelEditor appState kmEditorUuid GotEditor
    )


type Msg
    = GotEditor (Result ApiError KnowledgeModelEditorDetail)


update : UpdateConfig Msg msg -> AppState -> Msg -> Model -> ( Model, Cmd msg )
update cfg appState msg model =
    case msg of
        GotEditor result ->
            RequestHelpers.applyResultOrNotFound
                { setResult = \value m -> { m | knowledgeModel = ActionResult.map editorKnowledgeModel value }
                , defaultError = gettext "Unable to get resource page." appState.locale
                , notFoundCmd = UpdateConfig.notFound cfg (NotFound.knowledgeModelEditor appState)
                , notAllowedCmd = UpdateConfig.notAllowed cfg
                , model = model
                , result = result
                , logoutMsg = cfg.logoutMsg
                , locale = appState.locale
                }


{-| The knowledge model the editor shows: its events applied on top of what it
was saved as, and what they delete left out — the same the editor's Preview tab
is drawn from.
-}
editorKnowledgeModel : KnowledgeModelEditorDetail -> KnowledgeModel
editorKnowledgeModel kmEditor =
    EditorContext.getFilteredKM (EditorContext.init kmEditor Nothing)


view : AppState -> Model -> Html Msg
view appState model =
    Page.actionResult appState (KnowledgeModelsResourcePage.viewResourcePage appState model.resourcePageUuid) model.knowledgeModel
