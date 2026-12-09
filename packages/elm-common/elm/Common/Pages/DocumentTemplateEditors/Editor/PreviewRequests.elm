module Common.Pages.DocumentTemplateEditors.Editor.PreviewRequests exposing
    ( PreviewRequests
    , init
    , isCurrent
    , saveDone
    , startRequest
    , startSave
    )

{-| The order of the preview's requests and of the saves of what it is made
from, which may answer in any order.

The preview is a document the server makes of the settings it has, so only the
answer to the latest request is shown, and no request is sent while a save is
on its way: it could reach the server before the save and come back with the
document of the settings being replaced. The latest save to come back asks
for the preview instead.

-}


type PreviewRequests
    = PreviewRequests
        { request : Int
        , save : Int
        , saving : Bool
        }


init : PreviewRequests
init =
    PreviewRequests { request = 0, save = 0, saving = False }


{-| A save of the settings begins. What was asked for before it is now of the
settings being replaced, so its answer is not current any more.
-}
startSave : PreviewRequests -> ( PreviewRequests, Int )
startSave (PreviewRequests r) =
    ( PreviewRequests { r | request = r.request + 1, save = r.save + 1, saving = True }, r.save + 1 )


{-| A save came back. True when it is the latest, the one whose settings the
server now has: it alone asks for the preview, or says the save failed.
-}
saveDone : Int -> PreviewRequests -> ( PreviewRequests, Bool )
saveDone save (PreviewRequests r) =
    if save == r.save then
        ( PreviewRequests { r | saving = False }, True )

    else
        ( PreviewRequests r, False )


{-| The preview asked for: the number of its request, or Nothing while a save
is on its way, as the save asks for it once it is done.
-}
startRequest : PreviewRequests -> ( PreviewRequests, Maybe Int )
startRequest (PreviewRequests r) =
    if r.saving then
        ( PreviewRequests r, Nothing )

    else
        ( PreviewRequests { r | request = r.request + 1 }, Just (r.request + 1) )


{-| Whether an answer, or a poll, is for the latest request.
-}
isCurrent : Int -> PreviewRequests -> Bool
isCurrent request (PreviewRequests r) =
    not r.saving && request == r.request
