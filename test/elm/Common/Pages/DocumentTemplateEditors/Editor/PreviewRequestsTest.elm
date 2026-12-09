module Common.Pages.DocumentTemplateEditors.Editor.PreviewRequestsTest exposing (suite)

import Common.Pages.DocumentTemplateEditors.Editor.PreviewRequests as PreviewRequests exposing (PreviewRequests)
import Expect
import Test exposing (Test, describe, test)


request : PreviewRequests -> ( PreviewRequests, Maybe Int )
request =
    PreviewRequests.startRequest


suite : Test
suite =
    describe "Common.Pages.DocumentTemplateEditors.Editor.PreviewRequests"
        [ test "the answer to the latest request is current" <|
            \_ ->
                let
                    ( requests, mbRequest ) =
                        request PreviewRequests.init
                in
                Expect.equal (Maybe.map (\r -> PreviewRequests.isCurrent r requests) mbRequest) (Just True)
        , test "a reload makes the answer to the earlier request stale, whenever it comes" <|
            \_ ->
                let
                    ( first, mbFirst ) =
                        request PreviewRequests.init

                    ( second, mbSecond ) =
                        request first
                in
                Expect.equal
                    ( Maybe.map (\r -> PreviewRequests.isCurrent r second) mbFirst
                    , Maybe.map (\r -> PreviewRequests.isCurrent r second) mbSecond
                    )
                    ( Just False, Just True )
        , test "a save makes the answer to a request sent before it stale" <|
            \_ ->
                let
                    ( requested, mbRequest ) =
                        request PreviewRequests.init

                    ( saving, save ) =
                        PreviewRequests.startSave requested

                    ( saved, _ ) =
                        PreviewRequests.saveDone save saving
                in
                Expect.equal (PreviewRequests.isCurrent (Maybe.withDefault -1 mbRequest) saved) False
        , test "nothing is sent while a save is on its way, and the save asks once done" <|
            \_ ->
                let
                    ( saving, save ) =
                        PreviewRequests.startSave PreviewRequests.init

                    ( reloaded, mbReload ) =
                        request saving

                    ( saved, latest ) =
                        PreviewRequests.saveDone save reloaded

                    ( _, mbAfter ) =
                        request saved
                in
                Expect.equal ( mbReload, latest, mbAfter /= Nothing ) ( Nothing, True, True )
        , test "only the latest of two saves asks for the preview, in either order" <|
            \_ ->
                let
                    ( savingA, saveA ) =
                        PreviewRequests.startSave PreviewRequests.init

                    ( savingB, saveB ) =
                        PreviewRequests.startSave savingA

                    ( afterB, bLatest ) =
                        PreviewRequests.saveDone saveB savingB

                    ( _, aLatestAfterB ) =
                        PreviewRequests.saveDone saveA afterB

                    ( afterA, aLatest ) =
                        PreviewRequests.saveDone saveA savingB

                    ( _, mbWhileB ) =
                        request afterA
                in
                Expect.equal ( ( bLatest, aLatestAfterB ), ( aLatest, mbWhileB ) ) ( ( True, False ), ( False, Nothing ) )
        ]
