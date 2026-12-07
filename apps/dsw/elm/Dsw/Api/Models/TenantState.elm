module Dsw.Api.Models.TenantState exposing
    ( TenantState(..)
    , decoder
    )

{-| Where a tenant is in being made ready for use.
-}

import Json.Decode as D exposing (Decoder)
import Maybe.Extra as Maybe


type TenantState
    = NotSeeded
    | PendingHousekeeping
    | HousekeepingInProgress
    | ReadyForUse


decoder : Decoder TenantState
decoder =
    D.string
        |> D.andThen
            (\state ->
                fromString state
                    |> Maybe.unwrap (D.fail ("Invalid tenant state " ++ state)) D.succeed
            )


fromString : String -> Maybe TenantState
fromString state =
    case state of
        "NotSeededTenantState" ->
            Just NotSeeded

        "PendingHousekeepingTenantState" ->
            Just PendingHousekeeping

        "HousekeepingInProgressTenantState" ->
            Just HousekeepingInProgress

        "ReadyForUseTenantState" ->
            Just ReadyForUse

        _ ->
            Nothing
