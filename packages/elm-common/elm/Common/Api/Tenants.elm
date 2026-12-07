module Common.Api.Tenants exposing
    ( getTenantSuggestions
    , getTenantUsage
    )

{-| What both clients ask of the tenants: suggestions for a parameter of a
developer operation, and a tenant's usage.
-}

import Common.Api.Context as Context exposing (Context)
import Common.Api.Models.Pagination as Pagination exposing (Pagination)
import Common.Api.Models.TenantSuggestion as TenantSuggestion exposing (TenantSuggestion)
import Common.Api.Models.Usage as Usage exposing (Usage)
import Common.Api.Request as Request exposing (ToMsg)
import Common.Data.PaginationQueryString as PaginationQueryString exposing (PaginationQueryString)
import Common.Data.UuidOrCurrent as UuidOrCurrent exposing (UuidOrCurrent)
import Json.Decode as D


getTenantSuggestions : Context ctx -> PaginationQueryString -> ToMsg (Pagination TenantSuggestion) msg -> Cmd msg
getTenantSuggestions appState pqs =
    let
        queryString =
            PaginationQueryString.toApiUrl pqs

        url =
            "/tenants/suggestions" ++ queryString

        wrapPagination items =
            let
                pagination =
                    Pagination.empty
            in
            { pagination | items = items }
    in
    Request.get (Context.toServerInfo appState) url (D.map wrapPagination (D.list TenantSuggestion.decoder))


getTenantUsage : Context ctx -> UuidOrCurrent -> ToMsg Usage msg -> Cmd msg
getTenantUsage appState tenantUuid =
    Request.get (Context.toServerInfo appState) ("/tenants/" ++ UuidOrCurrent.toString tenantUuid ++ "/usages") Usage.decoder
