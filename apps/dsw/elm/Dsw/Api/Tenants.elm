module Dsw.Api.Tenants exposing
    ( getTenant
    , getTenants
    , postTenant
    , putTenant
    , putTenantLimits
    )

{-| The tenants of the instance, as this client manages them: the list, one
tenant, creating and changing one, and its limits.
-}

import Common.Api.Context as Context exposing (Context)
import Common.Api.Models.Pagination as Pagination exposing (Pagination)
import Common.Api.Request as Request exposing (ToMsg)
import Common.Data.PaginationQueryFilters as PaginationQueryFilters exposing (PaginationQueryFilters)
import Common.Data.PaginationQueryString as PaginationQueryString exposing (PaginationQueryString)
import Dsw.Api.Models.Tenant as Tenant exposing (Tenant)
import Dsw.Api.Models.TenantDetail as TenantDetail exposing (TenantDetail)
import Json.Encode as E
import Uuid exposing (Uuid)


getTenants : Context ctx -> PaginationQueryFilters -> PaginationQueryString -> ToMsg (Pagination Tenant) msg -> Cmd msg
getTenants appState filters qs =
    let
        extraParams =
            PaginationQueryString.filterParams
                [ ( "enabled", PaginationQueryFilters.getValue "enabled" filters )
                , ( "states", PaginationQueryFilters.getValue "states" filters )
                ]

        queryString =
            PaginationQueryString.toApiUrlWith extraParams qs

        url =
            "/tenants" ++ queryString
    in
    Request.get (Context.toServerInfo appState) url (Pagination.decoder "tenants" Tenant.decoder)


getTenant : Context ctx -> Uuid -> ToMsg TenantDetail msg -> Cmd msg
getTenant appState uuid =
    Request.get (Context.toServerInfo appState) ("/tenants/" ++ Uuid.toString uuid) TenantDetail.decoder


postTenant : Context ctx -> E.Value -> ToMsg () msg -> Cmd msg
postTenant appState body =
    Request.postWhatever (Context.toServerInfo appState) "/tenants" body


putTenant : Context ctx -> Uuid -> E.Value -> ToMsg () msg -> Cmd msg
putTenant appState uuid body =
    Request.putWhatever (Context.toServerInfo appState) ("/tenants/" ++ Uuid.toString uuid) body


putTenantLimits : Context ctx -> Uuid -> E.Value -> ToMsg () msg -> Cmd msg
putTenantLimits appState tenantUuid body =
    Request.putWhatever (Context.toServerInfo appState) ("/tenants/" ++ Uuid.toString tenantUuid ++ "/limits") body
