module Dsw.Routes exposing
    ( Route(..)
    , isCreateRoute
    , isSameListingRoute
    , navigate
    , parse
    , routeIfAllowed
    , shared
    , tenantsCreate
    , tenantsDetail
    , tenantsIndex
    , tenantsIndexWithFilters
    , toUrl
    )

{-| The client's addresses: the pages it shares (`Common.Routes.Route`) and
its own, the tenants of the instance.

A shared page is at its route's own path, and links with `Common.Routes.toUrl`;
only this client's own pages and its shell need this module.

-}

import Browser.Navigation exposing (Key, pushUrl)
import Common.Data.Feature exposing (AppStateLike)
import Common.Data.PaginationQueryFilters as PaginationQueryFilters exposing (PaginationQueryFilters)
import Common.Data.PaginationQueryString as PaginationQueryString exposing (PaginationQueryString)
import Common.Routes as Routes
import Dsw.Pages.Tenants.Routes as TenantsRoutes
import Url exposing (Url)
import Url.Parser exposing (oneOf)
import Uuid exposing (Uuid)


type Route
    = Shared Routes.Route
    | Tenants TenantsRoutes.Route


tenantsIndex : Route
tenantsIndex =
    Tenants (TenantsRoutes.IndexRoute PaginationQueryString.empty Nothing Nothing)


tenantsIndexWithFilters : PaginationQueryFilters -> PaginationQueryString -> Route
tenantsIndexWithFilters filters pagination =
    Tenants
        (TenantsRoutes.IndexRoute pagination
            (PaginationQueryFilters.getValue TenantsRoutes.indexRouteEnabledFilterId filters)
            (PaginationQueryFilters.getValue TenantsRoutes.indexRouteStatesFilterId filters)
        )


tenantsCreate : Route
tenantsCreate =
    Tenants TenantsRoutes.CreateRoute


tenantsDetail : Uuid -> Route
tenantsDetail =
    Tenants << TenantsRoutes.DetailRoute


{-| The shared route a page of both clients is at, if it is one.
-}
shared : Route -> Maybe Routes.Route
shared route =
    case route of
        Shared sharedRoute ->
            Just sharedRoute

        Tenants _ ->
            Nothing



-- PARSING


{-| This client's own pages first, then the shared ones; what neither knows
is Not Found.
-}
parse : Routes.RoutingAppState a -> Url -> Route
parse appState url =
    case Url.Parser.parse (oneOf (TenantsRoutes.parsers Tenants)) url of
        Just route ->
            route

        Nothing ->
            Shared (Routes.parse appState url)



-- URLS


toUrl : Route -> String
toUrl route =
    case route of
        Shared sharedRoute ->
            Routes.toPath sharedRoute

        Tenants tenantsRoute ->
            "/" ++ String.join "/" (TenantsRoutes.toUrl tenantsRoute)


navigate : Key -> Route -> Cmd msg
navigate key =
    pushUrl key << toUrl



-- ROUTE HELPERS


isAllowed : AppStateLike a -> Route -> Bool
isAllowed appState route =
    case route of
        Shared sharedRoute ->
            Routes.isAllowed sharedRoute appState

        Tenants _ ->
            TenantsRoutes.isAllowed appState


routeIfAllowed : AppStateLike a -> Route -> Route
routeIfAllowed appState route =
    if isAllowed appState route then
        route

    else
        Shared Routes.NotAllowedRoute


{-| The pages whose one purpose is a form that creates something: they open on
their first field.
-}
isCreateRoute : Route -> Bool
isCreateRoute route =
    case route of
        Shared sharedRoute ->
            Routes.isCreateRoute sharedRoute

        Tenants TenantsRoutes.CreateRoute ->
            True

        Tenants _ ->
            False


{-| A change within the same listing — a filter, a page of results — keeps the
page and its focus.
-}
isSameListingRoute : Route -> Route -> Bool
isSameListingRoute a b =
    case ( a, b ) of
        ( Shared sharedA, Shared sharedB ) ->
            Routes.isSameListingRoute sharedA sharedB

        ( Tenants (TenantsRoutes.IndexRoute _ _ _), Tenants (TenantsRoutes.IndexRoute _ _ _) ) ->
            True

        _ ->
            False
