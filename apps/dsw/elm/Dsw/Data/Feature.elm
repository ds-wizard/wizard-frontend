module Dsw.Data.Feature exposing (tenants)

{-| What the user may do on the pages only this client has, next to the shared
`Common.Data.Feature`.
-}

import Common.Api.Models.BootstrapConfig.UserConfig as UserConfig
import Common.Data.Feature exposing (AppStateLike)
import Common.Data.WizardRolePermission as WizardRolePermission
import Maybe.Extra as Maybe


{-| Managing the tenants of the instance.
-}
tenants : AppStateLike a -> Bool
tenants appState =
    Maybe.unwrap False (UserConfig.hasPerm WizardRolePermission.tenantsManage) appState.config.user
