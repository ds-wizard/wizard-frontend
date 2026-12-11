module Common.Pages.Public.Routes exposing
    ( Route(..)
    , SignupInvitation
    , parsers
    , toUrl
    )

import Common.Api.Models.BootstrapConfig exposing (BootstrapConfig)
import Url exposing (percentEncode)
import Url.Parser exposing ((</>), (<?>), Parser, map, s, string, top)
import Url.Parser.Query as Query
import Uuid exposing (Uuid)


type Route
    = ForgottenPasswordRoute
    | ForgottenPasswordConfirmationRoute String String
    | LoginRoute (Maybe String)
    | LogoutSuccessful
    | OpenIdCallback String (Maybe String) (Maybe String) (Maybe String) (Maybe String)
    | ProjectInvitationRoute String
    | SignupRoute (Maybe SignupInvitation)
    | SignupConfirmationRoute String String


{-| A sign-up through an invitation link: the invitation the new account
takes up, and the project it leads to once the account is ready.
-}
type alias SignupInvitation =
    { hash : String
    , projectUuid : Uuid
    }


parsers : { b | config : BootstrapConfig } -> (Route -> a) -> List (Parser (a -> c) c)
parsers appState wrapRoute =
    let
        signUpRoutes =
            if appState.config.authentication.registrationEnabled then
                [ map (signup wrapRoute) (s "signup" <?> Query.string "projectInvitation" <?> Query.string "project")
                , map (signupConfirmation wrapRoute) (s "signup" </> string </> string)
                ]

            else
                []
    in
    [ map (openIdCallback wrapRoute) (s "open-id" </> string </> s "callback" <?> Query.string "error" <?> Query.string "code" <?> Query.string "session_state" <?> Query.string "state")
    , map (wrapRoute ForgottenPasswordRoute) (s "forgotten-password")
    , map (forgottenPasswordConfirmation wrapRoute) (s "forgotten-password" </> string </> string)
    , map (wrapRoute << LoginRoute) (top <?> Query.string "originalUrl")
    , map (wrapRoute LogoutSuccessful) (s "logout-successful")
    , map (wrapRoute << ProjectInvitationRoute) (s "project-invitations" </> string)
    ]
        ++ signUpRoutes


openIdCallback : (Route -> a) -> String -> Maybe String -> Maybe String -> Maybe String -> Maybe String -> a
openIdCallback wrapRoute id error code sessionState state =
    OpenIdCallback id error code sessionState state |> wrapRoute


{-| A sign-up is through an invitation only with both its parts; anything less
is the plain sign-up.
-}
signup : (Route -> a) -> Maybe String -> Maybe String -> a
signup wrapRoute mbHash mbProject =
    let
        toInvitation hash projectUuid =
            { hash = hash, projectUuid = projectUuid }
    in
    wrapRoute (SignupRoute (Maybe.map2 toInvitation mbHash (Maybe.andThen Uuid.fromString mbProject)))


signupConfirmation : (Route -> a) -> String -> String -> a
signupConfirmation wrapRoute userId hash =
    SignupConfirmationRoute userId hash |> wrapRoute


forgottenPasswordConfirmation : (Route -> a) -> String -> String -> a
forgottenPasswordConfirmation wrapRoute userId hash =
    ForgottenPasswordConfirmationRoute userId hash |> wrapRoute


toUrl : Route -> List String
toUrl route =
    case route of
        OpenIdCallback id error code sessionState state ->
            [ "open-id"
            , id
            , "callback"
            , "?error=" ++ Maybe.withDefault "" error ++ "&code=" ++ Maybe.withDefault "" code ++ "&session_state=" ++ Maybe.withDefault "" sessionState ++ "&state=" ++ Maybe.withDefault "" state
            ]

        ForgottenPasswordRoute ->
            [ "forgotten-password" ]

        ForgottenPasswordConfirmationRoute userId hash ->
            [ "forgotten-password", userId, hash ]

        LoginRoute mbOriginalUrl ->
            case mbOriginalUrl of
                Just originalUrl ->
                    [ "/?originalUrl=" ++ percentEncode originalUrl ]

                Nothing ->
                    []

        LogoutSuccessful ->
            [ "logout-successful" ]

        ProjectInvitationRoute hash ->
            [ "project-invitations", hash ]

        SignupRoute mbInvitation ->
            case mbInvitation of
                Just invitation ->
                    [ "signup?projectInvitation=" ++ percentEncode invitation.hash ++ "&project=" ++ Uuid.toString invitation.projectUuid ]

                Nothing ->
                    [ "signup" ]

        SignupConfirmationRoute userId hash ->
            [ "signup", userId, hash ]
