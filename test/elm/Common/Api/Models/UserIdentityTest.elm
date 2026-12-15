module Common.Api.Models.UserIdentityTest exposing (suite)

import Common.Api.Models.UserIdentity as UserIdentity exposing (UserIdentity)
import Expect
import Test exposing (Test, describe, test)
import Time
import Uuid


identity : String -> String -> String -> UserIdentity
identity providerUuid providerName externalId =
    { uuid = Uuid.nil
    , externalId = externalId
    , externalLabel = Nothing
    , providerUuid = Uuid.fromUuidString providerUuid
    , providerName = providerName
    , providerStyle = { background = Nothing, color = Nothing, icon = Nothing }
    , createdAt = Time.millisToPosix 0
    }


shibboleth : String
shibboleth =
    "4c1d2f6e-0a3b-4e5f-8a9b-1c2d3e4f5a6b"


orcid : String
orcid =
    "7e8f9a0b-1c2d-4e3f-9a4b-5c6d7e8f9a0b"


names : List UserIdentity -> List String
names =
    List.map .name << UserIdentity.providers


suite : Test
suite =
    describe "UserIdentity.providers"
        [ test "a provider with several identities is listed once" <|
            \_ ->
                names [ identity shibboleth "Shibboleth" "alice@uni.org", identity shibboleth "Shibboleth" "alice@other.org" ]
                    |> Expect.equal [ "Shibboleth" ]
        , test "the same identity twice is listed once" <|
            \_ ->
                names [ identity shibboleth "Shibboleth" "alice@uni.org", identity shibboleth "Shibboleth" "alice@uni.org" ]
                    |> Expect.equal [ "Shibboleth" ]
        , test "distinct providers are all listed, by name" <|
            \_ ->
                names
                    [ identity shibboleth "Shibboleth" "alice@uni.org"
                    , identity orcid "ORCID" "0000-0001"
                    , identity shibboleth "Shibboleth" "alice@other.org"
                    ]
                    |> Expect.equal [ "ORCID", "Shibboleth" ]
        , test "distinct providers of the same name are both listed" <|
            \_ ->
                names [ identity shibboleth "Shibboleth" "a", identity orcid "Shibboleth" "b" ]
                    |> Expect.equal [ "Shibboleth", "Shibboleth" ]
        , test "no identities, no providers" <|
            \_ ->
                names [] |> Expect.equal []
        ]
