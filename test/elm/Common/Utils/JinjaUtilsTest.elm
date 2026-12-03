module Common.Utils.JinjaUtilsTest exposing (suite)

import Common.Utils.JinjaUtils as JinjaUtils
import Expect
import Test exposing (Test, describe, test)


properties : String -> List String
properties =
    .properties << JinjaUtils.parseJinja


suite : Test
suite =
    describe "Common.Utils.JinjaUtils.parseJinja"
        [ test "reads a bare property" <|
            \_ -> Expect.equalLists [ "q" ] (properties "https://example.com/?q={{ q }}")
        , test "reads dotted properties and the variables and secrets in them" <|
            \_ ->
                JinjaUtils.parseJinja "{{ variables.type }}/{{ secrets.TOKEN }}"
                    |> Expect.equal
                        { properties = [ "variables.type", "secrets.TOKEN" ]
                        , variablesNested = [ "type" ]
                        , secretsNested = [ "TOKEN" ]
                        }
        , test "does not count a bare filter name as a property" <|
            \_ -> Expect.equalLists [ "rawQ" ] (properties "?q={{ rawQ | urlencode }}")
        , test "does not count chained filter names, with or without arguments" <|
            \_ ->
                properties "?q={{ rawQ | replace(\"https://orcid.org/\", \"\") | upper | urlencode }}"
                    |> Expect.equalLists [ "rawQ" ]
        , test "reads a property given to a filter as an argument" <|
            \_ ->
                properties "{{ q | default(variables.fallback) }}"
                    |> Expect.equalLists [ "q", "variables.fallback" ]
        , test "does not count a filter name with no space around the bar" <|
            \_ -> Expect.equalLists [ "q" ] (properties "{{q|lower}}")
        ]
