module Ui.FilterMenuTest exposing (suite)

import Expect
import Html exposing (Html)
import Html.Attributes as Attr
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector exposing (attribute, class, tag, text)
import Ui.FilterMenu as FilterMenu
import Ui.Menu as Menu


filter : Maybe String -> Int -> Html ()
filter value more =
    FilterMenu.toHtml
        { id = "filter"
        , name = "Knowledge Models"
        , value = value
        , more = more
        , active = value /= Nothing
        , items = []
        , menu = Menu.init
        , toMsg = always ()
        }


trigger : Html () -> Query.Single ()
trigger html =
    Query.fromHtml html
        |> Query.find [ tag "button", class "ui-filter-menu__trigger" ]


suite : Test
suite =
    describe "Ui.FilterMenu"
        [ test "the count of the values the button does not name is apart from the value, so its ellipsis cannot hide it" <|
            \_ ->
                filter (Just "Common DSW Knowledge Model") 2
                    |> trigger
                    |> Query.find [ class "ui-filter-menu__more" ]
                    |> Query.has [ text "+2" ]
        , test "the value keeps its own element" <|
            \_ ->
                filter (Just "Common DSW Knowledge Model") 2
                    |> trigger
                    |> Query.find [ class "ui-filter-menu__value" ]
                    |> Query.has [ text "Common DSW Knowledge Model" ]
        , test "the accessible name has the name, the value and the count" <|
            \_ ->
                filter (Just "Common DSW Knowledge Model") 2
                    |> trigger
                    |> Query.has [ attribute (Attr.attribute "aria-label" "Knowledge Models: Common DSW Knowledge Model +2") ]
        , test "no count when the button names every value" <|
            \_ ->
                filter (Just "Common DSW Knowledge Model") 0
                    |> trigger
                    |> Query.findAll [ class "ui-filter-menu__more" ]
                    |> Query.count (Expect.equal 0)
        , test "no count without a value" <|
            \_ ->
                filter Nothing 0
                    |> trigger
                    |> Query.findAll [ class "ui-filter-menu__more" ]
                    |> Query.count (Expect.equal 0)
        ]
