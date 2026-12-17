module Common.Pages.KMEditor.Editor.QuestionOptions exposing (chapterQuestionOptions)

{-| The questions a field can point at, as the groups of a select: what the
List Question of an item select, the Source question of a prefill and the
Target Question of a cross reference choose from.
-}

import Common.Api.Models.KnowledgeModel as KnowledgeModel
import Common.Api.Models.KnowledgeModel.Question as Question exposing (Question)
import Common.Pages.KMEditor.Editor.EditorContext as EditorContext exposing (EditorContext)
import Dict exposing (Dict)
import Gettext exposing (gettext)
import List.Extra as List
import Maybe.Extra as Maybe
import String.Format as String


{-| Every question that passes the test, under the chapter it belongs to, in
the order the questionnaire asks them.

The chapters are numbered as the questionnaire numbers them, and keep their
number when the one above contributes nothing — the number names the chapter,
not its position in this list. A chapter with nothing to offer is left out, and
so is a question that is deleted or sits under something deleted.

A title that is repeated in one chapter is told apart by the question it sits
under, and by a number where that is not enough.

-}
chapterQuestionOptions : Gettext.Locale -> EditorContext -> (Question -> Bool) -> List ( String, List ( String, String ) )
chapterQuestionOptions locale editorContext wanted =
    let
        group index ( chapter, questions ) =
            case
                questions
                    |> List.filterNot (\question -> EditorContext.isDeletedOrUnderDeleted (Question.getUuid question) editorContext)
                    |> List.filter wanted
                    |> List.map (\question -> ( Question.getUuid question, questionLabel locale question ))
            of
                [] ->
                    Nothing

                found ->
                    Just
                        ( String.fromInt (index + 1) ++ ". " ++ named chapter.title (gettext "Untitled chapter" locale)
                        , disambiguate locale editorContext found
                        )
    in
    KnowledgeModel.getAllNestedQuestionsByChapter editorContext.kmEditor.knowledgeModel
        |> List.filterNot (\( chapter, _ ) -> EditorContext.isDeleted chapter.uuid editorContext)
        |> List.indexedMap group
        |> Maybe.values


{-| The labels of one chapter, with the repeated ones given the title of the
question they sit under, and then a position among those still the same.
-}
disambiguate : Gettext.Locale -> EditorContext -> List ( String, String ) -> List ( String, String )
disambiguate locale editorContext options =
    let
        withContext label context =
            String.format (gettext "%s (%s)" locale) [ label, context ]

        repeated counts label =
            Maybe.withDefault 0 (Dict.get label counts) > 1

        titleCounts =
            countAll (List.map Tuple.second options)

        withParent ( uuid, label ) =
            if repeated titleCounts label then
                case parentQuestionLabel locale editorContext uuid of
                    Just parentLabel ->
                        ( uuid, withContext label parentLabel )

                    Nothing ->
                        ( uuid, label )

            else
                ( uuid, label )

        withParents =
            List.map withParent options

        contextCounts =
            countAll (List.map Tuple.second withParents)

        numbered ( uuid, label ) ( seen, acc ) =
            if repeated contextCounts label then
                let
                    position =
                        Maybe.withDefault 0 (Dict.get label seen) + 1
                in
                ( Dict.insert label position seen
                , ( uuid, withContext label (String.fromInt position) ) :: acc
                )

            else
                ( seen, ( uuid, label ) :: acc )
    in
    if Dict.isEmpty (Dict.filter (\_ n -> n > 1) titleCounts) then
        options

    else
        List.foldl numbered ( Dict.empty, [] ) withParents
            |> Tuple.second
            |> List.reverse


{-| The question something sits under, past the answers and list items between
them; `Nothing` for a question right in its chapter.
-}
parentQuestionLabel : Gettext.Locale -> EditorContext -> String -> Maybe String
parentQuestionLabel locale editorContext uuid =
    let
        km =
            editorContext.kmEditor.knowledgeModel

        walk current =
            if String.isEmpty current then
                Nothing

            else
                case KnowledgeModel.getQuestion current km of
                    Just question ->
                        Just (questionLabel locale question)

                    Nothing ->
                        walk (EditorContext.getParentUuid current editorContext)
    in
    walk (EditorContext.getParentUuid uuid editorContext)


questionLabel : Gettext.Locale -> Question -> String
questionLabel locale question =
    named (Question.getTitle question) (gettext "Untitled question" locale)


named : String -> String -> String
named name untitled =
    if String.isEmpty name then
        untitled

    else
        name


countAll : List String -> Dict String Int
countAll =
    List.foldl (\label -> Dict.update label (Just << (+) 1 << Maybe.withDefault 0)) Dict.empty
