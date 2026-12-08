module Common.Components.Questionnaire.Prefill exposing
    ( Index
    , Info
    , Ticks
    , appliedCount
    , batchLimit
    , hasLockedDependants
    , index
    , info
    , initialTicks
    , integrationName
    , isApplied
    , isEnabled
    , isFresh
    , isLockedPath
    , isSelectable
    , isSource
    , isTicked
    , originatingSourcePath
    , toBatch
    , toggle
    )

{-| Prefilling answers from the item picked in an integration question, as far as
it can be worked out without the server: which questions are sources and which
are locked to them, which rows of a preview are applied, and the batch that saves
them.

**Sources and targets.** A question with a `prefill` is filled from its source
question: an integration question, or a list question that is itself prefilled
(for the questions of its items). Only questions of the questionnaire's knowledge
model count — the server's, filtered by the project's question tags — so a source
filtered out of the project has no targets, and a target locked to it is not
locked there.

**Applied rows.** A preview's rows are the server's. Fill, Overwrite and Add item
rows have a checkbox; Locked and Clear reference rows are always applied, and
Warning rows never. A new item and every row inside it — by its group and by its
path — go together: unticking the item drops them all, locked ones included.

**The batch.** In the order the server can validate: the source reply, the items
deleted from locked lists, the lists, the answers inside new items and the other
answers, and the references to deleted items cleared.

-}

import Common.Api.Models.KnowledgeModel as KnowledgeModel exposing (KnowledgeModel)
import Common.Api.Models.KnowledgeModel.Integration as Integration
import Common.Api.Models.KnowledgeModel.Question as Question exposing (Question(..))
import Common.Api.Models.KnowledgeModel.Question.QuestionPrefill exposing (QuestionPrefill)
import Common.Api.Models.ProjectDetail.ProjectEvent as ProjectEvent exposing (ProjectEvent)
import Common.Api.Models.ProjectDetail.Provenance exposing (Provenance(..))
import Common.Api.Models.ProjectDetail.Reply exposing (Reply)
import Common.Api.Models.ProjectDetail.Reply.ReplyValue as ReplyValue exposing (ReplyValue(..))
import Common.Api.Models.ProjectPrefill exposing (Change, ChangeKind(..), Freshness)
import Common.Api.Models.ProjectQuestionnaire as ProjectQuestionnaire exposing (ProjectQuestionnaire)
import Common.Api.Models.UserSuggestion exposing (UserSuggestion)
import Dict exposing (Dict)
import List.Extra as List
import Maybe.Extra as Maybe
import Random exposing (Seed)
import Set exposing (Set)
import Time
import Uuid exposing (Uuid)
import Uuid.Extra as Uuid



-- INDEX


{-| The prefilled questions of a knowledge model by their source, built once per
knowledge model.
-}
type Index
    = Index (Dict String (List QuestionPrefill))


index : KnowledgeModel -> KnowledgeModel.ParentMap -> Index
index km parentMap =
    let
        add _ question acc =
            case Question.getPrefill question of
                Just prefill ->
                    if isReachable parentMap (Question.getUuid question) && isReachable parentMap prefill.sourceQuestionUuid then
                        Dict.update prefill.sourceQuestionUuid (Just << (::) prefill << Maybe.withDefault []) acc

                    else
                        acc

                Nothing ->
                    acc

        isIntegration sourceUuid _ =
            case KnowledgeModel.getQuestion sourceUuid km of
                Just (IntegrationQuestion _ _) ->
                    True

                _ ->
                    False
    in
    Index (Dict.filter isIntegration (Dict.foldl add Dict.empty km.entities.questions))


{-| An integration question whose pick prefills other questions of the
questionnaire.
-}
isSource : Index -> String -> Bool
isSource (Index targets) questionUuid =
    Dict.member questionUuid targets


{-| A source with a target locked to it: clearing it, or giving it a custom
answer, clears those targets.
-}
hasLockedDependants : Index -> String -> Bool
hasLockedDependants (Index targets) questionUuid =
    Dict.get questionUuid targets
        |> Maybe.unwrap False (List.any .integrationOnly)


{-| What a prefilled question shows about where it is filled from: the
integration and the question it is picked in, and whether it can only be
answered from it.
-}
type alias Info =
    { integrationName : String
    , sourceTitle : String
    , locked : Bool

    -- Where the integration question it is filled from is answered, for the
    -- link to it; it can be anywhere in the questionnaire.
    , sourcePath : Maybe String
    }


{-| A prefilled question's source, followed through prefilled lists up to the
integration question it starts at. `locked` only when locking is enabled, the
question asks for it, and that source is part of the questionnaire.
-}
info : Bool -> KnowledgeModel -> KnowledgeModel.ParentMap -> String -> Question -> Maybe Info
info enabled km parentMap path question =
    Question.getPrefill question
        |> Maybe.andThen
            (\prefill ->
                originating km parentMap 0 prefill.sourceQuestionUuid
                    |> Maybe.map
                        (\source ->
                            { integrationName = source.integrationName
                            , sourceTitle = source.title
                            , locked = enabled && prefill.integrationOnly && source.reachable
                            , sourcePath = originatingSourcePath km path
                            }
                        )
            )


originating : KnowledgeModel -> KnowledgeModel.ParentMap -> Int -> String -> Maybe { title : String, integrationName : String, reachable : Bool }
originating km parentMap depth sourceUuid =
    if depth > 32 then
        Nothing

    else
        case KnowledgeModel.getQuestion sourceUuid km of
            Just (IntegrationQuestion commonData data) ->
                Just
                    { title = commonData.title
                    , integrationName = integrationName km data.integrationUuid
                    , reachable = isReachable parentMap sourceUuid
                    }

            Just (ListQuestion commonData _) ->
                commonData.prefill
                    |> Maybe.andThen (\prefill -> originating km parentMap (depth + 1) prefill.sourceQuestionUuid)
                    |> Maybe.map (\source -> { source | reachable = source.reachable && isReachable parentMap sourceUuid })

            _ ->
                Nothing


{-| The question at the path is filled only from its integration question, and
the server takes changes to it only from that question's prefill.
-}
isLockedPath : KnowledgeModel -> KnowledgeModel.ParentMap -> String -> Bool
isLockedPath km parentMap path =
    String.split "." path
        |> List.last
        |> Maybe.andThen (\questionUuid -> KnowledgeModel.getQuestion questionUuid km)
        |> Maybe.andThen (info True km parentMap path)
        |> Maybe.unwrap False .locked


{-| The path of the integration question the question at `path` is filled
from: in the innermost chapter, list item or answer that has the source among its
questions, followed through prefilled lists — as the server resolves it.
-}
originatingSourcePath : KnowledgeModel -> String -> Maybe String
originatingSourcePath km path =
    originatingSourcePathAt km 0 path


originatingSourcePathAt : KnowledgeModel -> Int -> String -> Maybe String
originatingSourcePathAt km depth path =
    let
        children container =
            case List.reverse container of
                [ chapterUuid ] ->
                    ( Maybe.unwrap [] .questionUuids (KnowledgeModel.getChapter chapterUuid km), Nothing )

                childUuid :: questionUuid :: _ ->
                    case KnowledgeModel.getQuestion questionUuid km of
                        Just (ListQuestion _ data) ->
                            ( data.itemTemplateQuestionUuids, Just questionUuid )

                        _ ->
                            ( Maybe.unwrap [] .followUpUuids (KnowledgeModel.getAnswer childUuid km), Nothing )

                [] ->
                    ( [], Nothing )

        find sourceUuid remaining =
            case remaining of
                container :: outer ->
                    let
                        ( childUuids, mbList ) =
                            children container
                    in
                    if List.member sourceUuid childUuids then
                        case KnowledgeModel.getQuestion sourceUuid km of
                            Just (IntegrationQuestion _ _) ->
                                Just (String.join "." (container ++ [ sourceUuid ]))

                            _ ->
                                Nothing

                    else if mbList == Just sourceUuid then
                        -- In an item of the prefilled list it is filled from:
                        -- where the list itself is filled from.
                        originatingSourcePathAt km (depth + 1) (String.join "." (List.take (List.length container - 1) container))

                    else
                        find sourceUuid outer

                [] ->
                    Nothing
    in
    if depth > 32 then
        Nothing

    else
        let
            segments =
                String.split "." path
        in
        List.last segments
            |> Maybe.andThen (\questionUuid -> KnowledgeModel.getQuestion questionUuid km)
            |> Maybe.andThen Question.getPrefill
            |> Maybe.andThen
                (\prefill ->
                    let
                        prefix =
                            List.take (List.length segments - 1) segments

                        -- The chapter, then each list item or answer on the way down: the
                        -- paths of odd length, innermost first.
                        containers =
                            List.range 1 (List.length prefix)
                                |> List.filter (\size -> modBy 2 size == 1)
                                |> List.map (\size -> List.take size prefix)
                                |> List.reverse
                    in
                    find prefill.sourceQuestionUuid containers
                )


integrationName : KnowledgeModel -> String -> String
integrationName km integrationUuid =
    KnowledgeModel.getIntegration integrationUuid km
        |> Maybe.unwrap "" Integration.getName


{-| In the questionnaire: something has it among its children.
-}
isReachable : KnowledgeModel.ParentMap -> String -> Bool
isReachable parentMap uuid =
    Dict.member uuid parentMap



-- TICKS


{-| The rows of a preview that are ticked, by their position.
-}
type alias Ticks =
    Set Int


{-| Empty targets, prefills of the same source and new items are ticked; answers
somebody gave are not.
-}
initialTicks : List Change -> Ticks
initialTicks changes =
    changes
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, change ) -> change.kind == FillChange || change.kind == AddItemChange)
        |> List.map Tuple.first
        |> Set.fromList


isSelectable : Change -> Bool
isSelectable change =
    case change.kind of
        FillChange ->
            True

        OverwriteChange ->
            True

        AddItemChange ->
            True

        _ ->
            False


isTicked : Ticks -> Int -> Bool
isTicked ticks i =
    Set.member i ticks


{-| A row's checkbox can be used: it has one, and the new items it is inside are
ticked.
-}
isEnabled : List Change -> Ticks -> Int -> Bool
isEnabled changes ticks i =
    case List.getAt i changes of
        Just change ->
            isSelectable change && containersTicked changes ticks i change

        Nothing ->
            False


toggle : List Change -> Int -> Ticks -> Ticks
toggle changes i ticks =
    if isEnabled changes ticks i then
        if Set.member i ticks then
            Set.remove i ticks

        else
            Set.insert i ticks

    else
        ticks


{-| The row is saved on Apply.
-}
isApplied : List Change -> Ticks -> Int -> Bool
isApplied changes ticks i =
    case List.getAt i changes of
        Just change ->
            let
                own =
                    case change.kind of
                        LockedChange ->
                            True

                        ClearReferenceChange ->
                            True

                        WarningChange ->
                            False

                        _ ->
                            Set.member i ticks
            in
            own && containersTicked changes ticks i change

        Nothing ->
            False


appliedCount : List Change -> Ticks -> Int
appliedCount changes ticks =
    List.length (List.filter (isApplied changes ticks) (List.range 0 (List.length changes - 1)))


{-| Every new item the row is in is ticked: the one of its group, and any whose
path the row's path is under.
-}
containersTicked : List Change -> Ticks -> Int -> Change -> Bool
containersTicked changes ticks i change =
    let
        heads =
            itemHeads changes

        groupTicked =
            case change.group of
                Just group ->
                    heads
                        |> List.filter (\head -> head.itemUuid == group && head.index /= i)
                        |> List.all (\head -> Set.member head.index ticks)

                Nothing ->
                    True

        pathTicked =
            heads
                |> List.filter (\head -> head.index /= i && String.startsWith head.prefix change.path)
                |> List.all (\head -> Set.member head.index ticks)
    in
    groupTicked && pathTicked


{-| The rows that add a new item, with the item's uuid and what the paths inside
it start with.
-}
itemHeads : List Change -> List { index : Int, itemUuid : String, prefix : String }
itemHeads changes =
    changes
        |> List.indexedMap
            (\i change ->
                case ( change.kind, change.value ) of
                    ( AddItemChange, Just (ItemListReply [ itemUuid ]) ) ->
                        Just { index = i, itemUuid = itemUuid, prefix = change.path ++ "." ++ itemUuid ++ "." }

                    _ ->
                        Nothing
            )
        |> List.filterMap identity



-- FRESHNESS


{-| Nothing the preview was computed against has changed since. The source is
left out: its own reply does not change the rows, and the one here can be a
custom answer still being typed.
-}
isFresh : String -> List Freshness -> Dict String Reply -> Bool
isFresh sourcePath freshness replies =
    List.all
        (\fresh -> fresh.path == sourcePath || Maybe.map .value (Dict.get fresh.path replies) == fresh.current)
        freshness



-- BATCH


{-| The server takes at most this many events in one batch.
-}
batchLimit : Int
batchLimit =
    1000


type Spec
    = SetSpec String ReplyValue Bool
    | ClearSpec String Bool
    | DeleteSpec String String (Maybe String)


{-| The events that save a preview's applied rows, after the source's own change
(`sourceValue`, `Nothing` to clear it), each with the prefill's provenance but
that one. The seed is the one the events' uuids came from.
-}
toBatch :
    { questionnaire : ProjectQuestionnaire
    , sourcePath : String
    , sourceValue : Maybe ReplyValue
    , integrationUuid : Uuid
    , changes : List Change
    , ticks : Ticks
    , seed : Seed
    , now : Time.Posix
    , user : Maybe UserSuggestion
    }
    -> ( List ProjectEvent, Seed )
toBatch cfg =
    let
        applied =
            cfg.changes
                |> List.indexedMap Tuple.pair
                |> List.filter (\( i, _ ) -> isApplied cfg.changes cfg.ticks i)
                |> List.map Tuple.second

        source =
            case cfg.sourceValue of
                Just value ->
                    SetSpec cfg.sourcePath value False

                Nothing ->
                    ClearSpec cfg.sourcePath False

        deletes =
            applied
                |> List.filter isLockedList
                |> List.concatMap
                    (\change ->
                        let
                            kept =
                                itemsOf change.value
                        in
                        itemsOf change.current
                            |> List.filter (\itemUuid -> not (List.member itemUuid kept))
                            |> List.map (\itemUuid -> DeleteSpec change.path itemUuid (itemTitle cfg.questionnaire change.path itemUuid))
                    )

        lists =
            List.foldl
                (\change ( acc, done ) ->
                    if isLockedList change then
                        ( SetSpec change.path (ItemListReply (itemsOf change.value)) True :: acc, done )

                    else if change.kind == AddItemChange && not (Set.member change.path done) then
                        let
                            live =
                                Dict.get change.path cfg.questionnaire.replies
                                    |> Maybe.unwrap [] (ReplyValue.getItemUuids << .value)

                            added =
                                applied
                                    |> List.filter (\other -> other.kind == AddItemChange && other.path == change.path)
                                    |> List.concatMap (.value >> itemsOf)
                                    |> List.filter (\itemUuid -> not (List.member itemUuid live))
                        in
                        ( SetSpec change.path (ItemListReply (live ++ List.unique added)) True :: acc, Set.insert change.path done )

                    else
                        ( acc, done )
                )
                ( [], Set.empty )
                applied
                |> Tuple.first
                |> List.reverse

        answers =
            applied
                |> List.filter (\change -> List.member change.kind [ FillChange, OverwriteChange, LockedChange ] && not (isLockedList change))
                |> List.map
                    (\change ->
                        case change.value of
                            Just value ->
                                SetSpec change.path value True

                            Nothing ->
                                ClearSpec change.path True
                    )

        references =
            applied
                |> List.filter (\change -> change.kind == ClearReferenceChange)
                |> List.map (\change -> ClearSpec change.path True)

        provenance withProvenance =
            if withProvenance then
                Just (PrefillProvenance { sourcePath = cfg.sourcePath, integrationUuid = cfg.integrationUuid })

            else
                Nothing

        toEvent spec uuid =
            case spec of
                SetSpec path value withProvenance ->
                    ProjectEvent.SetReply { uuid = uuid, path = path, value = value, createdAt = cfg.now, createdBy = cfg.user, provenance = provenance withProvenance }

                ClearSpec path withProvenance ->
                    ProjectEvent.ClearReply { uuid = uuid, path = path, createdAt = cfg.now, createdBy = cfg.user, provenance = provenance withProvenance }

                DeleteSpec path itemUuid title ->
                    ProjectEvent.DeleteItem { uuid = uuid, path = path, itemUuid = itemUuid, itemTitle = title, createdAt = cfg.now, createdBy = cfg.user, provenance = provenance True }

        step spec ( events, seed ) =
            let
                ( uuid, nextSeed ) =
                    Uuid.step seed
            in
            ( toEvent spec uuid :: events, nextSeed )
    in
    List.foldl step ( [], cfg.seed ) (source :: deletes ++ lists ++ answers ++ references)
        |> Tuple.mapFirst List.reverse


{-| A locked list replaced: its old items go, and the new ones are its value.
-}
isLockedList : Change -> Bool
isLockedList change =
    change.kind
        == LockedChange
        && (case ( change.value, change.current ) of
                ( Just (ItemListReply _), _ ) ->
                    True

                ( Nothing, Just (ItemListReply _) ) ->
                    True

                _ ->
                    False
           )


itemsOf : Maybe ReplyValue -> List String
itemsOf =
    Maybe.unwrap [] ReplyValue.getItemUuids


itemTitle : ProjectQuestionnaire -> String -> String -> Maybe String
itemTitle questionnaire listPath itemUuid =
    let
        listQuestionUuid =
            Maybe.withDefault "" (List.last (String.split "." listPath))
    in
    ProjectQuestionnaire.getItemTitle questionnaire
        (String.split "." listPath ++ [ itemUuid ])
        (KnowledgeModel.getQuestionItemTemplateQuestions listQuestionUuid questionnaire.knowledgeModel)
