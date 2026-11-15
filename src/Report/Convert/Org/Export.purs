module Report.Convert.Org.Export where

import Prelude

import Foreign (Foreign, F)
import Control.Monad.Except (runExcept)

import Data.Maybe (Maybe(..), maybe, isNothing)
import Data.Either (either)
import Data.Tuple.Nested ((/\), type (/\))
import Data.Tuple (uncurry, snd) as Tuple
import Data.String (joinWith, replaceAll, Pattern(..), Replacement(..)) as String
import Data.Map (toUnfoldable) as Map
import Data.Newtype (unwrap)
import Data.Array ((:))
import Data.Array as Array
import Data.Foldable (fold)
import Data.FunctorWithIndex (mapWithIndex)

import Yoga.JSON (class WriteForeign, writePrettyJSON, class ReadForeign, readImpl)

import Report (Report)
import Report.Core as CT
import Report.Group (Group)
import Report.GroupPath (GroupPath)
import Report.GroupPath as GroupPath
import Report.Chain as MbW
import Report.Class (class IsGroup, class IsItem, class IsSubject, class IsTag, tagContent)
import Report.Convert.Keyed (class EncodableKey, decodeKey)
import Report.Convert.Types
import Report.Convert.Generic (class ToExport, IncludeRule, ExportHooks, SubjectWithOrigins, toExportWithOrigins, noHooks, nestByPath) as Report
import Report.Convert.Text.Decorators.Tags as CT

import Report.Decorator (Key(..), Decorator(..), keyOf) as D
import Report.AtomicValue (AtomicValue(..))
import Report.Decorators.Progress (Progress(..), PValueTag(..), Levels(..))
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Tags (Tags, RawTag(..))
import Data.Array.NonEmpty (toArray, head, tail) as NEA
import Report.Decorators.Progress (Progress(..)) as P
import Report.Tabular (Tabular)
import Report.Tabular (findV, items, fromArray', Item(..)) as Tabular
import Report.Decorators.Rating as Rating
import Report.Decorators.Priority as Priority
import Report.Decorators.Task as Task
import Report.AtomicValue as AV
import Report.AtomicValue.Marker.Org (toOrgMarker, toOrgDecoratorMarker) as OrgMarker
import Report.Decorators.Tabular.TabularValue as TV
-- import Report.Convert.Text.Export as TextExport

import Report.Convert.Dhall.Export as DH
import Report.Convert.Org.Tabular (tabularProperties) as OrgTabular
import Report.Convert.Org.Export.OrgNode (OrgNode(..))
import Report.Convert.Org.Export.OrgNode (orgNode, setProperties, printOrg) as Node

import Yoga.Tree (Tree)
import Yoga.Tree.Extended (node, leaf, break) as Tree

import Dodo
import Dodo as D


type OrgHooks subj group item = Report.ExportHooks subj group item (Tree OrgNode) (Tree OrgNode) OrgNode


toOrg
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toOrg =
    toOrgWith @x @subj_id @subj_tag @item_tag Report.noHooks


{-| Every subject and group is a tree of headings and every item is a heading, see `Report.Convert.Org.Export.OrgNode`,
    the hooks receive them as they were converted and return what is actually written. The groups are nested by their paths,
    the hooks of the nested groups and of the items are called before the hook of their group. |-}
toOrgWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => OrgHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toOrgWith hooks inclRule =
    Report.toExportWithOrigins @x @subj_id @subj_tag @item_tag inclRule
        >>> map subjectTree
        >>> Node.printOrg
    where
        mbTrackedAt tabular = Array.find (_.tkey >>> (_ == "trackedAt")) tabular <#> _.value >>= case _ of
            TV.TVAtomic (AV.OnDate sdate) -> Just $ CT.dateToRec sdate
            _ -> Nothing

        docStr :: Doc Unit -> String
        docStr = D.print D.plainText D.fourSpaces

        subjectTree :: Report.SubjectWithOrigins subj group item -> Tree OrgNode
        subjectTree { subject : subj /\ subject, groups } =
            hooks.subject subj
                $ Tree.node (subjectNode subject)
                $ groupTree
                <$> Report.nestByPath (_.group >>> Tuple.snd >>> unwrap >>> _.path >>> GroupPath.pathToArray)
                    (mapWithIndex (\index { group, items } -> { index, group, items }) groups)

        groupTree :: Tree { index :: Int, group :: group /\ Group, items :: Array (item /\ ItemRec) } -> Tree OrgNode
        groupTree =
            Tree.break \{ index, group : grp /\ group, items } subgroups ->
                hooks.group grp
                    $ Tree.node (groupNode index group)
                    $  ((\(item /\ itemRec) -> Tree.leaf $ hooks.item item $ itemNode itemRec) <$> items)
                    <> (groupTree <$> subgroups)

        subjectNode :: Subject -> OrgNode
        subjectNode subject =
            let subjectRec = unwrap subject in
            Node.orgNode subjectRec.name
                # Node.setProperties
                    (Array.catMaybes
                        [ Just $ "Id" /\ unwrap subjectRec.id
                        , Just $ "Platform" /\ "FOFO"
                        , Just $ "Playtime" /\ "FOFO"
                        , mbTrackedAt subjectRec.tabulars <#> \dateRec -> "TrackedAt" /\ docStr (orgDate dateRec)
                        ]
                    -- `trackedAt` is already written as `TrackedAt`
                    <> (map docStr <$> _tabularProperties (tabularOf $ Array.filter (_.tkey >>> (_ /= "trackedAt")) subjectRec.tabulars))
                    )

        groupNode :: Int -> Group -> OrgNode
        groupNode index group =
            let groupRec = unwrap group in
            Node.orgNode groupRec.title
                # Node.setProperties
                    (  [ "Path" /\ docStr (orgPath groupRec.path)
                       , "Index" /\ show index
                       ]
                    <> (map docStr <$> _tabularProperties groupRec.tabular)
                    )

        itemNode :: ItemRec -> OrgNode
        itemNode itemRec =
            let
                decoratorsProperties = Array.concat $ convertDecoratorToProperty <$> itemRec.decorators
                mbTagsProperty       = convertTagsToProperty $ unwrap itemRec.tags
                titleProperty        = "Title" /\ D.text itemRec.title
                planning             = Array.mapMaybe _tabularToPlanning itemRec.tabulars
                -- the values which were not written as planning
                tabularProperties    =
                    _tabularProperties $ tabularOf $ Array.filter (_tabularToPlanning >>> isNothing) itemRec.tabulars
                properties =
                    -- the title is written only when there are other properties
                    if Array.null decoratorsProperties && isNothing mbTagsProperty && Array.null tabularProperties then []
                    else titleProperty : Array.fromFoldable mbTagsProperty <> decoratorsProperties <> tabularProperties
            in
            OrgNode
                { prefixes   : docStr <$> (Array.catMaybes $ convertDecoratorToPrefix <$> itemRec.decorators)
                , title      : itemRec.title
                , suffixes   : docStr <$> (Array.catMaybes $ convertDecoratorToSuffix <$> itemRec.decorators)
                , tags       : convertTags $ unwrap itemRec.tags
                , planning   : planning
                , properties : map docStr <$> properties
                , body       : []
                }

        tabularOf :: Array TabularRec -> Tabular TV.TabularValue
        tabularOf = Tabular.fromArray' <<< map \{ tkey, tlabel, value } -> { key : tkey, label : tlabel, value }

        convertTags :: Array RawTag -> Array String
        convertTags =
            map $ String.replaceAll (String.Pattern " ") (String.Replacement "-") <<< MbW.toString <<< CT.loadRawId

        convertTagsToProperty :: Array RawTag -> Maybe (String /\ Doc Unit)
        convertTagsToProperty = case _ of
            [] -> Nothing
            tags ->
                Just $ "Tags" /\ DH.joinWith D.space (D.text <$> MbW.toString <$> CT.loadRawId {- tagContent -} <$> tags)

        convertDecoratorToProperty :: DecoratorRec -> Array (String /\ Doc Unit)
        convertDecoratorToProperty modRec =
            DH.withImpl @D.Decorator
                []
                _decoratorProperties
                modRec.fvalue

        convertDecoratorToPrefix :: DecoratorRec -> Maybe (Doc Unit)
        convertDecoratorToPrefix modRec =
            DH.withImpl @D.Decorator -- TODO: export tags to strings beforehand
                mempty
                (case _ of
                    D.PRating rating ->
                        Just $ D.text $ show $ Rating.toStars rating
                    D.PPriority priority ->
                        Just $ D.text "[#" <> D.text (Priority.priorityChar priority) <> D.text "]"
                    D.PTask task ->
                        Just $ D.text $ Task.taskPToString task
                    D.SProgress p ->
                        case p of
                            AV (ToComplete { done }) -> pure $ D.text $ if done then "[X]" else "[ ]"
                            AV (PTask taskP) -> pure $ D.text $ Task.taskPToString taskP
                            _ -> mempty
                    _ ->
                        mempty
                )
                modRec.fvalue

        convertDecoratorToSuffix :: DecoratorRec -> Maybe (Doc Unit)
        convertDecoratorToSuffix modRec =
            DH.withImpl @D.Decorator -- TODO: export tags to strings beforehand
                mempty
                (case _ of
                    D.SProgress p ->
                        _progressSuffixOneLiner p >>= \prg_item -> Just $ D.text ":" <+> prg_item
                    D.SEarnedAt ea ->
                        Just $ D.text " at " <> orgDate (CT.dateToRec ea)
                    D.SDescription desc ->
                        Just $ D.text "/ " <> D.text desc <> D.text " /"
                    D.SReference _ ->
                        Nothing
                    _ -> mempty
                )
                modRec.fvalue


joinWith :: forall a. Doc a -> Array (Doc a) -> Doc a
joinWith sep =
    fold <<< DH.mpix \d -> sep <> d


orgDate :: CT.SDateRec -> Doc Unit
orgDate dateRec
    =  D.text "<" <> D.text (show dateRec.year)
    <> D.text "-" <> D.text (CT.toLeadingZero dateRec.mon)
    <> D.text "-" <> D.text (CT.toLeadingZero dateRec.day)
    <> D.text ">"


orgPath :: GroupPath -> Doc Unit
orgPath path =
    joinWith D.space $ D.text <$> (unwrap <$> unwrap path)


orgTime :: CT.STimeRec -> Doc Unit
orgTime timeRec
    =  D.text (CT.toLeadingZero timeRec.hrs)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.min)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.sec)


-- | the property names are the markers from `Report.AtomicValue.Marker.Org`
_decoratorProperties :: D.Decorator -> Array ( String /\ Doc Unit )
_decoratorProperties dec =
    Array.fromFoldable $ (\doc -> OrgMarker.toOrgDecoratorMarker (D.keyOf dec) /\ doc) <$> _decoratorPropertyValue dec


_decoratorPropertyValue :: D.Decorator -> Maybe (Doc Unit)
_decoratorPropertyValue = case _ of
    D.PRating rating ->
        pure $ D.text (show (Rating.toNumber rating) <> " " <> show (Rating.maxValue rating))
    D.PPriority priority ->
        pure $ D.text $ Priority.priorityChar priority
    D.PTask task ->
        pure $ D.text $ Task.taskPToString task
    D.SProgress p ->
        _progressPropertyValue p
    D.SEarnedAt ea ->
        pure $ orgDate (CT.dateToRec ea)
    D.SDescription desc ->
        pure $ D.text desc
    D.SReference path ->
        pure $ orgPath path
    D.SJoinReference path ->
        pure $ orgPath path


-- | the property names are the markers from `Report.AtomicValue.Marker.Org`
_atomicProperties :: AtomicValue -> Array ( String /\ Doc Unit )
_atomicProperties aval =
    Array.fromFoldable $ (\doc -> OrgMarker.toOrgMarker (AV.valueTagOf aval) /\ doc) <$> _atomicPropertyValue aval


_atomicPropertyValue :: AtomicValue -> Maybe (Doc Unit)
_atomicPropertyValue = case _ of
    None -> mempty
    Unknown -> mempty
    PInt i -> pure $ D.text (show i)
    PNumber n -> pure $ D.text (show n)
    PText text -> pure $ D.text text
    ToComplete { done } -> pure $ D.text (if done then "true" else "false")
    PercentI i -> pure $ D.text (show i)
    PercentN n -> pure $ D.text (show n)
    PercentSign { sign, pct } ->
        let sign_s = if sign > 0 then "+1" else if sign < 0 then "-1" else "+0"
        in pure $ D.text (sign_s <> " " <> show pct)
    ToGetI { got, total } -> pure $
        D.text (show got <> " " <> show total)
    ToGetN { got, total } -> pure $
        D.text (show got <> " " <> show total)
    OnTime timeRec ->
        pure $ orgTime timeRec
    OnDate sdate ->
        pure $ orgDate (CT.dateToRec sdate)
    PerI { amount, per } ->
        pure $ (D.text (show amount) <> D.text " " <> D.text per)
    PerN { amount, per } ->
        pure $ (D.text (show amount) <> D.text " " <> D.text per)
    MeasuredI { amount, measure } ->
        pure $ (D.text (show amount) <> D.text " " <> D.text measure)
    MeasuredN { amount, measure } ->
        pure $ (D.text (show amount) <> D.text " " <> D.text measure)
    MeasuredSign { sign, amount, measure } ->
        let sign_s = if sign > 0 then "+1" else if sign < 0 then "-1" else "+0"
        in pure $ (D.text sign_s <> D.text " " <> D.text (show amount) <> D.text " " <> D.text measure)
    RangeI { from, to } ->
        pure $ D.text (show from <> " " <> show to)
    RangeN { from, to } ->
        pure $ D.text (show from <> " " <> show to)
    PTask taskP ->
        pure $ D.text (Task.taskPToString taskP)
    RelTime rel timeRec ->
        pure $ (D.text (orgRelation rel) <> D.space <> orgTime timeRec)
    Error err ->
        pure $ D.text err
    PBoolean b -> pure $ D.text (if b then "true" else "false")
    PYear year -> pure $ D.text (show year)
    PID id -> pure $ D.text (show id)
    ToGetIX { got, doing, total } -> pure $
        D.text (show got <> " " <> show doing <> " " <> show total)
    ToGetNX { got, doing, total } -> pure $
        D.text (show got <> " " <> show doing <> " " <> show total)
    ToGetMI { min, got, max } -> pure $
        D.text (show min <> " " <> show got <> " " <> show max)
    ToGetMN { min, got, max } -> pure $
        D.text (show min <> " " <> show got <> " " <> show max)
    ToGetMIX { min, got, doing, max } -> pure $
        D.text (show min <> " " <> show got <> " " <> show doing <> " " <> show max)
    ToGetMNX { min, got, doing, max } -> pure $
        D.text (show min <> " " <> show got <> " " <> show doing <> " " <> show max)
    OnDateTime sdate timeRec ->
        pure $ (orgDate (CT.dateToRec sdate) <> D.space <> orgTime timeRec)
    TimeRange { from, to } ->
        pure $ (orgTime from <> D.text "--" <> orgTime to)
    DateRange { from, to } ->
        pure $ (orgDate (CT.dateToRec from) <> D.text "--" <> orgDate (CT.dateToRec to))
    DateTimeRange { from, to } ->
        pure $ 
            (  orgDate (CT.dateToRec from.date) <> D.space <> orgTime from.time
            <> D.text "--"
            <> orgDate (CT.dateToRec to.date) <> D.space <> orgTime to.time
            )
    RelInt rel int ->
        pure $ (D.text (orgRelation rel) <> D.space <> D.text (show int))
    RelNum rel num ->
        pure $ (D.text (orgRelation rel) <> D.space <> D.text (show num))
    PPath path ->
        pure $ D.text (MbW.toStringSep "::" path)
    Tags tags ->
        pure $ D.text (String.joinWith "," $ MbW.toStringSep "::" <$> tags)
    PRawTags rawTags ->
        pure $ D.text (String.joinWith "," $ orgRawTag <$> unwrap rawTags)
    PColor color ->
        pure $ D.text (AV.toReadableString $ PColor color)
    PRating rating ->
        pure $ D.text (show (Rating.toNumber rating) <> " " <> show (Rating.maxValue rating))
    PPriority priority ->
        pure $ D.text (Priority.priorityChar priority)


-- | The dates which go to the planning line of the heading, as `Report.Convert.Org.Import` reads them back.
_tabularToPlanning :: TabularRec -> Maybe String
_tabularToPlanning { tkey, value } =
    let
        mbKeyword = case tkey of
            "scheduled" -> Just "SCHEDULED"
            "deadline"  -> Just "DEADLINE"
            "SCHEDULED" -> Just "SCHEDULED"
            "DEADLINE"  -> Just "DEADLINE"
            _           -> Nothing
        mbDate = case value of
            TV.TVAtomic (AV.OnDate sdate)         -> Just sdate
            TV.TVAtomic (AV.OnDateTime sdate _)   -> Just sdate
            TV.TVAtomic (AV.DateRange { from })   -> Just from
            _                                     -> Nothing
    in do
        keyword <- mbKeyword
        sdate <- mbDate
        pure $ keyword <> ": " <> D.print D.plainText D.fourSpaces (orgDate $ CT.dateToRec sdate)


-- | See `Report.Convert.Org.Tabular` for the format, the lines after the first one go to the `+` properties.
_tabularProperties :: Tabular TV.TabularValue -> Array ( String /\ Doc Unit )
_tabularProperties =
    OrgTabular.tabularProperties >>> Array.concatMap \(name /\ lines) ->
        Array.cons (name /\ D.text (NEA.head lines)) $ (\line -> (name <> "+") /\ D.text line) <$> NEA.tail lines


orgRelation :: CT.Relation -> String
orgRelation = case _ of
    CT.RMoreThan -> "more_than"
    CT.REqual -> "equal"
    CT.RLessThan -> "less_than"


orgRawTag :: RawTag -> String
orgRawTag (RawTag { id, content }) =
    String.joinWith "::" (NEA.toArray id) <> " // " <> String.joinWith "::" (NEA.toArray content)


_levelsPropertyValue :: Levels -> Maybe (Doc Unit)
_levelsPropertyValue = case _ of
    LevelsI { reached, levels } ->
        mempty -- TODO
    LevelsN { reached, levels } ->
        mempty -- TODO
    LevelsS { reached, levels } ->
        mempty -- TODO
    LevelsE levelsE ->
        pure $ D.text (show levelsE.reached <> " " <> show levelsE.total)
    LevelsC levelsC ->
        pure $ D.text
            (  show levelsC.levelReached
            <> " " <> show levelsC.reachedAtCurrent
            <> " " <> show levelsC.totalLevels
            <> " " <> show levelsC.maximumAtCurrent
            )
    LevelsP { levels } ->
        mempty -- TODO
    LevelsO { reached, levels } ->
        mempty -- TODO


_progressPropertyValue :: Progress -> Maybe (Doc Unit)
_progressPropertyValue = case _ of
    AV aval -> _atomicPropertyValue aval
    LS levels -> _levelsPropertyValue levels


_progressProperties :: Progress -> Array ( String /\ Doc Unit )
_progressProperties = D.SProgress >>> _decoratorProperties



_atomicSuffixOneLiner :: AtomicValue -> Maybe (Doc Unit)
_atomicSuffixOneLiner = case _ of
    None -> mempty
    Unknown -> mempty
    PInt i -> pure $ D.text $ show i
    PNumber n -> pure $ D.text $ show n
    PText text -> pure $ D.text text
    ToComplete { done } -> mempty -- FIXME: goes as prefix
    PercentI i -> pure $ D.text (show i) <> D.text "%"
    PercentN n -> pure $ D.text (show n) <> D.text "%"
    PercentSign { sign, pct } ->
        let sign_s = if sign > 0 then "" else if sign < 0 then "-" else ""
        in pure $ D.text (sign_s <> show pct <> "%")
    ToGetI { got, total } ->
        pure $ D.text (show got <> "/" <> show total)
    ToGetN { got, total } ->
        pure $ D.text (show got <> "/" <> show total)
    OnTime timeRec ->
        pure $ orgTime timeRec
    OnDate sdate ->
        pure $ orgDate (CT.dateToRec sdate)
    PerI { amount, per } ->
        pure $ D.text (show amount) <> D.text "/" <> D.text per
    PerN { amount, per } ->
        pure $ D.text (show amount) <> D.text "/" <> D.text per
    MeasuredI { amount, measure } ->
        pure $ D.text (show amount) <> D.text measure
    MeasuredN { amount, measure } ->
        pure $ D.text (show amount) <> D.text measure
    MeasuredSign { sign, amount, measure } ->
        let sign_s = if sign > 0 then "" else if sign < 0 then "-" else ""
        in pure $ D.text sign_s <> D.text (show amount) <> D.text measure
    RangeI { from, to } ->
        pure $ D.text (show from <> "--" <> show to)
    RangeN { from, to } ->
        pure $ D.text (show from <> "--" <> show to)
    PTask taskP ->
        mempty -- FIXME: goes as prefix
    RelTime rel timeRec ->
        let relText =
                case rel of
                    CT.RMoreThan -> ">"
                    CT.REqual -> "="
                    CT.RLessThan -> "<"
        in pure $ D.text relText <> D.space <> orgTime timeRec
    Error err ->
        mempty
    OnDateTime sdate timeRec ->
        pure $ orgDate (CT.dateToRec sdate) <> D.space <> orgTime timeRec
    TimeRange { from, to } ->
        pure $ orgTime from <> D.text "--" <> orgTime to
    DateRange { from, to } ->
        pure $ orgDate (CT.dateToRec from) <> D.text "--" <> orgDate (CT.dateToRec to)
    DateTimeRange { from, to } ->
        pure
            $  orgDate (CT.dateToRec from.date) <> D.space <> orgTime from.time
            <> D.text "--"
            <> orgDate (CT.dateToRec to.date) <> D.space <> orgTime to.time
    RelInt rel int -> pure $ D.text (CT.encodeRel rel) <> D.space <> D.text (show int)
    RelNum rel num -> pure $ D.text (CT.encodeRel rel) <> D.space <> D.text (show num)
    PRating rating ->
        pure $ D.text $ Rating.toStars rating
    PPriority priority ->
        mempty -- goes as prefix
    aval ->
        pure $ D.text $ AV.toReadableString aval


_levelsSuffixOneLiner :: Levels -> Maybe (Doc Unit)
_levelsSuffixOneLiner = case _ of
    LevelsI { reached, levels } ->
        mempty -- TODO
    LevelsN { reached, levels } ->
        mempty-- TODO
    LevelsS { reached, levels } ->
        mempty -- TODO
    LevelsE levelsE ->
        pure $ D.text $ show levelsE.reached <> "/" <> show levelsE.total
    LevelsP { levels } ->
        mempty -- TODO
    LevelsC levelsC ->
        mempty -- TODO
    LevelsO { reached, levels } ->
        mempty -- TODO


_progressSuffixOneLiner :: Progress -> Maybe (Doc Unit)
_progressSuffixOneLiner = case _ of
    AV aval -> _atomicSuffixOneLiner aval
    LS levels -> _levelsSuffixOneLiner levels