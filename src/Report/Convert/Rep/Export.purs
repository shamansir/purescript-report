module Report.Convert.Rep.Export where

import Prelude

import Data.Maybe (Maybe(..), maybe, fromMaybe)
import Data.Tuple (snd, uncurry) as Tuple
import Data.Tuple.Nested ((/\), type (/\))
import Data.Newtype (unwrap)
import Data.Array ((:))
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Foldable (fold)
import Data.FunctorWithIndex (mapWithIndex)
import Data.String as String

import Report (Report)
import Report.Class (tagContent) as CT
import Report.Core (SDateRec, STimeRec, dateToRec, dateFromRec, toLeadingZero, Relation(..), encodeRel) as CT
import Report.Group (Group)
import Report.GroupPath (GroupPath)
import Report.GroupPath as GroupPath
import Report.Chain as MbW
import Report.Convert.Types (Subject, SubjectRec, ItemRec, DecoratorRec, TabularRec)
import Report.Convert.Generic (class ToExport, IncludeRule, ExportHooks, SubjectWithOrigins, toExportWithOrigins, noHooks, nestByPath) as Report
import Report.Convert.Rep.Export.RepNode (RepNode(..), SubjectNodeRec, GroupNodeRec, ItemNodeRec)
import Report.Convert.Text.Decorators.Tags (loadRawId) as CT
import Report.Convert.Keyed (encodeKey)

import Report.AtomicValue (AtomicValue(..), AtomicValueTag(..))
import Report.Decorator (Key(..), Decorator(..), keyOf) as D
import Report.Decorators.Progress (Progress(..), Levels(..))
--import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Tags (RawTag(..), RawTags(..))
import Utils.Data.WColor (toHex) as WColor
import Report.Decorators.Progress (Progress(..), PTValueTag(..)) as P
import Report.Tabular (Tabular)
import Report.Tabular (findV, items, Item(..)) as Tabular
import Report.Decorators.Rating as Rating
import Report.Decorators.Priority as Priority
import Report.Decorators.Task as Task
import Report.AtomicValue as AV
import Report.Decorators.Tabular.TabularValue as TV
import Report.Decorators.Tabular.Logbook (LogbookEntry)
import Report.Decorators.Tabular.Logbook (entries) as Logbook
-- import Report.Convert.Text.Export as TextExport
import Report.Convert.Rep.Keys

import Report.Convert.Dhall.Export as DH

import Yoga.Tree (Tree)
import Yoga.Tree.Extended (node, leaf, break, value) as Tree

import Dodo (Doc)
import Dodo as D


markTri :: TriMarker -> Doc Unit
markTri (TM marker) = D.text marker <> D.text ". "


markSym :: SymMarker -> Doc Unit
markSym (SM marker) = D.text marker <> D.space


type RepHooks subj group item = Report.ExportHooks subj group item (Tree RepNode) (Tree RepNode) ItemNodeRec


toRep
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toRep =
    toRepWith @x @subj_id @subj_tag @item_tag Report.noHooks


{-| Every subject and group is a tree of nodes and every item is a node, see `Report.Convert.Rep.Export.RepNode`,
    the hooks receive them as they were converted and return what is actually written. The groups are nested by their paths,
    the hooks of the nested groups and of the items are called before the hook of their group. |-}
toRepWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => RepHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toRepWith hooks inclRule =
    Report.toExportWithOrigins @x @subj_id @subj_tag @item_tag inclRule
        >>> map (subjectTree >>> printSubject)
        >>> D.lines
        >>> D.print D.plainText D.fourSpaces
    where
        subjectTree :: Report.SubjectWithOrigins subj group item -> Tree RepNode
        subjectTree { subject : subj /\ subject, groups } =
            let subjectRec = unwrap subject in
            hooks.subject subj
                $ Tree.node (SubjectNode { name : subjectRec.name, id : unwrap subjectRec.id, tags : subjectRec.tags, tabulars : subjectRec.tabulars })
                $ groupTree
                <$> Report.nestByPath (_.group >>> Tuple.snd >>> unwrap >>> _.path >>> GroupPath.pathToArray) groups

        groupTree :: Tree { group :: group /\ Group, items :: Array (item /\ ItemRec) } -> Tree RepNode
        groupTree =
            Tree.break \{ group : grp /\ group, items } subgroups ->
                let groupRec = unwrap group in
                hooks.group grp
                    $ Tree.node (GroupNode { title : groupRec.title, path : groupRec.path, tabulars : convertTabularItem <$> Tabular.items groupRec.tabular })
                    $  ((\(item /\ itemRec) -> Tree.leaf $ ItemNode $ hooks.item item $ itemNode itemRec) <$> items)
                    <> (groupTree <$> subgroups)

        itemNode :: ItemRec -> ItemNodeRec
        itemNode itemRec =
            { title : itemRec.title
            -- the decorators which could not be read are skipped
            , decorators : Array.mapMaybe (_.fvalue >>> DH.withImpl @D.Decorator Nothing Just) itemRec.decorators
            , tags : unwrap itemRec.tags
            , tabulars : itemRec.tabulars
            }

        convertTabularItem :: Tabular.Item TV.TabularValue -> TabularRec
        convertTabularItem (Tabular.Item { key, label, value }) = { tkey : key, tlabel : label, value }


-- | The groups are written flat, one after another, with their indexes in this order.
printSubject :: Tree RepNode -> Doc Unit
printSubject =
    Tree.break \root children ->
        let
            -- the nested groups are written after the items of their group
            flatGroups :: Array (Tree RepNode) -> Array (GroupNodeRec /\ Array ItemNodeRec)
            flatGroups = Array.concatMap $ Tree.break \node nodeChildren -> case node of
                GroupNode groupRec -> Array.cons (groupRec /\ Array.mapMaybe itemOf nodeChildren) (flatGroups nodeChildren)
                _ -> flatGroups nodeChildren
            itemOf tree = case Tree.value tree of
                ItemNode itemRec -> Just itemRec
                _ -> Nothing
            groupsDocs = mapWithIndex printGroup $ flatGroups children
        in case root of
            SubjectNode subjectRec ->
                markTri subjKW <> D.text (unwrap subjectRec.name) <> D.space <> markSym subjIDKW <> D.text subjectRec.id
                <> case subjectRec.tags of
                    [] -> mempty
                    _ -> D.break <> (_tagsBlock $ convertTagToDocLine <$> subjectRec.tags)
                <> D.break <> (tabularBlock $ _tabularRenderRec <$> subjectRec.tabulars)
                <> D.break <> joinWith D.break groupsDocs
            _ -> joinWith D.break groupsDocs


printGroup :: Int -> GroupNodeRec /\ Array ItemNodeRec -> Doc Unit
printGroup index (groupRec /\ items) =
    let
        indentGroup 0 doc = doc
        indentGroup n doc = D.indent $ indentGroup (n - 1) doc
        mbPathId = GroupPath.last groupRec.path
    in
    indentGroup (GroupPath.howDeep groupRec.path)
        $ markTri groupKW <> D.text (unwrap groupRec.title)
        <> case mbPathId of
            Just pathId -> D.space <> markSym pathKW <> (D.text $ unwrap pathId)
            Nothing -> mempty
        <> D.break <> tabularBlock
            (  [ { id : groupPathTabularId,  label : "Path",  value : _tabularValueLine (tmfp (P.PTAV AVTPText)) $ pure $ convertPath groupRec.path }
               , { id : groupIndexTabularId, label : "Index", value : _tabularValueLine (tmfp (P.PTAV AVTPInt)) $ pure $ D.text $ show index }
               ]
            <> (_tabularRenderRec <$> groupRec.tabulars)
            )
        <> case items of
            [] -> mempty
            _ -> D.break <> (joinWith D.break $ D.indent <$> printItem <$> items)


printItem :: ItemNodeRec -> Doc Unit
printItem itemRec =
    -- the lines after the first one of the multi-line title are `>>> <line>`
    let titleLines = _textLines (unwrap itemRec.title) in
    NEA.head titleLines <> fold ((\line -> D.break <> markSym contKW <> line) <$> NEA.tail titleLines)
    <> case itemRec.decorators of
          [] -> mempty
          _ -> D.break <> (joinWith D.break $ (Tuple.uncurry $ _markedLines decKW) <$> _decoratorDocLines <$> itemRec.decorators)
    <> case itemRec.tags of
          [] -> mempty
          _ -> D.break <> (_tagsBlock $ convertTagToDocLine <$> itemRec.tags)
    <> case itemRec.tabulars of
          [] -> mempty
          _ -> D.break <> (tabularBlock $ _tabularRenderRec <$> itemRec.tabulars)


_tagsBlock :: Array (Doc Unit) -> Doc Unit
_tagsBlock [] = mempty
_tagsBlock tags =
    markSym tagKW <> joinWith (D.break <> markSym tagKW) tags


_tabularRenderRec :: TabularRec -> TabularRenderRec
_tabularRenderRec tabRec =
    { id : tabRec.tkey, label : tabRec.tlabel, value : _tabularValueDoc tabRec.value }


{- Tabular values: `; MRK. <value>`, the lines after the first one of the multi-line values are `>>> <line>`.
   The composite values are `; MRK. +++ <count>` followed by their parts, indented deeper, and every part has its own marker:

   - `TVValues`: `; TVS. +++ <count>` and the atomic values;
   - `TVValuesNest`: `; TVN. +++ <count>` and the `TVS` values;
   - `TVTabulars`: `; TVT. +++ <count>` and the tabulars, every one is `; TAB. +++ <count>` and the tabular entries (`- <label> // <id>` and the value);
   - `TVPair`: `; TVP. +++ 2` and two tabular values of any kind;
   - `TVTabularsNest`: `; TVX. +++ <direct> -> <parts>`, the direct `TAB` tabulars, then for every part the atomic value and the `TVT` tabulars;
   - `TVLogbook`: `; TVL. +++ <count>` and the entries, every one is `; LOG. [<start>] [-- <end>] <task> [<name>]`. -}


_tabularValueDoc :: TV.TabularValue -> Doc Unit
_tabularValueDoc tabValue = case tabValue of
    TV.TVAtomic atomicV ->
        _atomicTabularDoc atomicV
    TV.TVValues atomicVs ->
        composite (show $ Array.length atomicVs) $ _atomicTabularDoc <$> atomicVs
    TV.TVValuesNest nestedValues ->
        composite (show $ Array.length nestedValues) $ _tabularValueDoc <$> TV.TVValues <$> nestedValues
    TV.TVTabulars tabulars ->
        composite (show $ Array.length tabulars) $ _tabularPartDoc <$> tabulars
    TV.TVPair tabularA tabularB ->
        composite (show 2) [ _tabularValueDoc tabularA, _tabularValueDoc tabularB ]
    TV.TVTabularsNest { direct, parts } ->
        composite (show (Array.length direct) <> " -> " <> show (Array.length parts))
            $  (_tabularPartDoc <$> direct)
            <> (Array.concat $ (\(atomicV /\ partTabulars) -> [ _atomicTabularDoc atomicV, _tabularValueDoc $ TV.TVTabulars partTabulars ]) <$> parts)
    TV.TVLogbook logbook ->
        composite (show $ Array.length $ Logbook.entries logbook) $ _logbookEntryDoc <$> Logbook.entries logbook
    where
        composite = _compositeTabularDoc $ TV.tabularTagOf tabValue


_compositeTabularDoc :: TV.TabularValueTag -> String -> Array (Doc Unit) -> Doc Unit
_compositeTabularDoc tvTag counts parts =
    _tabularValueLine (tmftv tvTag) (pure $ markSym compositeKW <> D.text counts)
    <> case parts of
        [] -> mempty
        _ -> D.break <> (joinWith D.break $ D.indent <$> parts)


_atomicTabularDoc :: AtomicValue -> Doc Unit
_atomicTabularDoc atomicV =
    _tabularValueLine (tmft $ _tabValKeyOf atomicV) $ _tabularDocLines atomicV


-- | one tabular inside `TVTabulars` or `TVTabularsNest`
_tabularPartDoc :: Tabular AtomicValue -> Doc Unit
_tabularPartDoc tabular =
    _compositeTabularDoc TV.TVTTabular (show $ Array.length $ Tabular.items tabular)
        $ convertItem <$> Tabular.items tabular
    where
        convertItem (Tabular.Item { key, label, value }) =
            tabularLines { id : key, label, value : _atomicTabularDoc value }


_logbookEntryDoc :: LogbookEntry -> Doc Unit
_logbookEntryDoc { name, task, start, end } =
    _tabularValueLine (tmftv TV.TVTLogbookEntry) $ pure
        $  maybe mempty (\date -> orgDate date <> D.space) start
        <> maybe mempty (\date -> D.text "--" <> D.space <> orgDate date <> D.space) end
        <> D.text (Task.taskPToString task)
        <> if String.null name then mempty else D.space <> D.text name


_tabularValueLine :: TriMarker -> NonEmptyArray (Doc Unit) -> Doc Unit
_tabularValueLine = _markedLines tavKW


-- | `<kw> MRK. <first line>`, the lines after the first one are `>>> <line>`
_markedLines :: SymMarker -> TriMarker -> NonEmptyArray (Doc Unit) -> Doc Unit
_markedLines kw marker valueLines =
    markSym kw <> markTri marker <> NEA.head valueLines
    <> fold ((\line -> D.break <> markSym contKW <> line) <$> NEA.tail valueLines)


_textLines :: String -> NonEmptyArray (Doc Unit)
_textLines = map D.text <<< fromMaybe (pure "") <<< NEA.fromArray <<< String.split (String.Pattern "\n")


type TabularRenderRec =
    { id :: String
    , label :: String
    , value :: Doc Unit
    }


-- | the ids of the tabular values which are written for every group, but are not the part of the group's own tabular
groupPathTabularId :: String
groupPathTabularId = "path"


groupIndexTabularId :: String
groupIndexTabularId = "index"


tabularBlock :: Array TabularRenderRec -> Doc Unit
tabularBlock [] = mempty
tabularBlock fields =
    joinWith D.break $ tabularLines <$> fields


tabularLines :: TabularRenderRec -> Doc Unit
tabularLines { id, label, value } =
    markSym tabKW <> D.text label <> D.space <> markSym subjIDKW <> D.text id
    <> D.break <> value


prepend :: SymMarker -> Doc Unit -> Doc Unit
prepend sym doc = markSym sym <> doc


joinWith :: forall a. Doc a -> Array (Doc a) -> Doc a
joinWith sep =
    fold <<< DH.mpix \d -> sep <> d


orgDate :: CT.SDateRec -> Doc Unit
orgDate dateRec
    =  D.text "<" <> D.text (show dateRec.year)
    <> D.text "-" <> D.text (CT.toLeadingZero dateRec.mon)
    <> D.text "-" <> D.text (CT.toLeadingZero dateRec.day)
    <> D.text ">"


orgTime :: CT.STimeRec -> Doc Unit
orgTime timeRec
    =  D.text (CT.toLeadingZero timeRec.hrs)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.min)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.sec)


convertPath :: GroupPath -> Doc Unit
convertPath path =
    joinWith D.space $ D.text <$> (unwrap <$> unwrap path)


-- | `<id> // <content>`, or just `<id>` when the content is the same
convertTagToDocLine :: RawTag -> Doc Unit
convertTagToDocLine tag =
    let
        id = MbW.toString $ CT.loadRawId tag
        content = MbW.toString $ CT.tagContent tag
    in
        if id == content then D.text id
        else D.text id <> D.space <> D.text "//" <> D.space <> D.text content


_atomicDocLines :: AtomicValue -> TriMarker /\ NonEmptyArray (Doc Unit)
_atomicDocLines = case _ of
    None -> tmfp (P.PTAV AVTNone) /\ pure (D.text ".")
    Unknown -> tmfp (P.PTAV AVTUnknown) /\ pure (D.text ".")
    PInt i -> tmfp (P.PTAV AVTPInt) /\ pure (D.text $ show i)
    PNumber n -> tmfp (P.PTAV AVTPNumber) /\ pure (D.text $ show n)
    PText text -> tmfp (P.PTAV AVTPText) /\ _textLines (unwrap text)
    ToComplete { done } -> tmfp (P.PTAV AVTToComplete) /\ pure (D.text $ if done then "DONE" else "TODO")
    PercentI i -> tmfp (P.PTAV AVTPercentI) /\ pure (D.text $ show i)
    PercentN n -> tmfp (P.PTAV AVTPercentN) /\ pure (D.text $ show n)
    PercentSign { sign, pct } ->
        let sign_s = if sign > 0 then "+" else if sign < 0 then "-" else "*"
        in tmfp (P.PTAV AVTPercentSign) /\ pure (D.text $ sign_s <> " " <> show pct)
    ToGetI { got, total } ->
        tmfp (P.PTAV AVTToGetI) /\ pure (D.text $ show got <> " " <> show total)
    ToGetN { got, total } ->
        tmfp (P.PTAV AVTToGetN) /\ pure (D.text $ show got <> " " <> show total)
    OnTime timeRec ->
        tmfp (P.PTAV AVTOnTime) /\ pure (orgTime timeRec)
    OnDate sdate ->
        tmfp (P.PTAV AVTOnDate) /\ pure (orgDate $ CT.dateToRec sdate)
    PerI { amount, per } ->
        tmfp (P.PTAV AVTPerI) /\ pure (D.text (show amount) <> D.text " " <> D.text per)
    PerN { amount, per } ->
        tmfp (P.PTAV AVTPerN) /\ pure (D.text (show amount) <> D.text " " <> D.text per)
    MeasuredI { amount, measure } ->
        tmfp (P.PTAV AVTMeasuredI) /\ pure (D.text (show amount) <> D.text " " <> D.text measure)
    MeasuredN { amount, measure } ->
        tmfp (P.PTAV AVTMeasuredN) /\ pure (D.text (show amount) <> D.text " " <> D.text measure)
    MeasuredSign { sign, amount, measure } ->
        let sign_s = if sign > 0 then "+" else if sign < 0 then "-" else "*"
        in tmfp (P.PTAV AVTMeasuredSign) /\ pure (D.text sign_s <> D.text " " <> D.text (show amount) <> D.text " " <> D.text measure)
    RangeI { from, to } ->
        tmfp (P.PTAV AVTRangeI) /\ pure (D.text $ show from <> " " <> show to)
    RangeN { from, to } ->
        tmfp (P.PTAV AVTRangeN) /\ pure (D.text $ show from <> " " <> show to)
    PTask taskP ->
        tmfp (P.PTAV AVTPTask) /\ pure (D.text $ Task.taskPToString taskP)
    RelTime rel timeRec ->
        let relText =
                case rel of
                    CT.RMoreThan -> ">"
                    CT.REqual -> "="
                    CT.RLessThan -> "<"
        in tmfp (P.PTAV AVTRelTime) /\ pure (D.text relText <> D.space <> orgTime timeRec)
    RelInt rel int ->
        tmfp (P.PTAV AVTRelInt) /\ pure (D.text (CT.encodeRel rel) <> D.space <> D.text (show int))
    RelNum rel num ->
        tmfp (P.PTAV AVTRelNum) /\ pure (D.text (CT.encodeRel rel) <> D.space <> D.text (show num))
    PBoolean bool ->
        tmfp (P.PTAV AVTPBoolean) /\ pure (D.text $ if bool then "true" else "false")
    PYear year ->
        tmfp (P.PTAV AVTPYear) /\ pure (D.text $ show year)
    PID id ->
        tmfp (P.PTAV AVTPID) /\ pure (D.text $ show id)
    ToGetIX { got, doing, total } ->
        tmfp (P.PTAV AVTToGetIX) /\ pure (D.text $ show got <> " " <> show doing <> " " <> show total)
    ToGetNX { got, doing, total } ->
        tmfp (P.PTAV AVTToGetNX) /\ pure (D.text $ show got <> " " <> show doing <> " " <> show total)
    ToGetMI { min, got, max } ->
        tmfp (P.PTAV AVTToGetMI) /\ pure (D.text $ show min <> " " <> show got <> " " <> show max)
    ToGetMN { min, got, max } ->
        tmfp (P.PTAV AVTToGetMN) /\ pure (D.text $ show min <> " " <> show got <> " " <> show max)
    ToGetMIX { min, got, doing, max } ->
        tmfp (P.PTAV AVTToGetMIX) /\ pure (D.text $ show min <> " " <> show got <> " " <> show doing <> " " <> show max)
    ToGetMNX { min, got, doing, max } ->
        tmfp (P.PTAV AVTToGetMNX) /\ pure (D.text $ show min <> " " <> show got <> " " <> show doing <> " " <> show max)
    OnDateTime sdate timeRec ->
        tmfp (P.PTAV AVTOnDateTime) /\ pure (orgDateTime sdate timeRec)
    TimeRange { from, to } ->
        tmfp (P.PTAV AVTTimeRange) /\ pure (orgTime from <> D.text "--" <> orgTime to)
    DateRange { from, to } ->
        tmfp (P.PTAV AVTDateRange) /\ pure ((orgDate $ CT.dateToRec from) <> D.text "--" <> (orgDate $ CT.dateToRec to))
    DateTimeRange { from, to } ->
        tmfp (P.PTAV AVTDateTimeRange) /\ pure (orgDateTime from.date from.time <> D.text "--" <> orgDateTime to.date to.time)
    PPath path ->
        tmfp (P.PTAV AVTPPath) /\ pure (D.text $ MbW.toStringSep "::" path)
    Tags tags ->
        tmfp (P.PTAV AVTTags) /\ pure (D.text $ String.joinWith "," $ MbW.toStringSep "::" <$> tags)
    PRawTags (RawTags rawTags) ->
        tmfp (P.PTAV AVTPRawTags) /\ pure (D.text $ String.joinWith "," $ rawTagStr <$> rawTags)
    PColor color ->
        tmfp (P.PTAV AVTColor) /\ pure (D.text $ WColor.toHex color)
    PRating rating ->
        tmfp (P.PTAV AVTPRating) /\ pure (D.text $ show (Rating.toNumber rating) <> " " <> show (Rating.maxValue rating))
    PPriority priority ->
        tmfp (P.PTAV AVTPPriority) /\ pure (D.text $ Priority.priorityChar priority)
    Error err ->
        tmfp (P.PTAV AVTError) /\ _textLines err
    where
        orgDateTime sdate timeRec = (orgDate $ CT.dateToRec sdate) <> D.text "@" <> orgTime timeRec
        rawTagStr (RawTag { id, content }) =
            String.joinWith "::" (NEA.toArray id) <> " // " <> String.joinWith "::" (NEA.toArray content)


_levelsDocLines :: Levels -> TriMarker /\ NonEmptyArray (Doc Unit)
_levelsDocLines = case _ of
    LevelsI { reached, levels } ->
        tmfp P.PTLevelsI /\
        let
            levelStr { date, maximum, name } =
                mbDateStr date <> D.text (show maximum) <> D.space <> D.text name
        in NEA.cons' (D.text $ show reached) $ levelStr <$> levels
    LevelsN { reached, levels } ->
        tmfp P.PTLevelsN /\
        let
            levelStr { date, maximum, name } =
                mbDateStr date <> D.text (show maximum) <> D.space <> D.text name
        in NEA.cons' (D.text $ show reached) $ levelStr <$> levels
    LevelsS { reached, levels } ->
        tmfp P.PTLevelsS /\
        let
            levelStr { gives, date } =
                mbDateStr date <> D.text gives
        in NEA.cons' (D.text $ show reached) $ levelStr <$> levels
    LevelsE levelsE ->
        tmfp P.PTLevelsE /\
        pure (D.text $ show levelsE.reached <> " " <> show levelsE.total)
    LevelsP { levels } ->
        tmfp P.PTLevelsP /\
        let
            levelStr { name, proc, date, endDate } =
                mbDateStr date <> mbEndDateStr endDate <> (D.text $ Task.taskPToString proc) <> D.space <> D.text name
        in NEA.cons' (D.text $ show $ Array.length levels) $ levelStr <$> levels
    LevelsC cRec ->
        tmfp P.PTLevelsC /\ (
        pure $ D.text (show cRec.levelReached) <> D.space
            <> D.text (show cRec.totalLevels) <> D.space
            <> D.text (show cRec.reachedAtCurrent) <> D.space
            <> D.text (show cRec.maximumAtCurrent) <> case cRec.date of
                Just dateRec -> D.space <> orgDate dateRec
                Nothing -> mempty
        )
        {-
        [ "LEVELSC_REACHED" /\ D.text (show levelsC.levelReached)
        , "LEVELSC_CURRENT" /\ D.text (show levelsC.reachedAtCurrent)
        , "LEVELSC_TOTAL" /\ D.text (show levelsC.totalLevels)
        , "LEVELSC_MAXCURRENT" /\ D.text (show levelsC.maximumAtCurrent)
        ]
        -}
    LevelsO { reached, levels } ->
        tmfp P.PTLevelsO /\
        let
            levelStr { date, mbMaximum, name } =
                mbDateStr date <> mbIntStr mbMaximum <> D.text name
        in NEA.cons' (D.text $ show reached) $ levelStr <$> levels
    where
        mbDateStr :: Maybe CT.SDateRec -> Doc Unit
        mbDateStr = maybeSpaced orgDate
        mbEndDateStr :: Maybe CT.SDateRec -> Doc Unit
        mbEndDateStr = maybeSpaced \date -> D.text "--" <> D.space <> orgDate date
        mbIntStr :: Maybe Int -> Doc Unit
        mbIntStr = mbShowableStr
        mbShowableStr :: forall x. Show x => Maybe x -> Doc Unit
        mbShowableStr = maybeSpaced (D.text <<< show)
        maybeSpaced :: forall a. (a -> Doc Unit) -> Maybe a -> Doc Unit
        maybeSpaced toDoc = case _ of
            Just value -> toDoc value <> D.space
            Nothing -> mempty


_progressDocLines :: Progress -> TriMarker /\ NonEmptyArray (Doc Unit)
_progressDocLines = case _ of
    AV aval -> _atomicDocLines aval
    LS levels -> _levelsDocLines levels


_decoratorDocLines :: D.Decorator -> TriMarker /\ NonEmptyArray (Doc Unit)
_decoratorDocLines =
    case _ of
        D.PRating rating ->
            tmf D.KRating /\ (pure $ D.text $ show (Rating.toNumber rating) <> " " <> show (Rating.maxValue rating))
        D.PPriority priority ->
            tmf D.KPriority /\ (pure $ D.text $ Priority.priorityChar priority)
        D.PTask task ->
            tmf D.KTask /\ (pure $ D.text $ Task.taskPToString task)
        D.SProgress p ->
            _progressDocLines p
        D.SEarnedAt ea ->
            tmf D.KEarnedAt /\ (pure $ orgDate $ CT.dateToRec ea)
        D.SDescription desc ->
            tmf D.KDescription /\ _textLines (unwrap desc)
        D.SReference path ->
            tmf D.KReference /\ (pure $ convertPath path)
        D.SJoinReference path ->
            tmf D.KJoinReference /\ (pure $ convertPath path)


_tabValKeyOf :: AtomicValue -> TV.TabValTypeKey
_tabValKeyOf = TV.typeKeyOf


_tabularDocLines :: AtomicValue -> NonEmptyArray (Doc Unit)
_tabularDocLines = case _ of
    AV.PText text  -> _textLines (unwrap text)
    AV.PInt i        -> pure $ D.text $ show i
    AV.PNumber n     -> pure $ D.text $ show n
    AV.PID id        -> pure $ D.text $ show id
    AV.PYear year    -> pure $ D.text $ show year
    AV.OnTime timeRec -> pure $ orgTime timeRec
    AV.PBoolean bool -> pure $ D.text $ if bool then "true" else "false"
    AV.OnDate sdate   -> pure $ orgDate $ CT.dateToRec sdate
    AV.OnDateTime sdate timeRec -> pure $ (orgDate $ CT.dateToRec sdate) <> D.text "@" <> (orgTime timeRec)
    AV.TimeRange { from, to } -> pure $ (orgTime from) <> D.text "--" <> (orgTime to)
    AV.DateRange { from, to } -> pure $ (orgDate $ CT.dateToRec from) <> D.text "--" <> (orgDate $ CT.dateToRec to)
    AV.DateTimeRange { from, to } -> pure $ (orgDate $ CT.dateToRec from.date) <> D.text "@" <> (orgTime from.time) <> D.text "--" <> (orgDate $ CT.dateToRec to.date) <> D.text "@" <> (orgTime to.time)
    AV.PRawTags rawTags -> pure $ joinWith (D.text ",") $ convertTagToDocLine <$> unwrap rawTags
    aval -> Tuple.snd $ _decoratorDocLines $ TV.toDecorator aval