module Report.Convert.Smos.Export where

import Prelude

import Foreign (Foreign, F)
import Control.Monad.Except (runExcept)

import Data.Maybe (Maybe(..), fromMaybe, maybe, isNothing)
import Data.Either (either)
import Data.Tuple (Tuple(..))
import Data.Tuple (snd) as Tuple
import Data.Tuple.Nested ((/\), type (/\))
import Data.String (joinWith) as String
import Data.Array as Array
import Data.Array ((:))
import Data.Array.NonEmpty (head) as NEA
import Data.Newtype (unwrap)
import Data.Map (Map)
import Data.Map as Map

import Foreign.Object as Object

import Yoga.JSON (class ReadForeign, readImpl)

import Report (Report)
import Report.Core as CT
import Report.Group (Group(..))
import Report.GroupPath as GroupPath
import Report.Convert.Types
import Report.Convert.Generic (class ToExport, IncludeRule, ExportHooks, SubjectWithOrigins, toExportWithOrigins, noHooks, nestByPath) as Report
import Report.Convert.Smos.Types (SmosEntry(..), SmosLogbookEntry(..), SmosStateEntry(..))
import Report.Chain as Chain
import Report.Convert.Text.Decorators.Tags as CT

import Report.AtomicValue (AtomicValue(..), AtomicValueTag(..))
import Report.Decorator (Key(..), Decorator(..), encodeKey) as D
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Tags (RawTag)
import Report.Decorators.Progress (Progress(..), PTValueTag(..), Levels(..), _vtagTo) as P
import Report.AtomicValue as AV
import Report.Decorators.Tabular.TabularValue as TV
import Report.Decorators.Tabular.Logbook (LogbookEntry, entries) as Logbook
import Report.Tabular (items, Item(..)) as Tabular
import Report.Convert.Org.Tabular (atomicPropertyLines, tabularPropertyName) as OrgTabular

import Yoga.Tree (Tree)
import Yoga.Tree.Extended (node, leaf, break, value, children) as Tree

import Data.YAML.Foreign.Encode (YValue, class ToYAML, toYAML, printYAML, object)


newtype AsYaml = AsYaml YValue

instance ToYAML AsYaml where
    toYAML (AsYaml v) = v


yv :: YValue -> YValue
yv = identity


type SmosHooks subj group item = Report.ExportHooks subj group item (Tree SmosEntry) (Tree SmosEntry) SmosEntry


toSmos
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toSmos =
    toSmosWith @x @subj_id @subj_tag @item_tag Report.noHooks


{-| Every subject and group is a tree of entries and every item is an entry, all the subjects are in the same file,
    as the top-level entries with the `id` property (see `Report.Convert.Smos.Import`), except the only subject
    which has nothing but its `id`, then its groups are at the top level; the hooks receive them as they were converted and return what is actually written. The groups are nested by their paths,
    the hooks of the nested groups and of the items are called before the hook of their group. |-}
toSmosWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => SmosHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toSmosWith hooks inclRule =
    Report.toExportWithOrigins @x @subj_id @subj_tag @item_tag inclRule
        >>> map subjectTree
        >>> withoutSoleSubject
        >>> printSmosForest
    where
        -- the only subject with nothing but its `id` is not written, so that the plain `.smos` files stay as they were
        withoutSoleSubject :: Array (Tree SmosEntry) -> Array (Tree SmosEntry)
        withoutSoleSubject = case _ of
            [ soleSubject ] | onlyHasId (Tree.value soleSubject) -> Tree.children soleSubject
            subjects -> subjects
        onlyHasId (SmosEntry entry) =
            (Object.keys <$> entry.properties) == Just [ "id" ]
            && isNothing entry.contents && isNothing entry.timestamps && isNothing entry.stateHistory
            && isNothing entry.tags && isNothing entry.logbook

        subjectTree :: Report.SubjectWithOrigins subj group item -> Tree SmosEntry
        subjectTree { subject : subj /\ subject, groups } =
            hooks.subject subj
                $ Tree.node (subjectEntry subject)
                $ groupTree
                <$> Report.nestByPath (_.group >>> Tuple.snd >>> unwrap >>> _.path >>> GroupPath.pathToArray) groups

        subjectEntry :: Subject -> SmosEntry
        subjectEntry subject =
            let subjectRec = unwrap subject
                properties = Array.mapMaybe tabularToProperty subjectRec.tabulars
            in SmosEntry
                { header       : unwrap subjectRec.name
                , contents     : Nothing
                , timestamps   : Nothing
                , properties   : Just $ Object.fromFoldable $ Tuple "id" (unwrap subjectRec.id) : properties
                , stateHistory : Nothing
                , tags         : Nothing
                , logbook      : Nothing
                }

        groupTree :: Tree { group :: group /\ Group, items :: Array (item /\ ItemRec) } -> Tree SmosEntry
        groupTree =
            Tree.break \{ group : grp /\ group, items } subgroups ->
                hooks.group grp
                    $ Tree.node (groupEntry group)
                    $  ((\(item /\ itemRec) -> Tree.leaf $ hooks.item item $ itemEntry itemRec) <$> items)
                    <> (groupTree <$> subgroups)

        groupEntry :: Group -> SmosEntry
        groupEntry (Group grpRec) =
            let tabulars = tabularRec <$> Tabular.items grpRec.tabular
                -- the values which were not written as timestamps
                properties = Array.mapMaybe tabularToProperty $ Array.filter (tabularToTimestamp >>> isNothing) tabulars
            in SmosEntry
                { header       : unwrap grpRec.title
                , contents     : Nothing
                , timestamps   : nonEmptyObject $ tabularTimestamps tabulars
                , properties   : Just $ Object.fromFoldable $ Tuple "path" (GroupPath.encode grpRec.path) : properties
                , stateHistory : nonEmpty $ tabularStateHistory tabulars
                , tags         : Nothing
                , logbook      : nonEmpty $ tabularLogbook tabulars
                }

        tabularRec :: Tabular.Item TV.TabularValue -> TabularRec
        tabularRec (Tabular.Item { key, label, value }) = { tkey : key, tlabel : label, value }

        -- | only the atomic values are written to properties, with the same names and values as in `.org`,
        -- | but only the first line of the multi-line ones, see `Report.Convert.Org.Tabular`
        tabularToProperty :: TabularRec -> Maybe (Tuple String String)
        tabularToProperty { tkey, value } = case value of
            TV.TVAtomic aval ->
                Just $ Tuple (OrgTabular.tabularPropertyName tkey) (NEA.head $ OrgTabular.atomicPropertyLines aval)
            _ -> Nothing

        itemEntry :: ItemRec -> SmosEntry
        itemEntry itemRec =
            let tagStrs       = (Chain.toString <<< CT.loadRawId) <$> unwrap itemRec.tags
                mbDescription = findDecorator @D.Decorator itemRec.decorators "DESC"
            in SmosEntry
                { header       : unwrap itemRec.title
                , contents     : case mbDescription of
                    Just (D.SDescription desc) -> Just $ unwrap desc
                    _                          -> Nothing
                , timestamps   : nonEmptyObject $ tabularTimestamps itemRec.tabulars
                -- the values which were not written as timestamps
                , properties   : nonEmptyObject $ Object.fromFoldable $ Array.mapMaybe tabularToProperty $ Array.filter (tabularToTimestamp >>> isNothing) itemRec.tabulars
                , stateHistory : nonEmpty $ itemStateHistory itemRec
                , tags         : nonEmpty tagStrs
                , logbook      : nonEmpty $ tabularLogbook itemRec.tabulars
                }

        nonEmpty :: forall a. Array a -> Maybe (Array a)
        nonEmpty arr = if Array.null arr then Nothing else Just arr

        nonEmptyObject :: forall a. Object.Object a -> Maybe (Object.Object a)
        nonEmptyObject obj = if Object.isEmpty obj then Nothing else Just obj

        tabularLogbook :: Array TabularRec -> Array SmosLogbookEntry
        tabularLogbook tabulars =
            case Array.find (\{ tkey } -> tkey == "logbook") tabulars of
                Just { value: TV.TVLogbook logbook } ->
                    logbookEntry <$> Logbook.entries logbook
                _ -> []

        logbookEntry :: Logbook.LogbookEntry -> SmosLogbookEntry
        logbookEntry { start, end } =
            SmosLogbookEntry
                { start : maybe "1970-01-01 00:00:00.000" (smosTime <<< CT.dateFromRec) start
                , end   : smosTime <<< CT.dateFromRec <$> end
                }

        tabularStateHistory :: Array TabularRec -> Array SmosStateEntry
        tabularStateHistory tabulars =
            case Array.find (\{ tkey } -> tkey == "state-history") tabulars of
                Just { value: TV.TVLogbook logbook } -> stateEntry <$> Logbook.entries logbook
                _ -> []

        itemStateHistory :: ItemRec -> Array SmosStateEntry
        itemStateHistory itemRec =
            let fromTabular = tabularStateHistory itemRec.tabulars
            in if not (Array.null fromTabular) then fromTabular
               else
                   let mbTask     = findDecorator @D.Decorator itemRec.decorators $ D.encodeKey D.KTask
                       mbEarnedAt = findDecorator @D.Decorator itemRec.decorators $ D.encodeKey D.KEarnedAt
                       timeStr = case mbEarnedAt of
                           Just (D.SEarnedAt sdate) -> smosTime sdate
                           _                        -> "1970-01-01 00:00:00.000"
                       mbProgTaskP = Array.findMap
                           (\ptag ->
                               findDecorator @D.Decorator itemRec.decorators (D.encodeKey (D.KProgress (P._vtagTo ptag)))
                                   >>= case _ of
                                       D.SProgress (P.AV aval) -> atomicToSmosState aval
                                       _                       -> Nothing
                           )
                           $ map P.PTAV
                           $
                           [ AVTPTask, AVTToComplete, AVTToGetI, AVTToGetN
                           , AVTPercentI, AVTPercentN, AVTPercentSign
                           ]
                       mbTaskP = case mbTask of
                           Just (D.PTask t) -> Just t
                           _                -> mbProgTaskP
                   in case mbTaskP of
                       Just taskP ->
                           [ SmosStateEntry { state : Just $ taskToSmosState taskP, time : timeStr } ]
                       Nothing -> []

        stateEntry :: Logbook.LogbookEntry -> SmosStateEntry
        stateEntry { task, start } =
            SmosStateEntry
                { state : Just $ taskToSmosState task
                , time  : maybe "1970-01-01 00:00:00.000" (smosTime <<< CT.dateFromRec) start
                }

        tabularTimestamps :: Array TabularRec -> Object.Object String
        tabularTimestamps tabulars =
            tabulars
                # Array.mapMaybe tabularToTimestamp
                # Object.fromFoldable

        tabularToTimestamp :: TabularRec -> Maybe (Tuple String String)
        tabularToTimestamp { tkey, value } =
            let smosKey = case tkey of
                    "scheduled" -> Just "SCHEDULED"
                    "deadline"  -> Just "DEADLINE"
                    "begin"     -> Just "BEGIN"
                    "end"       -> Just "END"
                    "canceled"  -> Just "CANCELED"
                    "SCHEDULED" -> Just "SCHEDULED"
                    "DEADLINE"  -> Just "DEADLINE"
                    "BEGIN"     -> Just "BEGIN"
                    "END"       -> Just "END"
                    "CANCELED"  -> Just "CANCELED"
                    _           -> Nothing
                mbValStr = case value of
                    TV.TVAtomic (AV.OnDate sdate)         -> Just $ orgDate sdate
                    TV.TVAtomic (AV.OnDateTime sdate _)   -> Just $ orgDate sdate
                    TV.TVAtomic (AV.DateRange { from }) -> Just $ orgDate from
                    _                                     -> Nothing
            in do
                k <- smosKey
                v <- mbValStr
                pure $ Tuple k v


printSmosForest :: Array (Tree SmosEntry) -> String
printSmosForest forest =
    printYAML $ AsYaml $ object
        [ Tuple "version" (toYAML (2 :: Int))
        , Tuple "value"   (toYAML $ AsYaml <$> smosTreeYV <$> forest)
        ]


smosTreeYV :: Tree SmosEntry -> YValue
smosTreeYV =
    Tree.break \entry -> case _ of
        [] -> object [ Tuple "entry" (smosEntryYV entry) ]
        forest -> object [ Tuple "entry" (smosEntryYV entry), Tuple "forest" (toYAML $ AsYaml <$> smosTreeYV <$> forest) ]


smosEntryYV :: SmosEntry -> YValue
smosEntryYV (SmosEntry entry) =
    object $ Array.catMaybes
        [ Just $ Tuple "header" (toYAML entry.header)
        , entry.contents     <#> \contents -> Tuple "contents" (toYAML contents)
        , entry.logbook      <#> \logbook -> Tuple "logbook" (toYAML $ AsYaml <$> logbookEntryYV <$> logbook)
        , entry.stateHistory <#> \history -> Tuple "state-history" (toYAML $ AsYaml <$> stateEntryYV <$> history)
        , entry.timestamps   <#> \timestamps -> Tuple "timestamps" (toYAML $ objectToMap timestamps)
        , entry.tags         <#> \tags -> Tuple "tags" (toYAML tags)
        , entry.properties   <#> \properties -> Tuple "properties" (toYAML $ objectToMap properties)
        ]
    where
        objectToMap :: Object.Object String -> Map String String
        objectToMap = Map.fromFoldable <<< (Object.toUnfoldable :: _ -> Array _)
        logbookEntryYV (SmosLogbookEntry { start, end }) =
            object $ Array.catMaybes
                [ end <#> \endStr -> Tuple "end" (toYAML endStr)
                , Just $ Tuple "start" (toYAML start)
                ]
        stateEntryYV (SmosStateEntry { state, time }) =
            object $ Array.catMaybes
                [ state <#> \stateStr -> Tuple "state" (toYAML stateStr)
                , Just $ Tuple "time" (toYAML time)
                ]


findDecorator :: forall @t. ReadForeign t => Array DecoratorRec -> String -> Maybe t
findDecorator decorators mkey =
    Array.findMap
        (\{ mkey: k, fvalue } ->
            if k == mkey
                then (readImpl fvalue :: F t) # runExcept # either (const Nothing) Just
                else Nothing
        )
        decorators


taskToSmosState :: TaskP -> String
taskToSmosState = case _ of
    TTodo     -> "TODO"
    TDone     -> "DONE"
    TDoing    -> "STARTED"
    TWait     -> "WAITING"
    TCanceled -> "CANCELLED"
    TNow      -> "NEXT"
    TLater    -> "LATER"


atomicToSmosState :: AtomicValue -> Maybe TaskP
atomicToSmosState = case _ of
    PTask taskP              -> Just taskP
    ToComplete { done }      -> Just $ if done then TDone else TTodo
    ToGetI { got, total }    -> Just $ if got >= total && total > 0   then TDone else if got > 0   then TDoing else TTodo
    ToGetN { got, total }    -> Just $ if got >= total && total > 0.0 then TDone else if got > 0.0 then TDoing else TTodo
    PercentI n               -> Just $ if n >= 100                    then TDone else if n > 0     then TDoing else TTodo
    PercentN n               -> Just $ if n >= 1.0                    then TDone else if n > 0.0   then TDoing else TTodo
    PercentSign { sign, pct } -> Just $ if sign >= 0 && pct >= 1.0   then TDone else if pct > 0.0 then TDoing else TTodo
    _                          -> Nothing


smosTime :: CT.SDate -> String
smosTime (CT.SDate { day, month, year }) =
       show year
    <> "-" <> CT.toLeadingZero (CT.monthToInt month)
    <> "-" <> CT.toLeadingZero day
    <> " 00:00:00.000"


orgDate :: CT.SDate -> String
orgDate (CT.SDate { day, month, year }) =
       "<" <> show year
    <> "-" <> CT.toLeadingZero (CT.monthToInt month)
    <> "-" <> CT.toLeadingZero day
    <> ">"
