module Report.Convert.Smos.Import where

import Prelude

import Report.Markup (RepMarkup(..), toPlainText)

import Foreign (Foreign, F)

import Data.Maybe (Maybe(..), maybe, fromMaybe, isNothing, isJust)
import Data.Array as Array
import Data.Either (Either)
import Data.Bifunctor (bimap)
import Data.Newtype (unwrap)
import Data.Tuple.Nested ((/\), type (/\))
import Data.String (toUpper, take, drop) as String
import Data.String.Common (split, joinWith) as String
import Data.String (Pattern(..), length) as String
import Data.Int (fromString) as Int

import Foreign.Object as Object

import Unsafe.Coerce (unsafeCoerce)
import Control.Monad.Except (runExcept)

import Data.Argonaut.Core (Json)
import Yoga.JSON (E, readImpl)
import Data.YAML.Foreign.Decode (parseYAMLToJson)

import Report (Report)
import Report (build) as Report
import Report.GroupPath (pathFromArray) as GP
import Report.Decorator (fromArray') as Decorators
import Report.Decorator (Decorator(..)) as Dec
import Report.Decorators.Tags (Tags(..))
import Report.Decorators.Stats (Stats(..)) as Stats
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Progress (Progress(..))
import Report.Decorators.Tabular.Logbook (Logbook(..))
import Report.Tabular (Tabular, empty, fromArray') as Tabular
import Report.Decorators.Tabular.TabularValue as TV
import Report.Convert.Rep.Import.Parser as Parser
import Report.Convert.Types (ImportError(..))
import Report.Convert.Generic
import Report.Core (SDate(..), monthFromInt, dateToRec) as CT

import Report.Impl.Subject (Subject(..), SubjectId(..)) as Impl
import Report.Group (Group(..))
import Report.Impl.Group as Impl
import Report.Impl.Item (Item(..)) as Impl

import Report.Convert.Smos.Types
import Report.Convert.Org.Tabular (tabularFromProperties, tabularEntriesFromProperties) as OrgTabular


-- | the property of the top-level entries which are the subjects
subjectIdProperty :: String
subjectIdProperty = "id"


fromSmos :: forall @x @subj_id @subj_tag @item_tag subj group item
     . ToImport subj_id subj_tag item_tag subj group item x
    => String
    -> Either ImportError (Report subj group item)
fromSmos yamlStr =
    ( parseYAMLToJson yamlStr
        >>= \json -> (readImpl (unsafeCoerce json :: Foreign) :: F SmosFile)
    )
    # runExcept
    # bimap FromJson
        ( \(SmosFile { value: forest }) ->
            let
                -- the top-level entries with the `id` property are the subjects, the other trees go to the default subject
                subjectTrees = Array.filter (isSubjectTree >>> isJust) forest
                otherTrees = Array.filter (isSubjectTree >>> isNothing) forest
                defaultSubject =
                    if Array.null otherTrees && not (Array.null subjectTrees) then []
                    else [ collectSubject 0 (RepMarkup "Smos") Nothing Tabular.empty otherTrees ]
                subjects =
                    Array.mapWithIndex
                        (\idx (SmosTree { entry : SmosEntry e, forest : mbChildren }) ->
                            collectSubject (idx + Array.length defaultSubject) (RepMarkup e.header)
                                (isSubjectTree (SmosTree { entry : SmosEntry e, forest : mbChildren }) <#> Impl.SubjectId)
                                (maybe Tabular.empty OrgTabular.tabularFromProperties e.properties)
                                (fromMaybe [] mbChildren)
                        )
                        subjectTrees
            in Report.build $ Array.catMaybes $ defaultSubject <> subjects
        )
    where
        isSubjectTree :: SmosTree -> Maybe String
        isSubjectTree (SmosTree { entry : SmosEntry e }) = e.properties >>= Object.lookup subjectIdProperty

        collectSubject :: Int -> RepMarkup -> Maybe Impl.SubjectId -> Tabular.Tabular TV.TabularValue -> Array SmosTree -> Maybe (subj /\ Array (group /\ Array item))
        collectSubject idx name mbId tabular forest =
            convertSubjectId @subj_id @subj_tag @item_tag @subj @group @item @x idx (toPlainText name) mbId
            >>= \subjId ->
            convertSubject   @subj_id @subj_tag @item_tag @subj @group @item @x
                    (Impl.Subject
                        { id     : subjId
                        , name   : name
                        , stats  : Stats.SYetUnknown
                        , tabular: tabular
                        , tags   : []
                        })
                    <#> (_ /\ collectForest [] forest)

        collectForest :: Array String -> Array SmosTree -> Array (group /\ Array item)
        collectForest parentPath trees =
            let branches  = Array.filter (not <<< isLeafTree) trees
                topLeaves = if Array.null parentPath then Array.filter isLeafTree trees else []
                rootResult =
                    if Array.null topLeaves then []
                    else
                        let
                            group =
                                Group
                                    { path: GP.pathFromArray ["_root"]
                                    , title: RepMarkup "_root"
                                    , stats: Stats.SYetUnknown, tabular: Tabular.empty
                                    }
                        in
                        maybe [] pure
                         $ flip (/\) (Array.catMaybes $ collectItem <$> topLeaves)
                        <$> convertGroup @subj_id @subj_tag @item_tag @subj @group @item @x group
            in rootResult <> Array.concatMap (collectBranch parentPath) branches

        collectBranch :: Array String -> SmosTree -> Array (group /\ Array item)
        collectBranch parentPath (SmosTree { entry: SmosEntry e, forest: mbChildren }) =
            let myPath   = parentPath <> [ toPlainText $ RepMarkup e.header ]
                children = fromMaybe [] mbChildren
                leaves   = Array.filter isLeafTree children
                branches = Array.filter (not <<< isLeafTree) children
            in Array.catMaybes
                [ convertGroup @subj_id @subj_tag @item_tag @subj @group @item @x
                      (Group { path: GP.pathFromArray myPath, title: RepMarkup e.header, stats: Stats.SYetUnknown, tabular: maybe Tabular.empty OrgTabular.tabularFromProperties e.properties })
                      <#> \g -> g /\ Array.catMaybes (collectItem <$> leaves)
                ]
              <> Array.concatMap (collectBranch myPath) branches

        collectItem :: SmosTree -> Maybe item
        collectItem (SmosTree { entry: SmosEntry e }) =
            let mbFirst    = e.stateHistory >>= Array.head <#> \(SmosStateEntry se) -> se
                mbTask     = mbFirst >>= _.state >>= smosStateToTask
                mbEarnedAt = mbFirst >>= \se -> parseSmosTime se.time
                decorators = Decorators.fromArray' $ Array.catMaybes
                    [ mbTask     <#> Dec.PTask
                    , mbEarnedAt <#> Dec.SEarnedAt
                    , e.contents <#> RepMarkup >>> Dec.SDescription
                    ]
                timestamps = fromMaybe Object.empty e.timestamps
                tsEntries = Array.mapMaybe
                    (\k -> smosTimestampToTabular k $ fromMaybe "" $ Object.lookup k timestamps)
                    (Object.keys timestamps)
                lbEntry   = smosLogbookToTabular      $ fromMaybe [] e.logbook
                shEntry   = smosStateHistoryToTabular $ fromMaybe [] e.stateHistory
                tabular   = Tabular.fromArray' $ tsEntries <> Array.catMaybes [ lbEntry, shEntry ] <> maybe [] OrgTabular.tabularEntriesFromProperties e.properties
                rawTags   = Array.catMaybes $ Parser.parseTag <$> fromMaybe [] e.tags
            in convertItem @subj_id @subj_tag @item_tag @subj @group @item @x $
                Impl.Item
                    { title      : RepMarkup e.header
                    , decorators : decorators
                    , tabular    : tabular
                    , tags       :
                        Tags
                         $ Array.catMaybes
                         $ convertItemTag @subj_id @subj_tag @item_tag @subj @group @item @x
                        <$> rawTags
                    }


smosStateToTask :: String -> Maybe TaskP
smosStateToTask s = case String.toUpper s of
    "TODO"      -> Just TTodo
    "DONE"      -> Just TDone
    "STARTED"   -> Just TDoing
    "DOING"     -> Just TDoing
    "WAITING"   -> Just TWait
    "WAIT"      -> Just TWait
    "CANCELLED" -> Just TCanceled
    "CANCELED"  -> Just TCanceled
    "NEXT"      -> Just TNow
    "NOW"       -> Just TNow
    "LATER"     -> Just TLater
    _           -> Nothing


smosTimestampToTabular
    :: String
    -> String
    -> Maybe { key :: String, label :: String, value :: TV.TabularValue }
smosTimestampToTabular key value =
    let tabKey = String.toUpper key
    in parseOrgDate value <#> \d ->
        { key   : tabKey
        , label : tabKey
        , value : TV.date d
        }


smosLogbookToTabular
    :: Array SmosLogbookEntry
    -> Maybe { key :: String, label :: String, value :: TV.TabularValue }
smosLogbookToTabular [] = Nothing
smosLogbookToTabular entries =
    let logEntries = Array.mapWithIndex toEntry entries
    in Just { key: "logbook", label: "Logbook", value: TV.logbook (Logbook logEntries) }
    where
        toEntry idx (SmosLogbookEntry { start, end }) =
            { name  : "entry-" <> show (idx + 1)
            , task  : if isNothing end then TDoing else TDone
            , start : parseSmosTime start <#> CT.dateToRec
            , end   : end >>= parseSmosTime <#> CT.dateToRec
            }


smosStateHistoryToTabular
    :: Array SmosStateEntry
    -> Maybe { key :: String, label :: String, value :: TV.TabularValue }
smosStateHistoryToTabular [] = Nothing
smosStateHistoryToTabular entries =
    let logEntries = Array.mapWithIndex toEntry entries
    in Just { key: "state-history", label: "State History", value: TV.logbook (Logbook logEntries) }
    where
        toEntry idx (SmosStateEntry { state, time }) =
            { name  : "state-" <> show (idx + 1)
            , task  : fromMaybe TTodo (state >>= smosStateToTask)
            , start : parseSmosTime time <#> CT.dateToRec
            , end   : Nothing
            }


parseSmosTime :: String -> Maybe CT.SDate
parseSmosTime = parseOrgDate <<< String.take 10


parseOrgDate :: String -> Maybe CT.SDate
parseOrgDate str =
    let s0 = if String.take 1 str == "<" then String.drop 1 str else str
        s1 = let n = String.length s0
             in  if String.take 1 (String.drop (n - 1) s0) == ">" then String.take (n - 1) s0 else s0
    in case String.split (String.Pattern "-") s1 of
        [ yearS, monS, dayS ] ->
            (\year mon day -> CT.SDate { day, month: CT.monthFromInt mon, year })
                <$> Int.fromString yearS
                <*> Int.fromString monS
                <*> Int.fromString dayS
        _ -> Nothing
