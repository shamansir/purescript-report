module Report.Convert.Text.Export where

import Prelude


import Prelude

import Foreign (Foreign, F)
import Control.Monad.Except (runExcept)

import Data.Maybe (Maybe(..), maybe, fromMaybe, isJust)
import Data.Either (either)
import Data.Tuple.Nested ((/\), type (/\))
import Data.Tuple (uncurry) as Tuple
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
import Report.Decorators.Stats (Stats)
import Report.Decorators.Stats as Stats
import Report.GroupPath (GroupPath)
import Report.GroupPath as GroupPath
import Report.Chain as MbW
import Report.Class (class IsGroup, class IsItem, class IsSubject, class IsTag, tagContent)
import Report.Convert.Keyed (class EncodableKey, decodeKey)
import Report.Convert.Types
import Report.Convert.Generic (class ToExport, toExport, IncludeRule) as Report

import Report.Decorator (Key(..), Decorator(..)) as D
import Report.AtomicValue (AtomicValue(..))
import Report.Decorators.Progress (Progress(..), PValueTag(..), Levels(..))
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Tags (Tags, RawTag, RawTags(..))
import Report.Decorators.Progress (Progress(..)) as P
import Report.Tabular (Tabular)
import Report.Tabular (findV, Item(..), items) as Tabular
import Report.Decorators.Rating as Rating
import Report.Decorators.Priority as Priority
import Report.Decorators.Task as Task
import Report.AtomicValue as AV
import Report.Decorators.Tabular.TabularValue as TV
import Report.Decorators.Tabular.Logbook (entries) as Logbook

import Report.Convert.Dhall.Export as DH

import Dodo
import Dodo as D


{-
data Style
    = Tree
    | Flow


type Config = { style :: Style, indent :: String }
-}


type Config =
    { renderTabulars :: Boolean
    }


defaultConfig =
    { renderTabulars: true
    } :: Config


toText
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toText = toTextWith @x @subj_id @subj_tag @item_tag defaultConfig


toTextWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Config
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toTextWith cfg inclRule =
    Report.toExport @x @subj_id @subj_tag @item_tag inclRule
        >>> unwrap
        >>> _.subjects
        >>> map (unwrap >>> convertSubject)
        >>> D.lines
        >>> D.print D.plainText D.fourSpaces
        -- >>> Array.intersperse (pure "\n\n\n")
        -- >>> Array.concat
        -- >>> String.joinWith "\n"
    where
        -- mbTrackedAt tabular = Array.find (_.tkey >>> (_ == "trackedAt")) tabular <#> _.value >>= case _ of
        --     TV.TVAtomic (AV.OnDate sdate) -> Just $ CT.dateToRec sdate
        --     TV.TVAtomic ((OnDate sdate)) -> Just $ CT.dateToRec sdate
        --     _ -> Nothing
        -- mbPlaytime tabular = Tabular.findV "playtime" tabular >>= case _ of
        --     AV.OnTime timeRec -> Just timeRec
        --     _ -> Nothing

        convertSubject :: { subject :: Subject, groups :: Array { group :: Group, items :: Array ItemRec } } -> Doc Unit
        convertSubject { subject, groups } =
            let subjectRec = unwrap subject in
            D.text "#" <> D.space <> D.text (unwrap subjectRec.name) <> D.space <> maybe mempty identity (renderStats subjectRec.stats)
            <> case subjectRec.tags of
                [] -> mempty
                _ -> D.break <> D.indent (tags subjectRec.tags)
            <> case subjectRec.tabulars of
                [] -> mempty
                _ -> D.break <> D.indent (_tabularsBlock $ _convertTabularToDoc  <$> subjectRec.tabulars)
            <> case groups of
                [] -> mempty
                _  -> D.break <> joinWith D.break (mapWithIndex convertGroup groups)

        addIndent :: Int -> Doc Unit -> Doc Unit
        addIndent level toWhat =
            if level == 0 then toWhat else D.indent $ addIndent (level - 1) toWhat

        convertPath :: GroupPath -> Doc Unit
        convertPath path =
            joinWith (D.text "::") $ D.text <$> (unwrap <$> unwrap path)

        convertGroup :: Int -> { group :: Group, items :: Array ItemRec } -> Doc Unit
        convertGroup index { group, items } =
            let
                groupRec = unwrap group
                groupDeepLevel = GroupPath.howDeep groupRec.path
                groupIndent = addIndent groupDeepLevel
            in
            groupIndent (D.text (show index) <> D.text "." <+> D.text (unwrap groupRec.title) <+> maybe mempty addPostfixSpace (renderStats groupRec.stats) <> convertPath groupRec.path)
            <> D.break
            <> case items of
                [] -> mempty
                _  -> (joinWith D.break $ convertItem groupRec.path <$> items) <> D.break

        convertItem :: GroupPath -> ItemRec -> Doc Unit
        convertItem grpPath itemRec =
            let
                -- groupDeepLevel = GroupPath.howDeep groupRec.path
                groupDeepLevel = GroupPath.howDeep grpPath
                itemIndent = addIndent $ groupDeepLevel + 1
                decoratorsPrefixes   = Array.catMaybes $ convertDecoratorToPrefix   <$> itemRec.decorators
                decoratorsSuffixes   = Array.catMaybes $ convertDecoratorToSuffix   <$> itemRec.decorators
                tabulars             =                   _convertTabularToDoc       <$> itemRec.tabulars
                decoratorsPrefixesDoc =
                    case decoratorsPrefixes of
                        [] -> mempty
                        prefixes -> joinWith D.space prefixes <> D.space
                decoratorsSuffixesDoc =
                    case decoratorsSuffixes of
                        [] -> mempty
                        suffixes -> D.space <> joinWith D.space suffixes
                decoratorRestLines _ = Array.concat $ convertDecoratorToRestLines <$> itemRec.decorators
            in
            itemIndent (decoratorsPrefixesDoc <> D.text (unwrap itemRec.title) <> decoratorsSuffixesDoc)
            <> case itemRec.decorators of
                [] -> mempty
                _  -> case decoratorRestLines unit of
                        [] -> mempty
                        _  -> D.break <> (joinWith D.break $ D.indent <$> itemIndent <$> decoratorRestLines unit)
            <> case itemRec.tags of
                RawTags [] -> mempty
                RawTags tags' -> D.space <> tags tags'
            <> if cfg.renderTabulars then (itemIndent $ _tabularsBlockDoc tabulars) else mempty

        convertDecoratorToRestLines :: DecoratorRec -> Array (Doc Unit)
        convertDecoratorToRestLines modRec =
            DH.withImpl @D.Decorator
                mempty
                (case _ of
                    D.PRating rating ->
                        []
                    D.PPriority priority ->
                        []
                    D.PTask task ->
                        []
                    D.SProgress p ->
                        _progressRestLines p
                    _ ->
                        mempty
                )
                modRec.fvalue

        convertDecoratorToPrefix :: DecoratorRec -> Maybe (Doc Unit)
        convertDecoratorToPrefix modRec =
            DH.withImpl @D.Decorator
                mempty
                (case _ of
                    D.PRating rating ->
                        Just $ D.text $ Rating.toStars rating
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
            DH.withImpl @D.Decorator
                mempty
                (case _ of
                    D.SProgress p ->
                        _progressSuffixOneLiner p >>= \prg_item -> Just $ D.text ":" <+> prg_item
                    D.SEarnedAt ea ->
                        Just $ D.text " at " <> textDate (CT.dateToRec ea)
                    D.SDescription desc ->
                        Just $ D.text "/ " <> D.text (unwrap desc) <> D.text " /"
                    D.SReference _ ->
                        Nothing
                    _ -> mempty
                )
                modRec.fvalue


addPostfixSpace :: Doc Unit -> Doc Unit
addPostfixSpace doc = doc <> D.space


joinWith :: forall a. Doc a -> Array (Doc a) -> Doc a
joinWith sep =
    fold <<< DH.mpix \d -> sep <> d


textDate :: CT.SDateRec -> Doc Unit
textDate dateRec
    =  D.text (CT.toLeadingZero dateRec.day)
    <> D.text "-" <> D.text (CT.monthThreeLetter $ CT.monthFromInt dateRec.mon)
    <> D.text "-" <> D.text (show dateRec.year)


textTime :: CT.STimeRec -> Doc Unit
textTime timeRec
    =  D.text (CT.toLeadingZero timeRec.hrs)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.min)
    <> D.text ":" <> D.text (CT.toLeadingZero timeRec.sec)


_tabularsBlock :: Array (String /\ Doc Unit) -> Doc Unit
_tabularsBlock [] = mempty
_tabularsBlock fields =
    (joinWith D.break $ _tabularLine <$> fields) <> D.break


_tabularLine :: (String /\ Doc Unit) -> Doc Unit
_tabularLine (name /\ value) = D.text "-" <> D.space <> D.text name <> D.text ": " <> value


_tabularsBlockDoc :: Array (String /\ Doc Unit) -> Doc Unit
_tabularsBlockDoc tabulars =
    case tabulars of
        [] -> mempty
        _ -> D.break <> _tabularsBlock tabulars


tags :: Array RawTag -> Doc Unit
tags tagArr = D.text " #" <>
    ( joinWith (D.space <> D.text "#")
            $ D.text
        <$> String.replaceAll (String.Pattern " ") (String.Replacement "-")
        <$> MbW.toString
        <$> tagContent -- CT.loadRawId
        <$> tagArr
    )


_convertTabularToDoc :: TabularRec -> String /\ Doc Unit
_convertTabularToDoc { tkey, tlabel, value } = tlabel /\ _tabularValueDoc value


_collectTabularItem :: Tabular.Item TV.TabularValue -> TabularRec
_collectTabularItem = case _ of
    Tabular.Item { key, label, value } ->
        { tkey  : key
        , tlabel : label
        , value : value -- ValueModify.toEditable
        }


_tabularValueDoc :: TV.TabularValue -> Doc Unit
_tabularValueDoc = case _ of
    TV.TVAtomic atomicValue -> _tabularAtomicValueDoc atomicValue
    TV.TVValues aValues -> joinWith (D.break <> D.text "- ") $ _tabularAtomicValueDoc <$> aValues
    TV.TVValuesNest aValuesNest -> joinWith D.break $ (joinWith $ D.break <> D.break) <$> map _tabularAtomicValueDoc <$> aValuesNest
    TV.TVTabulars tabulars ->
        joinWith (D.break <> D.break)
             $ (Tabular.items
                >>> map (map TV.TVAtomic >>> _collectTabularItem >>> _convertTabularToDoc)
                >>> _tabularsBlock)
            <$> tabulars
    TV.TVPair left right -> _tabularValueDoc left <> D.text " | " <> _tabularValueDoc right
    TV.TVTabularsNest tabularsNest -> mempty -- TODO: implement -- joinWith D.break $ ?wh <$> tabularsNest
    TV.TVLogbook logbook ->
        let
            entryDoc { name, task, start, end } =
                D.text (Task.taskPToString task) <> D.space <> D.text name
                    <> maybe mempty (\date -> D.space <> textDate date) start
                    <> maybe mempty (\date -> D.text "--" <> textDate date) end
        in joinWith (D.break <> D.text "- ") $ entryDoc <$> Logbook.entries logbook


_tabularAtomicValueDoc :: AtomicValue -> Doc Unit
_tabularAtomicValueDoc = case _ of
    AV.PText str -> D.text $ unwrap str
    AV.PNumber num -> D.text $ show num
    AV.PBoolean b -> D.text $ show b
    AV.PInt i -> D.text $ show i
    AV.OnDate dateRec -> textDate $ CT.dateToRec dateRec
    AV.OnTime timeRec -> textTime timeRec
    AV.PYear year -> D.text $ show year
    AV.PID n -> D.text $ show n
    AV.OnDateTime dateRec timeRec -> textDate (CT.dateToRec dateRec) <> D.text " " <> textTime timeRec
    AV.TimeRange { from, to } -> textTime from <> D.text "--" <> textTime to
    AV.DateRange { from, to } -> textDate (CT.dateToRec from) <> D.text "--" <> textDate (CT.dateToRec to)
    AV.DateTimeRange { from, to } -> textDate (CT.dateToRec from.date) <> D.text " " <> textTime from.time <> D.text "--" <> textDate (CT.dateToRec to.date) <> D.text " " <> textTime to.time
    AV.PRawTags theTags -> case theTags of
        RawTags [] -> mempty
        RawTags tagArr ->
            tags tagArr
    AV.PRating rating -> D.text $ Rating.toStars rating
    AV.PPriority priority -> D.text "[#" <> D.text (Priority.priorityChar priority) <> D.text "]"
    AV.PTask task -> D.text $ Task.taskPToString task
    aval -> fromMaybe mempty $ _atomicSuffixOneLiner aval


_atomicSuffixOneLiner :: AtomicValue -> Maybe (Doc Unit)
_atomicSuffixOneLiner = case _ of
    None -> mempty
    Unknown -> mempty
    PInt i -> pure $ D.text $ show i
    PNumber n -> pure $ D.text $ show n
    PText text -> pure $ D.text $ unwrap text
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
        pure $ textTime timeRec
    OnDate sdate ->
        pure $ textDate (CT.dateToRec sdate)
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
        in pure $ D.text relText <> D.space <> textTime timeRec
    Error err ->
        mempty
    OnDateTime sdate timeRec ->
        pure $ textDate (CT.dateToRec sdate) <> D.space <> textTime timeRec
    TimeRange { from, to } ->
        pure $ textTime from <> D.text "--" <> textTime to
    DateRange { from, to } ->
        pure $ textDate (CT.dateToRec from) <> D.text "--" <> textDate (CT.dateToRec to)
    DateTimeRange { from, to } ->
        pure
            $  textDate (CT.dateToRec from.date) <> D.space <> textTime from.time
            <> D.text "--"
            <> textDate (CT.dateToRec to.date) <> D.space <> textTime to.time
    RelInt rel int -> pure $ D.text (CT.encodeRel rel) <> D.space <> D.text (show int)
    RelNum rel num -> pure $ D.text (CT.encodeRel rel) <> D.space <> D.text (show num)
    PRating rating ->
        pure $ D.text $ Rating.toStars rating
    PPriority priority ->
        pure $ D.text "[#" <> D.text (Priority.priorityChar priority) <> D.text "]"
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
        pure
            $ (D.text
                $ show levelsC.levelReached <> "/" <> show levelsC.totalLevels
                <> " :: " <> show levelsC.reachedAtCurrent <> "/" <> show levelsC.maximumAtCurrent
              )
            <> case levelsC.date of
                Just theDate -> D.space <> textDate theDate
                Nothing -> mempty
    LevelsO { reached, levels } ->
        mempty -- TODO


_progressSuffixOneLiner :: Progress -> Maybe (Doc Unit)
_progressSuffixOneLiner = case _ of
    AV aval -> _atomicSuffixOneLiner aval
    LS levels -> _levelsSuffixOneLiner levels


levelDone = "◉" :: String -- • * ⦿ ◉ ●
levelTodo = "◌" :: String -- ◦ ◌
levelMark = "-" :: String


_atomicRestLines :: AtomicValue -> Array (Doc Unit)
_atomicRestLines = const [] -- atomic values always fit in one line


_levelsRestLines :: Levels -> Array (Doc Unit)
_levelsRestLines = case _ of
    LevelsI { reached, levels } ->
        let
            renderLevelI { date, maximum, name } =
                D.text (if reached >= maximum then levelDone else levelTodo) <> D.space
                <> D.text (show maximum) <> D.space
                <> D.text name
                <> case date of
                    Just theDate -> D.space <> textDate theDate
                    Nothing -> mempty
        in renderLevelI <$> levels
    LevelsN { reached, levels } ->
        let
            renderLevelN { date, maximum, name } =
                D.text (if reached >= maximum then levelDone else levelTodo) <> D.space
                <> D.text (show maximum) <> D.space
                <> D.text name
                <> case date of
                    Just theDate -> D.space <> textDate theDate
                    Nothing -> mempty
        in renderLevelN <$> levels
    LevelsS { reached, levels } ->
        let
            renderLevelS index { date, gives } =
                D.text (if reached >= index then levelDone else levelTodo) <> D.space
                <> D.text gives
                <> case date of
                    Just theDate -> D.space <> textDate theDate
                    Nothing -> mempty
        in mapWithIndex renderLevelS levels
    LevelsE _ ->
        []
    LevelsP { levels } ->
        let
            procMark = case _ of
                TTodo -> levelTodo
                TDone -> levelDone
                TDoing -> "*"
                TWait -> "⏲"
                TCanceled -> "X"
                TNow -> "!"
                TLater -> "~"
            renderLevelP { date, name, proc } =
                D.text (procMark proc) <> D.space
                <> D.text name
                <> case date of
                    Just theDate -> D.space <> textDate theDate
                    Nothing -> mempty
        in renderLevelP <$> levels
    LevelsC _ ->
        []
    LevelsO { reached, levels } ->
        let
            levelOMark = case _ of
                Just maximum -> if reached >= maximum then levelDone else levelTodo
                Nothing -> "?"
            renderLevelO { date, mbMaximum, name } =
                D.text (levelOMark mbMaximum) <> D.space
                <> case mbMaximum of
                    Just maximum -> D.text (show maximum) <> D.space
                    Nothing -> mempty
                <> D.text name
                <> case date of
                    Just theDate -> D.space <> textDate theDate
                    Nothing -> mempty
        in renderLevelO <$> levels


_progressRestLines :: Progress -> Array (Doc Unit)
_progressRestLines = case _ of
    AV aval -> _atomicRestLines aval
    LS levels -> _levelsRestLines levels


renderStats :: Stats -> Maybe (Doc Unit)
renderStats stats =
    case stats of
        Stats.SGotTotal { got, total } -> Just $ D.text (show got) <> D.text "/" <> D.text (show total)
        Stats.SWithProgress { got, onTheWay, total } _ -> Just $ D.text (show got) <> D.text "/" <> D.text (show total) -- <> D.text "(" <> D.text (show onTheWay) <> D.text ")" <> D.space
        Stats.SFromProgress progress -> mempty
        Stats.SCount { count } -> Just $ D.text " (" <> D.text (show count) <> D.text ")"
        Stats.SNotRelevant -> mempty
        Stats.SYetUnknown -> mempty