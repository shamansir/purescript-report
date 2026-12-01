module Report.Convert.Generic where

import Prelude

import Report.Markup (toPlainText)


import Data.Maybe (Maybe(..), fromMaybe)
import Data.Map (toUnfoldable) as Map
import Data.Newtype (unwrap, wrap)
import Data.Tuple (curry, uncurry) as Tuple
import Data.Tuple.Nested ((/\), type (/\))
import Data.Array (elem, filter, length, take, sortWith, head) as Array
import Data.String as String
import Data.String.CodePoints (codePointFromChar, toCodePointArray, fromCodePointArray) as CP
import Data.CodePoint.Unicode (isAlphaNum) as CP

import Yoga.JSON (writeImpl)
import Yoga.Tree (Tree)
import Yoga.Tree.Extended (node) as Tree

import Report (Report, class ToReport)
import Report.Group (Group(..))
import Report.Class
import Report.Chain (Chain)
import Report as Report
import Report.Builder as ReportB
import Report.Convert.Keyed (class EncodableKey, encodeKey)
import Report.Decorator (Decorator)
import Report.Decorator (Key) as Decorator
import Report.Tabular as Tabular
import Report.Decorators.Tabular.TabularValue (TabularValue)
-- import Report.Decorators.Tabular.TabularValue as TabV
import Report.Decorators.Tags (RawTag, RawTags(..))
import Report.Convert.Text.Decorators.Tags as CT
import Report.Convert.Types

import Report.Impl.Subject (Subject, SubjectId(..)) as Impl
import Report.Impl.Subject (mapTags, mapId, catMaybesOfTags, getId) as SubjImpl
import Report.Impl.Item (Item) as Impl
import Report.Impl.Item (mapTags, catMaybesOfTags) as ItemImpl
import Report.Impl.Group (Group) as Impl
-- import Report.Impl.Tag (Tag) as Impl


exportVersion = ExportVersion 3 :: ExportVersion

class
    ( Ord group
    , Eq subj_id
    , ConvertTo (Chain String) item_tag
    , ConvertTo (Chain String) subj_tag
    , IsTag subj_tag
    , IsTag item_tag
    , IsItem item
    , IsGroup group
    , IsSubject subj_id subj
    , HasTags subj_tag subj
    , HasDecorators item
    , HasTags item_tag item
    , HasTabular subj
    , HasStats subj
    , HasStats group
    , HasTabular group
    , HasTabular item
    , EncodableKey subj_id
    -- => WriteForeign subj_tag
    )
    <= ToExport subj_id subj_tag item_tag subj group item (x :: Type)


class
    ( Ord group
    , Eq subj_id
    , ConvertTo (Chain String) item_tag
    , ConvertTo (Chain String) subj_tag
    , IsTag subj_tag
    , IsTag item_tag
    , IsItem item
    , IsGroup group
    , IsSubject subj_id subj
    , HasTags subj_tag subj
    , HasDecorators item
    , HasTags item_tag item
    , HasTabular subj
    , HasStats subj
    , HasStats group
    , HasTabular group
    , HasTabular item
    , EncodableKey subj_id
    -- => WriteForeign subj_tag
    )
    <= ToExportX subj_id subj_tag item_tag subj group item



instance
    ( Ord group
    , Eq subj_id
    , ConvertTo (Chain String) item_tag
    , ConvertTo (Chain String) subj_tag
    , IsTag subj_tag
    , IsTag item_tag
    , IsItem item
    , IsGroup group
    , IsSubject subj_id subj
    , HasTags subj_tag subj
    , HasDecorators item
    , HasTags item_tag item
    , HasTabular subj
    , HasStats subj
    , HasStats group
    , HasTabular group
    , EncodableKey subj_id
    , HasTabular item
    -- => WriteForeign subj_tag
    )
    => ToExport subj_id subj_tag item_tag subj group item (Report subj group item)


data IncludeRule subj_id
    = IncludeAll
    | IncludeOnly (Array subj_id)


includeAll = IncludeAll :: forall subj_id. IncludeRule subj_id
includeOnly = IncludeOnly :: forall subj_id. Array subj_id -> IncludeRule subj_id


toExport
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . ToExport subj_id subj_tag item_tag subj group item x
    => IncludeRule subj_id
    -> Report subj group item
    -> ReportToExport
toExport inclRule =
    ReportToExport
        <<< (\subjects -> { version : exportVersion, subjects })
        <<< map (Tuple.uncurry subjectToExport)
        <<< ReportB.unfold
        <<< ReportB.mapItems (collectItem @item_tag)
        <<< ReportB.mapGroups collectGroup
        <<< ReportB.mapSubjects (collectSubject @subj_id @subj_tag)
        <<< _filterSubjects inclRule
        <<< Report.toBuilder
    where
        subjectToExport :: SubjectRec -> Array (Group /\ Array ItemRec) -> SubjectWithGroups
        subjectToExport subjRec groups =
            SubjectWithGroups
                { subject : Subject subjRec
                , groups  : Tuple.uncurry groupToExport <$> groups
                }
        groupToExport :: Group -> Array ItemRec -> { group :: Group, items :: Array ItemRec }
        groupToExport group items = { group, items }


{-| Same as `toExport`, but every converted subject, group and item is kept together with the one it was converted from,
    so that the exports could pass the original ones to the hooks. |-}
toExportWithOrigins
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . ToExport subj_id subj_tag item_tag subj group item x
    => IncludeRule subj_id
    -> Report subj group item
    -> Array (SubjectWithOrigins subj group item)
toExportWithOrigins inclRule =
    map convertSubject
        <<< ReportB.unfold
        <<< _filterSubjects inclRule
        <<< Report.toBuilder
    where
        convertSubject (subj /\ groups) =
            { subject : subj /\ Subject (collectSubject @subj_id @subj_tag subj)
            , groups : convertGroup <$> groups
            }
        convertGroup (group /\ items) =
            { group : group /\ collectGroup group
            , items : (\item -> item /\ collectItem @item_tag item) <$> items
            }


type SubjectWithOrigins subj group item =
    { subject :: subj /\ Subject
    , groups :: Array { group :: group /\ Group, items :: Array (item /\ ItemRec) }
    }


{-| The hooks receive the subject, group or item being exported and how it was already converted to the format,
    and return what actually goes to the export. `noHooks` keeps everything as it was converted. |-}
type ExportHooks subj group item subjOut groupOut itemOut =
    { subject :: subj  -> subjOut  -> subjOut
    , group   :: group -> groupOut -> groupOut
    , item    :: item  -> itemOut  -> itemOut
    }


noHooks :: forall subj group item subjOut groupOut itemOut. ExportHooks subj group item subjOut groupOut itemOut
noHooks =
    { subject : const identity
    , group   : const identity
    , item    : const identity
    }


{-| Nests the values by their paths: every value goes under the value with the longest path which is a prefix of its own path,
    the values with no such parent are the roots. The order of the values is kept. |-}
nestByPath :: forall a. (a -> Array String) -> Array a -> Array (Tree a)
nestByPath pathOf values =
    nestUnder Nothing
    where
        paths = pathOf <$> values
        isPrefixOf prefix path =
            Array.length prefix < Array.length path && Array.take (Array.length prefix) path == prefix
        parentOf path =
            Array.filter (\other -> isPrefixOf other path) paths
                # Array.sortWith (negate <<< Array.length)
                # Array.head
        nestUnder mbParent =
            values
                # Array.filter (\value -> parentOf (pathOf value) == mbParent)
                <#> \value -> Tree.node value $ nestUnder $ Just $ pathOf value


_filterSubjects
    :: forall subj_id subj group item
     . IsSubject subj_id subj
    => Eq subj_id
    => IncludeRule subj_id
    -> ReportB.Builder subj group item
    -> ReportB.Builder subj group item
_filterSubjects inclRule =
    ReportB.filterSubjects \subj ->
        case inclRule of
            IncludeAll -> true
            IncludeOnly ids -> Array.elem (s_id subj) ids


collectSubject
    :: forall @subj_id @subj_tag subj
     . IsSubject subj_id subj
    => EncodableKey subj_id
    => IsTag subj_tag
    => ConvertTo (Chain String) subj_tag
    => HasTags subj_tag subj
    => HasStats subj
    => HasTabular subj
    => subj
    -> SubjectRec
collectSubject subj =
    { id : Impl.SubjectId $ encodeKey @subj_id $ s_id subj
    , name  : s_name  @subj_id subj
    , tags  : i_tags  @subj_tag subj <#> CT.rawifyTag
    , stats : i_stats subj
    , tabulars : _collectTabulars subj
    }


collectGroup
    :: forall group
     . IsGroup group
    => HasStats group
    => HasTabular group
    => group
    -> Group
collectGroup group =
    Group
        { title : g_title group
        , path  : g_path group
        , stats : i_stats group
        , tabular : i_tabular group
        }


collectItem
    :: forall @item_tag item
     . IsItem item
    => IsTag item_tag
    => ConvertTo (Chain String) item_tag
    => HasTags item_tag item
    => HasDecorators item
    => HasTabular item
    => item
    -> ItemRec
collectItem item =
    { title : i_title item
    , decorators : _collectDecorators item
    , tags : RawTags $ CT.rawifyTag @item_tag <$> i_tags item
    , tabulars : _collectTabulars item
    }


_collectDecorator :: Decorator.Key -> Decorator -> DecoratorRec
_collectDecorator dkey decorator =
    { mkey  : encodeKey dkey
    , fvalue : writeImpl decorator
    }


_collectDecorators :: forall a. HasDecorators a => a -> Array DecoratorRec
_collectDecorators a =
    Tuple.uncurry _collectDecorator <$> (Map.toUnfoldable $ unwrap $ i_decorators a)


_collectTabular :: Tabular.Item TabularValue -> TabularRec
_collectTabular = case _ of
    Tabular.Item { key, label, value } ->
        { tkey  : key
        , tlabel : label
        , value : value
        }


_collectTabulars :: forall a. HasTabular a => a -> Array TabularRec
_collectTabulars a =
    _collectTabular <$> (Tabular.items $ i_tabular a)


type SubjectName = String


class ToImport subj_id subj_tag item_tag subj group item (x :: Type) where
    convertSubjectId :: Int -> SubjectName -> Maybe Impl.SubjectId -> Maybe subj_id -- FIXME: returning Nothing causes `subject` not to be imported
    convertSubjectTag :: RawTag -> Maybe subj_tag
    convertSubject :: Impl.Subject subj_id subj_tag -> Maybe subj
    convertGroup :: Impl.Group -> Maybe group
    convertItem :: Impl.Item item_tag -> Maybe item
    convertItemTag :: RawTag -> Maybe item_tag


{- Raw Report that just stores everything using `Impl.*` records, using basic types and strings wherever possible -}
type RawReportWith subj_id subj_tag item_tag = Report (Impl.Subject subj_id subj_tag) Impl.Group (Impl.Item item_tag)
type RawReportWith' subj_id = RawReportWith subj_id RawTag RawTag
type RawReport = RawReportWith Impl.SubjectId RawTag RawTag

newtype RR = RR RawReport
newtype RRX subj_id subj_tag item_tag (x :: Type) = RRX (RawReportWith subj_id subj_tag item_tag)


instance ToReport (Impl.Subject Impl.SubjectId RawTag) Impl.Group (Impl.Item RawTag) RR where
    toReport (RR report) = report


instance ToReport (Impl.Subject subj_id subj_tag) Impl.Group (Impl.Item item_tag) (RRX subj_id subj_tag item_tag x) where
    toReport (RRX report) = report


instance ToExport Impl.SubjectId RawTag RawTag (Impl.Subject Impl.SubjectId RawTag) Impl.Group (Impl.Item RawTag) RR


instance ToImport Impl.SubjectId RawTag RawTag (Impl.Subject Impl.SubjectId RawTag) Impl.Group (Impl.Item RawTag) RR where
    convertSubjectId :: Int -> SubjectName -> Maybe Impl.SubjectId -> Maybe Impl.SubjectId
    convertSubjectId _ name mbSubjId = Just $ fromMaybe (subjectIdFromName name) mbSubjId
    convertSubjectTag :: RawTag -> Maybe RawTag
    convertSubjectTag = Just
    convertSubject :: Impl.Subject Impl.SubjectId RawTag -> Maybe (Impl.Subject Impl.SubjectId RawTag)
    convertSubject = Just
    convertGroup :: Impl.Group -> Maybe Impl.Group
    convertGroup = Just
    convertItem :: Impl.Item RawTag -> Maybe (Impl.Item RawTag)
    convertItem = Just
    convertItemTag :: RawTag -> Maybe RawTag
    convertItemTag = Just


nameToId :: String -> String
nameToId name =
    String.toLower
         $ CP.fromCodePointArray
         $ (\cp -> if CP.isAlphaNum cp then cp else CP.codePointFromChar '-')
        <$> CP.toCodePointArray name


subjectIdFromName :: String -> Impl.SubjectId
subjectIdFromName name =
    Impl.SubjectId $ nameToId name


toImport :: forall @x @subj_id @subj_tag @item_tag subj group item
     . ToImport subj_id subj_tag item_tag subj group item x
    => RawReport
    -> Report subj group item
toImport =
    Report.toBuilder
        >>> ReportB.mapSubjectsIndexed (\idx subj ->
                SubjImpl.getId subj
                     # Just
                     # convertSubjectId @subj_id @subj_tag @item_tag @subj @group @item @x idx (toPlainText $ s_name @Impl.SubjectId subj)
                    <#> \subjId -> SubjImpl.mapId (const subjId) subj
            )
        >>> ReportB.catMaybesOfSubjects
        >>> Report.fromBuilder
        >>> toImport' @x @subj_id @subj_tag @item_tag @subj @group @item


toImport_ :: forall @x @subj_id @subj_tag @item_tag subj group item
     . ToImport subj_id subj_tag item_tag subj group item x
    => (Impl.SubjectId -> subj_id)
    -> RawReport
    -> Report subj group item
toImport_ toSubjId =
    Report.toBuilder
        >>> Report.mapSubjects (SubjImpl.mapId toSubjId)
        >>> Report.fromBuilder
        >>> toImport' @x @subj_id @subj_tag @item_tag @subj @group @item


toImport' :: forall @x @subj_id @subj_tag @item_tag @subj @group @item
     . ToImport subj_id subj_tag item_tag subj group item x
    => RawReportWith' subj_id
    -> Report subj group item
toImport' =
    Report.toBuilder
        >>> Report.mapItems
            ( ItemImpl.mapTags
                ( convertItemTag @subj_id @subj_tag @item_tag @subj @group @item @x )
                >>> ItemImpl.catMaybesOfTags
                >>> convertItem  @subj_id @subj_tag @item_tag @subj @group @item @x
            )
        >>> ReportB.catMaybesOfItems
        >>> Report.mapGroups
            ( convertGroup @subj_id @subj_tag @item_tag @subj @group @item @x )
        >>> ReportB.catMaybesOfGroups
        >>> Report.mapSubjects
            ( SubjImpl.mapTags
                ( convertSubjectTag @subj_id @subj_tag @item_tag @subj @group @item @x )
                >>> SubjImpl.catMaybesOfTags
                >>> convertSubject  @subj_id @subj_tag @item_tag @subj @group @item @x
            -- >>> Report.mapId (convertImpl.SubjectId @subj_id @subj_tag @item_tag @subj @group @item @x)
            )
        >>> ReportB.catMaybesOfSubjects
        >>> Report.fromBuilder


uniqueIdFromTitle :: String -> String
uniqueIdFromTitle = nameToId
    {-
    =   String.replaceAll (String.Pattern " ") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern ",") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern "(") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern ")") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern "'") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern "#") (String.Replacement "-")
    >>> String.replaceAll (String.Pattern "!") (String.Replacement "-") -}