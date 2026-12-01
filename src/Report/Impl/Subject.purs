module Report.Impl.Subject where

import Prelude

import Report.Markup (RepMarkup)

import Data.Maybe (Maybe(..))
import Data.Int (fromString) as Int
import Data.Array (catMaybes) as Array
import Data.Newtype (class Newtype, wrap, unwrap)

import Report.Class
import Report.Chain (Chain)
import Report.Tabular (Tabular)
import Report.Tabular (empty) as Tabular
import Report.Decorators.Stats (Stats)
import Report.Decorators.Stats (Stats(..)) as Stats
import Report.Decorators.Tabular.TabularValue (TabularValue)
import Report.Convert.Keyed (class EncodableKey)


import Yoga.JSON (class WriteForeign, class ReadForeign)


type SubjectRec subj_id subj_tag =
    { name :: RepMarkup
    , id :: subj_id
    -- , properties :: Array DhallProperty
    , stats :: Stats
    , tags :: Array subj_tag
    , tabular :: Tabular TabularValue
    }


newtype Subject subj_id subj_tag = Subject (SubjectRec subj_id subj_tag)
derive instance Newtype (Subject subj_id subj_tag) _
instance
    ( ConvertFrom String subj_id
    , ConvertTo String subj_id
    ) =>
    IsSubjectId subj_id (Subject subj_id subj_tag) where s_id = unwrap >>> _.id


instance Eq subj_id => Eq (Subject subj_id subj_tag) where
    eq a b = eq (unwrap a # _.id) (unwrap b # _.id)


instance Ord subj_id => Ord (Subject subj_id subj_tag) where
    compare a b = compare (unwrap a # _.id) (unwrap b # _.id)


{-
instance IsSubjectId String (Subject String subj_tag) where
    s_id = _.id <<< unwrap
    s_unique = identity
    s_decode = Just


instance IsSubjectId Int (Subject Int subj_tag) where
    s_id = _.id <<< unwrap
    s_unique = show
    s_decode = Int.fromString
-}


instance (IsSubjectId subj_id (Subject subj_id subj_tag)) => IsSubject subj_id (Subject subj_id subj_tag) where
    s_name = _.name <<< unwrap


instance HasTags subj_tag (Subject subj_id subj_tag) where
    i_tags = _.tags <<< unwrap


instance HasTabular (Subject subj_id subj_tag) where
    i_tabular = _.tabular <<< unwrap


instance HasStats (Subject subj_id subj_tag) where
    i_stats = _.stats <<< unwrap


init :: forall subj_id subj_tag. subj_id -> RepMarkup -> Subject subj_id subj_tag
init subj_id name =
    Subject
        { name
        , id : subj_id
        , tags : []
        , stats : Stats.SYetUnknown
        , tabular : Tabular.empty
        }


from
    :: forall subj_id subj_tag subj.
    IsSubjectId subj_id subj =>
    IsSubject subj_id subj =>
    HasTags subj_tag subj =>
    HasStats subj =>
    HasTabular subj =>
    subj ->
    Subject subj_id subj_tag
from subj =
    Subject
        { name : s_name @subj_id subj
        , id : s_id subj
        , tags : i_tags subj
        , stats : i_stats subj
        , tabular : i_tabular subj
        }


mapTags :: forall subj_id subj_tag_a subj_tag_b. (subj_tag_a -> subj_tag_b) -> Subject subj_id subj_tag_a -> Subject subj_id subj_tag_b
mapTags mapF (Subject subjRec) =
    Subject $ subjRec { tags = mapF <$> subjRec.tags }


catMaybesOfTags :: forall subj_id subj_tag. Subject subj_id (Maybe subj_tag) -> Subject subj_id subj_tag
catMaybesOfTags (Subject subjRec) =
    Subject $ subjRec { tags = Array.catMaybes subjRec.tags }


mapId :: forall subj_id_a subj_id_b subj_tag. (subj_id_a -> subj_id_b) -> Subject subj_id_a subj_tag -> Subject subj_id_b subj_tag
mapId mapF (Subject subjRec) =
    Subject $ subjRec { id = mapF subjRec.id }


getId :: forall subj_id subj_tag. Subject subj_id subj_tag -> subj_id
getId = unwrap >>> _.id


getTags :: forall subj_id subj_tag. Subject subj_id subj_tag -> Array subj_tag
getTags = unwrap >>> _.tags


derive newtype instance (ReadForeign subj_id)  => ReadForeign  (Subject subj_id String)
derive newtype instance (WriteForeign subj_id) => WriteForeign (Subject subj_id String)


newtype SubjectId = SubjectId String
derive instance Newtype SubjectId _
derive newtype instance Eq SubjectId
derive newtype instance Ord SubjectId
derive newtype instance ConvertFrom String SubjectId
derive newtype instance ConvertTo String SubjectId
derive newtype instance ReadForeign SubjectId
derive newtype instance WriteForeign SubjectId
derive newtype instance EncodableKey SubjectId