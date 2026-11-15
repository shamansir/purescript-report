module Report.Convert.Json.Export where

import Prelude

import Data.Tuple.Nested ((/\))

import Yoga.JSON (writePrettyJSON)

import Report (Report)
import Report.Group (Group)
import Report.Convert.Types (ItemRec, ReportToExport(..), SubjectWithGroups(..))
import Report.Convert.Generic (class ToExport, IncludeRule, ExportHooks, SubjectWithOrigins, exportVersion, noHooks, toExportWithOrigins) as Report


type JsonGroup = { group :: Group, items :: Array ItemRec }


type JsonHooks subj group item = Report.ExportHooks subj group item SubjectWithGroups JsonGroup ItemRec


toJson
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Ord group
    => Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toJson =
    toJsonWith @x @subj_id @subj_tag @item_tag Report.noHooks


{-| The hooks receive the records which are written to JSON: every subject with its groups, every group with its items
    and every item; the hooks of the items are called before the hook of their group, and those before the hook of their subject. |-}
toJsonWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => JsonHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toJsonWith hooks inclRule =
    Report.toExportWithOrigins @x @subj_id @subj_tag @item_tag inclRule
        >>> map subjectToExport
        >>> (\subjects -> ReportToExport { version : Report.exportVersion, subjects })
        >>> writePrettyJSON 4
    where
        subjectToExport :: Report.SubjectWithOrigins subj group item -> SubjectWithGroups
        subjectToExport { subject : subj /\ subject, groups } =
            hooks.subject subj $ SubjectWithGroups { subject, groups : groupToExport <$> groups }
        groupToExport { group : grp /\ group, items } =
            hooks.group grp { group, items : (\(item /\ itemRec) -> hooks.item item itemRec) <$> items }
