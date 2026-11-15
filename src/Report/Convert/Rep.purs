module Report.Convert.Rep
    ( toRep, toRepWith, fromRep
    , module Exports
    ) where

import Data.Either (Either)

import Report (Report)
import Report.Convert.Types (ImportError)
import Report.Convert.Generic (class ToExport, IncludeRule, class ToImport) as Report

import Report.Convert.Rep.Export as Export
import Report.Convert.Rep.Export (RepHooks) as Exports
import Report.Convert.Rep.Export.RepNode (RepNode(..), SubjectNodeRec, GroupNodeRec, ItemNodeRec) as Exports
import Report.Convert.Generic (ExportHooks, noHooks) as Exports
import Report.Convert.Rep.Import as Import


toRep
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toRep inclRule =
    Export.toRep @x @subj_id @subj_tag @item_tag inclRule


-- | See `Report.Convert.Rep.Export.toRepWith`
toRepWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Export.RepHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toRepWith hooks inclRule =
    Export.toRepWith @x @subj_id @subj_tag @item_tag hooks inclRule


fromRep :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToImport subj_id subj_tag item_tag subj group item x
    => String
    -> Either ImportError (Report subj group item)
fromRep =
    Import.fromRep @x @subj_id @subj_tag @item_tag