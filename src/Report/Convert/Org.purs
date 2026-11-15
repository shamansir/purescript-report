module Report.Convert.Org
    ( toOrg, toOrgWith, fromOrg
    , module Exports
    ) where

import Yoga.JSON (class ReadForeign)

import Report (Report)
import Report.Convert.Generic (class ToExport, class ToImport, IncludeRule) as Report
import Report.Convert.Types (ImportError)
import Data.Either (Either)

import Report.Convert.Org.Export as Export
import Report.Convert.Org.Export (OrgHooks) as Exports
import Report.Convert.Org.Export.OrgNode (OrgNode(..), OrgNodeRec, orgNode, setProperties, addProperties, addBody) as Exports
import Report.Convert.Generic (ExportHooks, noHooks) as Exports
import Report.Convert.Org.Import as Import


toOrg
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toOrg inclRule =
    Export.toOrg @x @subj_id @subj_tag @item_tag inclRule


-- | See `Report.Convert.Org.Export.toOrgWith`
toOrgWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Export.OrgHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toOrgWith hooks inclRule =
    Export.toOrgWith @x @subj_id @subj_tag @item_tag hooks inclRule


fromOrg
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToImport subj_id subj_tag item_tag subj group item x
    => String
    -> Either ImportError (Report subj group item)
fromOrg =
    Import.fromOrg @x @subj_id @subj_tag @item_tag
