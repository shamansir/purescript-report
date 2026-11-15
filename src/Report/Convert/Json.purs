module Report.Convert.Json
    ( fromJson, toJson, toJsonWith
    , module Exports
    ) where

import Prelude

import Data.Either (Either)

import Report (Report)
import Report.Convert.Types (ImportError)
import Report.Convert.Generic (class ToExport, class ToImport, IncludeRule) as Report
import Report.Convert.Json.Import (fromJson) as Report
import Report.Convert.Json.Export (toJson, toJsonWith, JsonHooks) as Report
import Report.Convert.Json.Export (JsonHooks, JsonGroup) as Exports
import Report.Convert.Generic (ExportHooks, noHooks) as Exports


fromJson :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToImport subj_id subj_tag item_tag subj group item x
    => String
    -> Either ImportError (Report subj group item)
fromJson =
    Report.fromJson @x @subj_id @subj_tag @item_tag


toJson
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Ord group
    => Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toJson inclRule =
    Report.toJson @x @subj_id @subj_tag @item_tag inclRule


-- | See `Report.Convert.Json.Export.toJsonWith`
toJsonWith
    :: forall @x @subj_id @subj_tag @item_tag subj group item
     . Report.ToExport subj_id subj_tag item_tag subj group item x
    => Report.JsonHooks subj group item
    -> Report.IncludeRule subj_id
    -> Report subj group item
    -> String
toJsonWith hooks inclRule =
    Report.toJsonWith @x @subj_id @subj_tag @item_tag hooks inclRule
