module Report.Impl.Group where

import Prelude

import Report.Markup (RepMarkup)


import Report.Group as Core

import Data.Newtype (class Newtype, unwrap, wrap)

import Report.Decorators.Stats (Stats)
import Report.GroupPath (GroupPath, PathSegment)
import Report.Tabular (Tabular)
import Report.Decorators.Tabular.TabularValue (TabularValue)


type Group = Core.Group


rootGroup ∷ Group
rootGroup = Core.rootGroup


rootGroupWith ∷ Stats → Group
rootGroupWith = Core.rootGroupWith


mkGroup ∷ Array PathSegment → RepMarkup → Group
mkGroup = Core.mkGroup


mkGroupWith ∷ Array PathSegment → RepMarkup → Stats -> Group
mkGroupWith = Core.mkGroupWith


isGroupAt ∷ GroupPath → Group → Boolean
isGroupAt = Core.isGroupAt


pathOf ∷ Group → GroupPath
pathOf = Core.pathOf


setStats ∷ Stats → Group → Group
setStats = Core.setStats


setTabular ∷ Tabular TabularValue → Group → Group
setTabular = Core.setTabular
