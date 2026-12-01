module Report.Impl.Q.Group where

import Prelude

import Report.Markup (fromPlainText)

import Report.GroupPath as GP
import Report.Decorators.Stats (Stats)
import Report.Impl.Group


-- | The title is the plain text, it is escaped
mk :: Array String → String → Group
mk path = mkGroup (GP.PathSegment <$> path) <<< fromPlainText


stats :: Stats -> Group -> Group
stats = setStats