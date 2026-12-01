module Report.Convert.Rep.Export.RepNode where

{- The subjects, groups and items of the `.rep` export, before they are printed.

   Every subject and group is a tree of nodes, the items of a group and its nested groups are its children.
   The groups are indented by the depth of their paths, as in the file, and the `Path` and `Index` tabular values
   of the groups are generated when they are printed, so they are not in the nodes. -}

import Report.GroupPath (GroupPath)
import Report.Markup (RepMarkup)
import Report.Decorator (Decorator)
import Report.Decorators.Tags (RawTag)
import Report.Convert.Types (TabularRec)


type SubjectNodeRec =
    { name     :: RepMarkup
    , id       :: String
    , tags     :: Array RawTag
    , tabulars :: Array TabularRec
    }


type GroupNodeRec =
    { title    :: RepMarkup
    , path     :: GroupPath
    , tabulars :: Array TabularRec
    }


type ItemNodeRec =
    { title      :: RepMarkup
    , decorators :: Array Decorator
    , tags       :: Array RawTag
    , tabulars   :: Array TabularRec
    }


data RepNode
    = SubjectNode SubjectNodeRec
    | GroupNode GroupNodeRec
    | ItemNode ItemNodeRec
