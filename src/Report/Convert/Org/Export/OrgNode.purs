module Report.Convert.Org.Export.OrgNode where

{- The headings of the `.org` export, before they are printed. The level of every heading is its depth in the tree:

   ```
   <stars> [<prefixes> ]<title>[ <suffixes>][  #<tag> #<tag>]
   <planning>
   :PROPERTIES:
   :<name>: <value>
   :END:
   <body>
   <children>
   ``` -}

import Prelude

import Data.Array as Array
import Data.Newtype (class Newtype)
import Data.String (joinWith) as String
import Data.Tuple.Nested ((/\), type (/\))

import Yoga.Tree (Tree)
import Yoga.Tree.Extended (break) as Tree


type OrgNodeRec =
    { prefixes   :: Array String -- before the title, i.e. `TODO` or `[#A]`
    , title      :: String
    , suffixes   :: Array String -- after the title, i.e. `: 3/10`
    , tags       :: Array String -- written as `#tag`
    , planning   :: Array String -- the lines right after the heading, i.e. `SCHEDULED: <2025-01-20>`
    , properties :: Array (String /\ String)
    , body       :: Array String -- the lines after the properties
    }


newtype OrgNode = OrgNode OrgNodeRec

derive instance Newtype OrgNode _


orgNode :: String -> OrgNode
orgNode title =
    OrgNode { prefixes : [], title, suffixes : [], tags : [], planning : [], properties : [], body : [] }


setProperties :: Array (String /\ String) -> OrgNode -> OrgNode
setProperties properties (OrgNode rec) = OrgNode rec { properties = properties }


addProperties :: Array (String /\ String) -> OrgNode -> OrgNode
addProperties properties (OrgNode rec) = OrgNode rec { properties = rec.properties <> properties }


addBody :: Array String -> OrgNode -> OrgNode
addBody lines (OrgNode rec) = OrgNode rec { body = rec.body <> lines }


printOrg :: Array (Tree OrgNode) -> String
printOrg = String.joinWith "\n" <<< Array.concatMap (printTree 1)


printTree :: Int -> Tree OrgNode -> Array String
printTree level =
    Tree.break \(OrgNode node) children ->
        [ headingLine level node ]
        <> node.planning
        <> propertiesLines node.properties
        <> node.body
        <> Array.concatMap (printTree $ level + 1) children


headingLine :: Int -> OrgNodeRec -> String
headingLine level { prefixes, title, suffixes, tags } =
    let
        stars = String.joinWith "" $ Array.replicate level "*"
        rest
            =  (if Array.null prefixes then "" else String.joinWith " " prefixes <> " ")
            <> title
            <> (if Array.null suffixes then "" else " " <> String.joinWith " " suffixes)
            <> (if Array.null tags then "" else "  #" <> String.joinWith " #" tags)
    in if rest == "" then stars else stars <> " " <> rest


propertiesLines :: Array (String /\ String) -> Array String
propertiesLines [] = []
propertiesLines properties =
    [ ":PROPERTIES:" ]
    <> ((\(name /\ value) -> ":" <> name <> ": " <> value) <$> properties)
    <> [ ":END:" ]
