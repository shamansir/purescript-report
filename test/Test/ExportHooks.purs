module Test.ExportHooks where

import Prelude

import Report.Markup (RepMarkup(..))

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (contains, toUpper, Pattern(..)) as String
import Data.Tuple.Nested ((/\), type (/\))

import Yoga.Tree.Extended (node, leaf, value, children, update) as Tree

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

import Report (build, unfold)
import Report.Group (Group(..))
import Report.Group (mkg) as Group
import Report.Decorators.Tags (RawTag)
import Report.Decorators.Tags (Tags(..), RawTags(..)) as Tags
import Report.Decorators.Stats (defaultStats) as Stats
import Report.Decorator (empty) as Decorators
import Report.Tabular (fromArray') as Tabular
import Report.Impl.Subject (Subject(..), SubjectId(..)) as Impl
import Report.Impl.Item (Item(..)) as Impl
import Report.Convert.Types (printImportError)
import Report.Convert.Generic (RR, RawReport, includeAll)
import Report.Convert.Org (OrgNode(..), toOrg, toOrgWith, fromOrg, noHooks, orgNode, addProperties) as Org
import Report.Convert.Smos (SmosEntry(..), toSmos, toSmosWith, fromSmos, noHooks) as Smos
import Report.Convert.Json (toJson, toJsonWith, fromJson, noHooks) as Json
import Report.Convert.Rep (RepNode(..), toRep, toRepWith, fromRep, noHooks) as Rep
import Report.Decorator (Decorator(..)) as Dec
import Report.Convert.Generic (toExport) as Generic
import Report.Convert.Types (SubjectWithGroups(..), Subject(..))
import Yoga.JSON (writePrettyJSON) as JSON


item :: String -> Impl.Item RawTag
item title =
    Impl.Item
        { title : RepMarkup title
        , decorators : Decorators.empty
        , tags : Tags.Tags ([] :: Array RawTag)
        , tabular : Tabular.fromArray' []
        }


sampleReport :: RawReport
sampleReport =
    build
        [ Impl.Subject
            { id : Impl.SubjectId "subj"
            , name : RepMarkup "Subject"
            , stats : Stats.defaultStats
            , tabular : Tabular.fromArray' []
            , tags : []
            }
          /\
            [ Group.mkg [ "parent" ] "Parent" /\ [ item "first" ]
            , Group.mkg [ "parent", "child" ] "Child" /\ [ item "second", item "third" ]
            ]
        ]


-- the titles of the groups and of their items in the imported report
contentsOf :: RawReport -> Array (String /\ Array String)
contentsOf report =
    Array.concat $ unfold report <#> \(_ /\ groups) ->
        groups <#> \(Group group /\ items) -> unwrap group.title /\ (items <#> \(Impl.Item i) -> unwrap i.title)


spec :: Spec Unit
spec =
    describe "export hooks" do

        it "no hooks is the same as the default `org` export" do
            Org.toOrgWith @RR @Impl.SubjectId @RawTag @RawTag Org.noHooks includeAll sampleReport
                `shouldEqual` Org.toOrg @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport

        it "no hooks is the same as the default `smos` export" do
            Smos.toSmosWith @RR @Impl.SubjectId @RawTag @RawTag Smos.noHooks includeAll sampleReport
                `shouldEqual` Smos.toSmos @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport

        it "`org` hooks receive the originals and what they return is exported" do
            let
                hooks =
                    { subject : \(Impl.Subject subj) -> Tree.update \(Org.OrgNode n) -> Org.OrgNode n { title = n.title <> " of " <> unwrap subj.id }
                    -- the subgroups and the items are already converted when the group hook is called
                    , group : \(Group group) tree ->
                        Tree.node (Tree.value tree)
                            $ Tree.children tree
                            <> [ Tree.leaf $ Org.orgNode $ "extra in " <> unwrap group.title <> " after " <> show (Array.length $ Tree.children tree) ]
                    , item : \(Impl.Item i) -> Org.addProperties [ "Original" /\ String.toUpper (unwrap i.title) ]
                    }
                exported = Org.toOrgWith @RR @Impl.SubjectId @RawTag @RawTag hooks includeAll sampleReport
                shouldContain str =
                    if String.contains (String.Pattern str) exported then pure unit
                    else fail $ "Expected `" <> str <> "` in:\n" <> exported
            shouldContain "* Subject of subj"
            shouldContain ":Original: SECOND"
            -- `Parent` has one item and one subgroup
            shouldContain "*** extra in Parent after 2"
            shouldContain "**** extra in Child after 2"
            case Org.fromOrg @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                Left err -> fail $ printImportError err
                Right report ->
                    contentsOf report `shouldEqual`
                        [ "Parent" /\ [ "first", "extra in Parent after 2" ]
                        , "Child" /\ [ "second", "third", "extra in Child after 2" ]
                        ]

        it "`smos` hooks receive the originals and what they return is exported" do
            let
                hooks =
                    { subject : \(Impl.Subject subj) tree -> Tree.node (Tree.value tree) $ Tree.children tree <> [ Tree.leaf $ entry $ "extra in " <> unwrap subj.id ]
                    , group : \(Group group) tree ->
                        Tree.node (Tree.value tree)
                            $ Tree.children tree
                            <> [ Tree.leaf $ entry $ "extra in " <> unwrap group.title <> " after " <> show (Array.length $ Tree.children tree) ]
                    , item : \(Impl.Item i) (Smos.SmosEntry e) -> Smos.SmosEntry e { header = String.toUpper $ unwrap i.title }
                    }
                entry header =
                    Smos.SmosEntry
                        { header, contents : Nothing, timestamps : Nothing, properties : Nothing
                        , stateHistory : Nothing, tags : Nothing, logbook : Nothing
                        }
                exported = Smos.toSmosWith @RR @Impl.SubjectId @RawTag @RawTag hooks includeAll sampleReport
            case Smos.fromSmos @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                Left err -> fail $ printImportError err <> "\n" <> exported
                Right report ->
                    contentsOf report `shouldEqual`
                        -- the entries without children right under the subject are the items of the `_root` group
                        [ "_root" /\ [ "extra in subj" ]
                        , "Parent" /\ [ "FIRST", "extra in Parent after 2" ]
                        , "Child" /\ [ "SECOND", "THIRD", "extra in Child after 2" ]
                        ]

        it "no hooks is the same as the default `json` export" do
            let expected = JSON.writePrettyJSON 4 $ Generic.toExport @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport
            Json.toJsonWith @RR @Impl.SubjectId @RawTag @RawTag Json.noHooks includeAll sampleReport `shouldEqual` expected
            Json.toJson @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport `shouldEqual` expected

        it "`json` hooks receive the originals and what they return is exported" do
            let
                hooks =
                    { subject : \(Impl.Subject subj) (SubjectWithGroups rec) ->
                        let Subject subjectRec = rec.subject
                        in SubjectWithGroups rec { subject = Subject subjectRec { name = subjectRec.name <> RepMarkup (" of " <> unwrap subj.id) } }
                    -- the items are already converted when the group hook is called
                    , group : \(Group group) rec ->
                        rec { items = rec.items <> [ { title : RepMarkup $ "extra in " <> unwrap group.title <> " after " <> show (Array.length rec.items), decorators : [], tags : Tags.RawTags [], tabulars : [] } ] }
                    , item : \(Impl.Item i) rec -> rec { title = RepMarkup $ String.toUpper $ unwrap i.title }
                    }
                exported = Json.toJsonWith @RR @Impl.SubjectId @RawTag @RawTag hooks includeAll sampleReport
            case Json.fromJson @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                Left err -> fail $ printImportError err <> "\n" <> exported
                Right report -> do
                    (unfold report <#> \(Impl.Subject subj /\ _) -> unwrap subj.name) `shouldEqual` [ "Subject of subj" ]
                    contentsOf report `shouldEqual`
                        [ "Parent" /\ [ "FIRST", "extra in Parent after 1" ]
                        , "Child" /\ [ "SECOND", "THIRD", "extra in Child after 2" ]
                        ]

        it "no hooks is the same as the default `rep` export" do
            Rep.toRepWith @RR @Impl.SubjectId @RawTag @RawTag Rep.noHooks includeAll sampleReport
                `shouldEqual` Rep.toRep @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport

        it "`rep` hooks receive the originals and what they return is exported" do
            let
                hooks =
                    { subject : \(Impl.Subject subj) -> Tree.update case _ of
                        Rep.SubjectNode rec -> Rep.SubjectNode rec { name = rec.name <> RepMarkup (" of " <> unwrap subj.id) }
                        other -> other
                    -- the subgroups and the items are already converted when the group hook is called
                    , group : \(Group group) tree ->
                        Tree.node (Tree.value tree)
                            $ Tree.children tree
                            <> [ Tree.leaf $ Rep.ItemNode { title : RepMarkup $ "extra in " <> unwrap group.title <> " after " <> show (Array.length $ Tree.children tree), decorators : [], tags : [], tabulars : [] } ]
                    , item : \(Impl.Item i) rec -> rec { decorators = rec.decorators <> [ Dec.SDescription $ RepMarkup $ String.toUpper $ unwrap i.title ] }
                    }
                exported = Rep.toRepWith @RR @Impl.SubjectId @RawTag @RawTag hooks includeAll sampleReport
                shouldContain str =
                    if String.contains (String.Pattern str) exported then pure unit
                    else fail $ "Expected `" <> str <> "` in:\n" <> exported
            shouldContain ": DSC. SECOND"
            case Rep.fromRep @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                Left err -> fail $ printImportError err <> "\n" <> exported
                Right report -> do
                    (unfold report <#> \(Impl.Subject subj /\ _) -> unwrap subj.name) `shouldEqual` [ "Subject of subj" ]
                    contentsOf report `shouldEqual`
                        -- `Parent` has one item and one subgroup
                        [ "Parent" /\ [ "first", "extra in Parent after 2" ]
                        , "Child" /\ [ "second", "third", "extra in Child after 2" ]
                        ]
