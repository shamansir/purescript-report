module Test.TabularValue where

import Prelude

import Report.Markup (RepMarkup(..))
import Data.Newtype (unwrap)

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.Either (Either(..))
import Data.String (joinWith, split, Pattern(..)) as String
import Data.Array.NonEmpty (head, fromArray) as NEA
import Data.Tuple.Nested ((/\))
import Data.FunctorWithIndex (mapWithIndex)

import Yoga.JSON (readJSON_, writeJSON) as JSON

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail)

import Report (build, unfold)
import Report.Core (Relation(..)) as CT
import Report.Group (Group(..))
import Report.Group (mkg, setTabular) as Group
import Report.AtomicValue (AtomicValue(..))
import Report.Tabular (Tabular, Item(..), fromArray', items) as Tabular
import Report.Decorators.Tabular.TabularValue (TabularValue(..))
import Report.Decorators.Tabular.Logbook (Logbook(..))
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Tags (RawTag)
import Report.Decorators.Tags (Tags(..)) as Tags
import Report.Decorators.Stats (defaultStats) as Stats
import Report.Decorator (Decorator(..)) as Dec
import Report.Decorator (empty, fromArray', toArray) as Decorators
import Report.Decorators.Progress (Progress(..), Levels(..))
import Report.Impl.Subject (Subject(..), SubjectId(..)) as Impl
import Report.Impl.Item (Item(..)) as Impl
import Report.Convert.Types (printImportError)
import Report.Convert.Generic (RR, RawReport, includeAll)
import Report.Convert.Rep (toRep, fromRep) as Rep
import Report.Convert.Org (toOrg, fromOrg) as Org
import Report.Convert.Smos (toSmos, fromSmos) as Smos
import Report.Convert.Types (ImportError)

import Test.AtomicValue (samples, date, decoratorSamples) as AV


table :: Tabular.Tabular AtomicValue
table =
    Tabular.fromArray'
        [ { key : "count", label : "Count", value : PInt 3 }
        , { key : "name", label : "Full Name", value : PText (RepMarkup "Some name") }
        , { key : "when", label : "When", value : OnDate $ AV.date 1 2 2024 }
        , { key : "rel", label : "Relation", value : RelInt CT.REqual 5 }
        ]


emptyTable :: Tabular.Tabular AtomicValue
emptyTable = Tabular.fromArray' []


logbook :: Logbook
logbook =
    Logbook
        [ { name : "first run", task : TDone, start : Just { day : 1, mon : 2, year : 2024 }, end : Just { day : 3, mon : 4, year : 2025 } }
        , { name : "", task : TTodo, start : Nothing, end : Nothing }
        , { name : "only end", task : TCanceled, start : Nothing, end : Just { day : 5, mon : 6, year : 2025 } }
        , { name : "only start", task : TDoing, start : Just { day : 7, mon : 8, year : 2023 }, end : Nothing }
        , { name : "wait", task : TWait, start : Nothing, end : Nothing }
        , { name : "now", task : TNow, start : Nothing, end : Nothing }
        , { name : "later", task : TLater, start : Nothing, end : Nothing }
        ]


-- every atomic value, and every composite value, including the empty and the nested ones
samples :: Array TabularValue
samples =
    (TVAtomic <$> AV.samples)
    <>
    [ TVAtomic $ PText (RepMarkup "first line\nsecond line")
    , TVAtomic $ PText (RepMarkup "")
    , TVValues [ PInt 1, PText (RepMarkup "a"), PText (RepMarkup "+++ 2"), AV.date 1 1 2020 # OnDate ]
    , TVValues []
    , TVValuesNest [ [ PInt 1, PInt 2 ], [ PText (RepMarkup "x") ], [] ]
    , TVValuesNest []
    , TVTabulars [ table, emptyTable, table ]
    , TVTabulars []
    , TVPair (TVAtomic $ PInt 1) (TVValues [ PText (RepMarkup "a"), PText (RepMarkup "b") ])
    , TVPair (TVPair (TVTabulars [ table ]) (TVLogbook logbook)) (TVValuesNest [ [ PInt 7 ] ])
    , TVTabularsNest { direct : [ table ], parts : [ PInt 5 /\ [ table, emptyTable ], PText (RepMarkup "part") /\ [] ] }
    , TVTabularsNest { direct : [], parts : [] }
    , TVLogbook logbook
    , TVLogbook $ Logbook []
    ]


samplesTabular :: Array (Tabular.Item TabularValue)
samplesTabular =
    mapWithIndex
        (\idx value -> Tabular.Item { key : "v" <> show idx, label : "Value " <> show idx, value })
        samples


sampleReport :: RawReport
sampleReport =
    build
        [ Impl.Subject
            { id : Impl.SubjectId "subj"
            , name : RepMarkup "Subject"
            , stats : Stats.defaultStats
            , tabular : Tabular.fromArray' (unwrapItem <$> samplesTabular)
            , tags : []
            }
          /\
            [ Group.setTabular (Tabular.fromArray' (unwrapItem <$> samplesTabular)) (Group.mkg [ "group" ] "Group")
              /\
                [ Impl.Item
                    { title : RepMarkup "Item"
                    , decorators : Decorators.empty
                    , tags : Tags.Tags ([] :: Array RawTag)
                    , tabular : Tabular.fromArray' (unwrapItem <$> samplesTabular)
                    }
                ]
            , Group.mkg [ "group", "nested" ] "Nested Group"
              /\
                [ Impl.Item
                    { title : RepMarkup "Nested Item"
                    , decorators : Decorators.empty
                    , tags : Tags.Tags ([] :: Array RawTag)
                    , tabular : Tabular.fromArray' (unwrapItem <$> samplesTabular)
                    }
                ]
            ]
        ]
    where
        unwrapItem (Tabular.Item rec) = rec


-- compares the tabular values with the samples, in the same order
tabularCameBack :: String -> Array (Tabular.Item TabularValue) -> Maybe String
tabularCameBack place results =
    if Array.length results /= Array.length samplesTabular
        then Just $ place <> ": expected " <> show (Array.length samplesTabular) <> " values, got " <> show (Array.length results)
        else
            case Array.catMaybes $ Array.zipWith check samplesTabular results of
                [] -> Nothing
                failures -> Just $ place <> ":\n" <> String.joinWith "\n" failures
    where
        -- `TabularValue` has no `Show` instance, so the values are shown as JSON
        check (Tabular.Item sample) (Tabular.Item result) =
            if sample.key == result.key && sample.label == result.label && sample.value == result.value
                then Nothing
                else Just $ "  " <> sample.key <> " " <> JSON.writeJSON sample.value <> "\n    came back as " <> result.key <> " " <> JSON.writeJSON result.value


-- the decorators which take several lines in `.rep`, and the ones from `Test.AtomicValue`
decoratorSamples :: Array Dec.Decorator
decoratorSamples =
    AV.decoratorSamples <>
    [ Dec.SDescription (RepMarkup "first line\nsecond line\n\nfourth line")
    , Dec.SDescription (RepMarkup "")
    , Dec.SProgress $ AV $ PText (RepMarkup "first line\nsecond line")
    , Dec.SProgress $ AV $ Error "first line\nsecond line"
    , Dec.SProgress $ LS $ LevelsI { reached : 20, levels : [ { maximum : 10, name : "first", date : Just $ rec 1 2 2024 }, { maximum : 30, name : "second", date : Nothing } ] }
    , Dec.SProgress $ LS $ LevelsI { reached : 0, levels : [] }
    , Dec.SProgress $ LS $ LevelsN { reached : 2.5, levels : [ { maximum : 1.5, name : "first", date : Nothing }, { maximum : 3.5, name : "second", date : Just $ rec 3 4 2025 } ] }
    , Dec.SProgress $ LS $ LevelsO { reached : 1, levels : [ { mbMaximum : Just 5, name : "known", date : Nothing }, { mbMaximum : Nothing, name : "unknown", date : Just $ rec 5 6 2023 } ] }
    , Dec.SProgress $ LS $ LevelsS { reached : 1, levels : [ { gives : "a sword", date : Nothing }, { gives : "a shield", date : Just $ rec 7 8 2022 } ] }
    , Dec.SProgress $ LS $ LevelsP { levels : [ { name : "first", proc : TDone, date : Just $ rec 1 1 2021, endDate : Nothing }, { name : "second", proc : TTodo, date : Nothing, endDate : Nothing }, { name : "both dates", proc : TDone, date : Just $ rec 2 3 2021, endDate : Just $ rec 4 5 2022 }, { name : "only end", proc : TCanceled, date : Nothing, endDate : Just $ rec 6 7 2023 }, { name : "", proc : TDoing, date : Nothing, endDate : Nothing } ] }
    ]
    where
        rec day mon year = { day, mon, year }


-- every decorator sample is in its own item, so that the ones with the same key don't replace each other
decoratorsReport :: RawReport
decoratorsReport =
    build
        [ Impl.Subject
            { id : Impl.SubjectId "subj"
            , name : RepMarkup "Subject"
            , stats : Stats.defaultStats
            , tabular : Tabular.fromArray' []
            , tags : []
            }
          /\
            [ Group.mkg [ "group" ] "Group"
              /\
                mapWithIndex
                    (\idx decorator -> Impl.Item
                        { title : RepMarkup $ "Item " <> show idx
                        , decorators : Decorators.fromArray' [ decorator ]
                        , tags : Tags.Tags ([] :: Array RawTag)
                        , tabular : Tabular.fromArray' []
                        }
                    )
                    decoratorSamples
            ]
        ]


-- every atomic value, and the texts which are written to properties in a special way
propertySamples :: Array AtomicValue
propertySamples =
    AV.samples <>
    [ PText (RepMarkup "first line\nsecond line\n\nfourth line")
    , PText (RepMarkup "")
    , PText (RepMarkup "plain text")
    , PText (RepMarkup "ABC. looks like a marker")
    , PText (RepMarkup "TXT. starts with the text marker")
    , PText (RepMarkup "ABC.")
    , PText (RepMarkup "+++ 2")
    ]


propertySampleKey :: Int -> String
propertySampleKey idx = "v" <> show idx


propertySamplesTabular :: Tabular.Tabular TabularValue
propertySamplesTabular =
    Tabular.fromArray' $ mapWithIndex (\idx value -> { key : propertySampleKey idx, label : propertySampleKey idx, value : TVAtomic value }) propertySamples


-- the subject, the group and its item have the samples as tabular values, the item also makes it a group in `.org` and `.smos`
propertiesReport :: RawReport
propertiesReport =
    build
        [ Impl.Subject
            { id : Impl.SubjectId "subj"
            , name : RepMarkup "Subject"
            , stats : Stats.defaultStats
            , tabular : propertySamplesTabular
            , tags : []
            }
          /\
            [ Group.setTabular propertySamplesTabular (Group.mkg [ "group" ] "Group")
              /\
                [ Impl.Item
                    { title : RepMarkup "Item"
                    , decorators : Decorators.empty
                    , tags : Tags.Tags ([] :: Array RawTag)
                    , tabular : propertySamplesTabular
                    }
                ]
            ]
        ]


-- the subject, `Group` and `Item` have their tabular values with the same keys as the samples, compared with the expected values (by key, since the order is not kept)
propertiesCameBack :: (AtomicValue -> AtomicValue) -> String -> Either ImportError RawReport -> Maybe String
propertiesCameBack expect exported = case _ of
    Left err -> Just $ "Parse failed: " <> printImportError err <> "\n" <> exported
    Right report ->
        let
            groups = Array.concat $ unfold report <#> \(_ /\ groupsWithItems) -> groupsWithItems
            mbSubjectTabular = Array.head (unfold report) <#> \(Impl.Subject subj /\ _) -> Tabular.items subj.tabular
            mbGroup = Array.find (\(Group group /\ _) -> unwrap group.title == "Group") groups
            mbGroupTabular = mbGroup <#> \(Group group /\ _) -> Tabular.items group.tabular
            mbItemTabular = mbGroup >>= \(_ /\ theItems) -> Array.find (\(Impl.Item i) -> unwrap i.title == "Item") theItems <#> \(Impl.Item i) -> Tabular.items i.tabular
            check place results idx sample =
                let expected = TVAtomic $ expect sample
                    key = propertySampleKey idx
                in case Array.find (\(Tabular.Item item) -> item.key == key) results of
                    Just (Tabular.Item item) | item.value == expected -> Nothing
                    Just (Tabular.Item item) -> Just $ "  " <> place <> " " <> key <> " " <> JSON.writeJSON expected <> "\n    came back as " <> JSON.writeJSON item.value
                    Nothing -> Just $ "  " <> place <> " " <> key <> " " <> JSON.writeJSON expected <> " is missing"
        in case mbSubjectTabular, mbGroupTabular, mbItemTabular of
            Just subjectResults, Just groupResults, Just itemResults ->
                case Array.catMaybes
                        $  mapWithIndex (check "subject" subjectResults) propertySamples
                        <> mapWithIndex (check "group" groupResults) propertySamples
                        <> mapWithIndex (check "item" itemResults) propertySamples of
                    [] -> Nothing
                    failures -> Just $ String.joinWith "\n" failures <> "\n" <> exported
            _, _, _ -> Just $ "No subject with the group `Group` with the item `Item` in:\n" <> exported


firstLineOnly :: AtomicValue -> AtomicValue
firstLineOnly = case _ of
    PText (RepMarkup text) -> PText $ RepMarkup $ maybe "" NEA.head $ NEA.fromArray $ String.split (String.Pattern "\n") text
    other -> other


spec :: Spec Unit
spec = do
    describe "atomic tabular values of the subjects, groups and items" do
        it "round-trip through ORG properties" do
            let exported = Org.toOrg @RR @Impl.SubjectId @RawTag @RawTag includeAll propertiesReport
            maybe (pure unit) fail $ propertiesCameBack identity exported
                (Org.fromOrg @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport)
        it "round-trip through SMOS properties (only the first line of the text)" do
            let exported = Smos.toSmos @RR @Impl.SubjectId @RawTag @RawTag includeAll propertiesReport
            maybe (pure unit) fail $ propertiesCameBack firstLineOnly exported
                (Smos.fromSmos @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport)
    describe "decorators" do
        it "round-trip through REP" do
            let repStr = Rep.toRep @RR @Impl.SubjectId @RawTag @RawTag includeAll decoratorsReport
            case (Rep.fromRep @RR @Impl.SubjectId @RawTag @RawTag repStr :: _ RawReport) of
                Left err -> fail $ "Parse failed: " <> printImportError err <> "\n" <> repStr
                Right report ->
                    let
                        items = Array.concat $ Array.concat $ unfold report <#> \(_ /\ groupsWithItems) -> groupsWithItems <#> \(_ /\ theItems) -> theItems
                        results = items <#> \(Impl.Item item) -> Decorators.toArray item.decorators <#> \(_ /\ decorator) -> decorator
                        -- `Decorator` has no `Eq` instance, so the values are compared as JSON
                        check sample result =
                            if [ JSON.writeJSON sample ] == (JSON.writeJSON <$> result)
                                then Nothing
                                else Just $ "  " <> JSON.writeJSON sample <> "\n    came back as " <> String.joinWith ", " (JSON.writeJSON <$> result)
                    in
                        if Array.length results /= Array.length decoratorSamples
                            then fail $ "Expected " <> show (Array.length decoratorSamples) <> " items, got " <> show (Array.length results) <> "\n" <> repStr
                            else case Array.catMaybes $ Array.zipWith check decoratorSamples results of
                                [] -> pure unit
                                failures -> fail $ String.joinWith "\n" failures <> "\n" <> repStr
    describe "tabular values" do
        it "round-trip through JSON" do
            let
                check sample = case (JSON.readJSON_ $ JSON.writeJSON sample) :: Maybe TabularValue of
                    Just result | result == sample -> Nothing
                    Just result -> Just $ JSON.writeJSON sample <> " came back as " <> JSON.writeJSON result
                    Nothing -> Just $ JSON.writeJSON sample <> " failed to be read back"
            case Array.mapMaybe check samples of
                [] -> pure unit
                failures -> fail $ "JSON:\n" <> String.joinWith "\n" failures
        it "round-trip through REP (subject, groups and items)" do
            let repStr = Rep.toRep @RR @Impl.SubjectId @RawTag @RawTag includeAll sampleReport
            case (Rep.fromRep @RR @Impl.SubjectId @RawTag @RawTag repStr :: _ RawReport) of
                Left err -> fail $ "Parse failed: " <> printImportError err <> "\n" <> repStr
                Right report ->
                    let
                        subjectsWithGroups = unfold report
                        subjectsTabulars = subjectsWithGroups <#> \(Impl.Subject subj /\ _) -> "subject" /\ Tabular.items subj.tabular
                        groups = Array.concat $ subjectsWithGroups <#> \(_ /\ groupsWithItems) -> groupsWithItems
                        groupsTabulars = groups <#> \(Group group /\ _) -> ("group " <> unwrap group.title) /\ Tabular.items group.tabular
                        itemsTabulars = Array.concat $ groups <#> \(_ /\ theItems) -> theItems <#> \(Impl.Item item) -> ("item " <> unwrap item.title) /\ Tabular.items item.tabular
                        -- the nested group has no tabular values
                        expected = subjectsTabulars <> Array.filter (\(place /\ _) -> place /= "group Nested Group") groupsTabulars <> itemsTabulars
                    in
                        if Array.length expected /= 4
                            then fail $ "Expected one subject, one group and two items with the tabular values, got: " <> String.joinWith ", " (expected <#> \(place /\ _) -> place)
                            else case Array.mapMaybe (\(place /\ tabItems) -> tabularCameBack place tabItems) expected of
                                [] -> pure unit
                                failures -> fail $ String.joinWith "\n" failures
