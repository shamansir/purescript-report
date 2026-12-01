module Test.Export.Org where

import Prelude

import Effect.Class (liftEffect)

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (contains, Pattern(..)) as String

import Test.Spec (Spec, it, describe)
import Test.Spec.Assertions (fail, shouldEqual) as A

import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

import Report (Report, unfold)
import Report.Group (Group(..))
import Report.GroupPath (pathToArray) as GP
import Report.Tabular (items) as Tabular
import Report.Decorator (get, Key(..), Decorator(..)) as Dec
import Report.Decorators.Task (TaskP(..))
import Report.Decorators.Progress (Progress(..), PValueTag(..))
import Report.AtomicValue (AtomicValue(..)) as AV
import Report.Decorators.Tags (RawTag)
import Report.Convert.Types (ImportError, printImportError)
import Report.Convert.Generic (RR, includeAll)
import Report.Convert.Org (fromOrg) as Org
import Report.Convert.Converter (Command(..), runCommand, defaultOptions, readReport, convertReport)
import Test.Export.RepDodo (repWithGroupTabular) as RepTest
import Report.Convert.Types (ImportError, printImportError, Input(..), Output(..))
import Report.Impl.Subject (SubjectId)
import Report.Core (ReportFormat(..), SDate(..), Relation(..), monthToInt) as CT
import Report.Decorators.Tabular.TabularValue (TabularValue(..)) as TV
import Report.Decorators.Tabular.Logbook (Logbook(..))
import Data.Tuple.Nested ((/\))
import Data.Tuple (snd) as Tuple

import Report.Impl.Subject (Subject(..)) as Impl
import Report.Impl.Group (Group) as Impl
import Report.Impl.Item (Item(..)) as Impl


simpleOrgSamplePath = "test/games-samples/simple.org" :: String


parseOrg :: String -> Either ImportError (Report (Impl.Subject SubjectId RawTag) Impl.Group (Impl.Item RawTag))
parseOrg = Org.fromOrg @RR @SubjectId @RawTag @RawTag


spec :: Spec Unit
spec =
    describe "org" do

        describe "import" do

            it "parses correct number of groups and items" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err ->
                        A.fail $ "Parse failed: " <> printImportError err
                    Right report -> do
                        let subjects = unfold report
                        Array.length subjects `A.shouldEqual` 1
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) -> do
                                -- Work, Work::Backlog, Personal
                                Array.length groups `A.shouldEqual` 3
                                -- Work: 2 leaf items
                                case Array.head groups of
                                    Nothing -> A.fail "No first group"
                                    Just (_ /\ items) ->
                                        Array.length items `A.shouldEqual` 2
                                -- Work::Backlog: 1 leaf item
                                case Array.index groups 1 of
                                    Nothing -> A.fail "No second group"
                                    Just (_ /\ items) ->
                                        Array.length items `A.shouldEqual` 1
                                -- Personal: 1 leaf item
                                case Array.index groups 2 of
                                    Nothing -> A.fail "No third group"
                                    Just (_ /\ items) ->
                                        Array.length items `A.shouldEqual` 1

            it "parses group paths correctly" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) -> do
                                case Array.head groups of
                                    Just (Group g0 /\ _) ->
                                        GP.pathToArray g0.path `A.shouldEqual` ["Work"]
                                    Nothing -> A.fail "No first group"
                                case Array.index groups 1 of
                                    Just (Group g1 /\ _) ->
                                        GP.pathToArray g1.path `A.shouldEqual` ["Work", "Backlog"]
                                    Nothing -> A.fail "No second group"
                                case Array.index groups 2 of
                                    Just (Group g2 /\ _) ->
                                        GP.pathToArray g2.path `A.shouldEqual` ["Personal"]
                                    Nothing -> A.fail "No third group"

            it "parses item titles correctly" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) -> do
                                case Array.head groups of
                                    Nothing -> A.fail "No groups"
                                    Just (_ /\ items) -> do
                                        case Array.head items of
                                            Just (Impl.Item i) -> unwrap i.title `A.shouldEqual` "Fix login bug"
                                            Nothing -> A.fail "No first item"
                                        case Array.index items 1 of
                                            Just (Impl.Item i) -> unwrap i.title `A.shouldEqual` "Write tests"
                                            Nothing -> A.fail "No second item"
                                case Array.index groups 1 of
                                    Nothing -> A.fail "No Backlog group"
                                    Just (_ /\ items) ->
                                        case Array.head items of
                                            Just (Impl.Item i) -> unwrap i.title `A.shouldEqual` "Refactor auth module"
                                            Nothing -> A.fail "No item in Backlog"
                                case Array.index groups 2 of
                                    Nothing -> A.fail "No Personal group"
                                    Just (_ /\ items) ->
                                        case Array.head items of
                                            Just (Impl.Item i) -> unwrap i.title `A.shouldEqual` "Learn PureScript"
                                            Nothing -> A.fail "No item in Personal"

            it "reads task states from heading keyword" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) -> do
                                case Array.head groups of
                                    Nothing -> A.fail "No Work group"
                                    Just (_ /\ items) -> do
                                        -- Fix login bug → DONE
                                        case Array.head items of
                                            Nothing -> A.fail "No first item"
                                            Just (Impl.Item item) ->
                                                case Dec.get Dec.KTask item.decorators of
                                                    Just (Dec.PTask TDone) -> pure unit
                                                    _ -> A.fail "Expected PTask TDone for Fix login bug"
                                        -- Write tests → TODO
                                        case Array.index items 1 of
                                            Nothing -> A.fail "No second item"
                                            Just (Impl.Item item) ->
                                                case Dec.get Dec.KTask item.decorators of
                                                    Just (Dec.PTask TTodo) -> pure unit
                                                    _ -> A.fail "Expected PTask TTodo for Write tests"
                                -- Learn PureScript → STARTED → TDoing
                                case Array.index groups 2 of
                                    Nothing -> A.fail "No Personal group"
                                    Just (_ /\ items) ->
                                        case Array.head items of
                                            Nothing -> A.fail "No item in Personal"
                                            Just (Impl.Item item) ->
                                                case Dec.get Dec.KTask item.decorators of
                                                    Just (Dec.PTask TDoing) -> pure unit
                                                    _ -> A.fail "Expected PTask TDoing for Learn PureScript"

            it "reads SCHEDULED timestamp into tabular" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) ->
                                case Array.head groups of
                                    Nothing -> A.fail "No Work group"
                                    Just (_ /\ items) ->
                                        -- "Write tests" is second item with SCHEDULED
                                        case Array.index items 1 of
                                            Nothing -> A.fail "No second item"
                                            Just (Impl.Item item) -> do
                                                let tabRows = Tabular.items item.tabular
                                                case Array.find (\r -> (unwrap r).key == "SCHEDULED") tabRows of
                                                    Nothing -> A.fail "No SCHEDULED tabular entry"
                                                    Just _  -> pure unit

            it "reads logbook into a Logbook tabular entry" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) ->
                                case Array.head groups of
                                    Nothing -> A.fail "No Work group"
                                    Just (_ /\ items) ->
                                        case Array.head items of
                                            Nothing -> A.fail "No first item"
                                            Just (Impl.Item item) -> do
                                                let tabRows = Tabular.items item.tabular
                                                case Array.find (\r -> (unwrap r).key == "logbook") tabRows of
                                                    Nothing -> A.fail "No logbook tabular entry"
                                                    Just logRow ->
                                                        case (unwrap logRow).value of
                                                            TV.TVLogbook (Logbook levels) -> do
                                                                Array.length levels `A.shouldEqual` 2
                                                                case Array.head levels of
                                                                    Nothing -> A.fail "No first level"
                                                                    Just lv -> lv.task `A.shouldEqual` TDone
                                                            _ -> A.fail "Expected Logbook in logbook tabular"

            it "reads tags from heading suffix" do
                fileText <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case parseOrg fileText of
                    Left err -> A.fail $ printImportError err
                    Right report -> do
                        let subjects = unfold report
                        case Array.head subjects of
                            Nothing -> A.fail "No subjects"
                            Just (_ /\ groups) ->
                                case Array.head groups of
                                    Nothing -> A.fail "No Work group"
                                    Just (_ /\ items) ->
                                        case Array.head items of
                                            Nothing -> A.fail "No first item"
                                            Just (Impl.Item item) ->
                                                let tags = unwrap item.tags
                                                in Array.length tags `A.shouldEqual` 1

            it "reads value and decorator properties into decorators" do
                case parseOrg orgWithProperties of
                    Left err -> A.fail $ printImportError err
                    Right report ->
                        case Array.head (unfold report) >>= Tuple.snd >>> Array.head >>= Tuple.snd >>> Array.head of
                            Nothing -> A.fail "No first item"
                            Just (Impl.Item item) -> do
                                case Dec.get (Dec.KProgress $ PValueTag "PI") item.decorators of
                                    Just (Dec.SProgress (AV (AV.ToGetI { got, total }))) -> (got /\ total) `A.shouldEqual` (3 /\ 10)
                                    _ -> A.fail "Expected `RAV_TOGETI` to be read as `ToGetI`"
                                case Dec.get (Dec.KProgress $ PValueTag "MESI") item.decorators of
                                    Just (Dec.SProgress (AV (AV.MeasuredI { amount, measure }))) -> (amount /\ measure) `A.shouldEqual` (12 /\ "km")
                                    _ -> A.fail "Expected lower-case `rav_mesi` to be read as `MeasuredI`"
                                case Dec.get (Dec.KProgress $ PValueTag "RELT") item.decorators of
                                    Just (Dec.SProgress (AV (AV.RelTime CT.RMoreThan { hrs }))) -> hrs `A.shouldEqual` 40
                                    _ -> A.fail "Expected `RAV_RELTIME` to be read as `RelTime`"
                                case Dec.get Dec.KDescription item.decorators of
                                    Just (Dec.SDescription desc) -> unwrap desc `A.shouldEqual` "Some details"
                                    _ -> A.fail "Expected `RDC_DESCRIPTION` to be read as a decorator"
                                case Dec.get Dec.KTask item.decorators of
                                    Just (Dec.PTask task) -> task `A.shouldEqual` TTodo -- from the heading, not from the `rdc_task` property
                                    _ -> A.fail "Expected a task from the heading"

        describe "export" do

            it "writes the atomic tabular values of the groups" do
                case convertReport CT.Org <$> readReport CT.Rep RepTest.repWithGroupTabular of
                    Left err -> A.fail $ printImportError err
                    Right exported -> do
                        let shouldContain str =
                                if String.contains (String.Pattern str) exported then pure unit
                                else A.fail $ "Expected `" <> str <> "` in:\n" <> exported
                        shouldContain ":RTB_year: YER. 2017"
                        shouldContain ":RTB_owned: BOL. true"

            it "writes the scheduled dates of the items as planning lines" do
                orgStr <- liftEffect $ readTextFile UTF8 simpleOrgSamplePath
                case convertReport CT.Org <$> readReport CT.Org orgStr of
                    Left err -> A.fail $ printImportError err
                    Right exported ->
                        if String.contains (String.Pattern "\nSCHEDULED: <2025-01-20>\n") exported then pure unit
                        else A.fail $ "Expected the `SCHEDULED` planning line in:\n" <> exported

            let options = defaultOptions

            it "org→smos includes task state-history entries" do
                let cmdToRun = Convert
                        { from: CT.Org, to: CT.Smos }
                        { input: FileInput simpleOrgSamplePath, output: NullOutput }
                        []
                commandResult <- liftEffect $ runCommand options cmdToRun
                either
                    (\err -> A.fail $ "Failed: " <> printImportError err)
                    (\(_ /\ smosStr) -> do
                        String.contains (String.Pattern "state: DONE") smosStr `A.shouldEqual` true
                        String.contains (String.Pattern "state: TODO") smosStr `A.shouldEqual` true
                        String.contains (String.Pattern "state: STARTED") smosStr `A.shouldEqual` true
                    )
                    commandResult

            it "org→smos includes logbook entries" do
                let cmdToRun = Convert
                        { from: CT.Org, to: CT.Smos }
                        { input: FileInput simpleOrgSamplePath, output: NullOutput }
                        []
                commandResult <- liftEffect $ runCommand options cmdToRun
                either
                    (\err -> A.fail $ "Failed: " <> printImportError err)
                    (\(_ /\ smosStr) ->
                        String.contains (String.Pattern "logbook:") smosStr `A.shouldEqual` true
                    )
                    commandResult

            it "org→smos includes SCHEDULED timestamps" do
                let cmdToRun = Convert
                        { from: CT.Org, to: CT.Smos }
                        { input: FileInput simpleOrgSamplePath, output: NullOutput }
                        []
                commandResult <- liftEffect $ runCommand options cmdToRun
                either
                    (\err -> A.fail $ "Failed: " <> printImportError err)
                    (\(_ /\ smosStr) ->
                        String.contains (String.Pattern "SCHEDULED") smosStr `A.shouldEqual` true
                    )
                    commandResult


orgWithProperties :: String
orgWithProperties = """* Work
** TODO Measure things
   :PROPERTIES:
   :Title: Measure things
   :RAV_TOGETI: 3 10
   :rav_mesi: 12 km
   :RAV_RELTIME: more_than 40:00:00
   :RDC_DESCRIPTION: Some details
   :rdc_task: DONE
   :END:
"""
