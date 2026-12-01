module Test.Export.RepDodo where

import Prelude

import Effect.Class (liftEffect)

import Yoga.JSON (readJSON, writeJSON) as JSON
import Foreign (ForeignError, renderForeignError) as F

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either)
import Data.List.NonEmpty as NEL
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String as String

import Test.Spec (Spec, it, itOnly, describe)
import Test.Spec.Assertions (fail, shouldEqual) as A

import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

import Test.Utils (shouldEqual) as U

import GameLog.Dhall (FromDhall, dhallToAchievements) as GL
import GameLog.Types.Game (GameId, GameTag) as GL
import GameLog.Types.ManyGamesStats (GamesReport, fromArray, RawAchievements) as GL
import GameLog.Types.Achievement (Tag) as GL

import Report (toReport, unfold)
import Report.Group (Group(..))
import Report.Tabular (Item(..), items) as Tabular
import Report.AtomicValue (AtomicValue(..)) as AV
import Report.Decorators.Tabular.TabularValue (TabularValue(..)) as TV
import Report.Convert.Generic (RR, RawReport) as R
import Report.Convert.Rep (fromRep) as I
import Report.Impl.Subject (SubjectId)
import Report.Decorators.Tags (RawTag)
import Data.Tuple (fst, snd) as Tuple
import Data.Tuple.Nested ((/\))
import Report.Convert.Types (ImportError, printImportError)
import Report.Convert.Generic (includeAll) as R
import Report.Convert.Rep (toRep) as D
import Report.Convert.Rep.Import (fromRepP) as I
import Report.Convert.Rep.Keys (TriMarker(..)) as K


onlyFewGamesFilePath = "test/games-samples/only-few-games.fromDhall.json" :: String


type FE a = Either (NEL.NonEmptyList F.ForeignError) a


spec :: Spec Unit
spec =
    describe "convert" do
      it "to `rep` (plain)" do
        fileText <- liftEffect $ readTextFile UTF8 onlyFewGamesFilePath
        let (eDhallGameCollection :: FE GL.FromDhall) = JSON.readJSON fileText
        either
            (\errors -> A.fail $ "Errors: " <> (String.joinWith "\n" $ F.renderForeignError <$> NEL.toUnfoldable errors))
            (\dhallGameCollection -> do
                let gameCollection  = GL.dhallToAchievements dhallGameCollection
                let (glReport :: GL.GamesReport) = toReport $ GL.fromArray gameCollection
                let reportRep = D.toRep @GL.RawAchievements @GL.GameId @GL.GameTag @GL.Tag R.includeAll glReport
                reportRep `U.shouldEqual` expectedRepAstralChain
            )
            eDhallGameCollection

      it "group tabular values round-trip through `rep`" do
        let
          readRaw :: String -> Either ImportError R.RawReport
          readRaw = I.fromRep @R.RR @SubjectId @RawTag @RawTag
          groupTabular src =
            readRaw src
              <#> unfold
              <#> map Tuple.snd
              <#> Array.concat
              <#> map (Tuple.fst >>> \(Group group) -> unwrap group.title /\ (tabularItem <$> Tabular.items group.tabular))
          -- `AtomicValue` has no `Show` instance, so the values are compared as JSON
          tabularItem (Tabular.Item { key, label, value }) = key /\ label /\ case value of
            TV.TVAtomic aval -> Just $ JSON.writeJSON aval
            _ -> Nothing
          expected =
            [ "Switch" /\
                [ "year"  /\ "Release Year" /\ Just (JSON.writeJSON $ AV.PYear 2017)
                , "owned" /\ "Owned"        /\ Just (JSON.writeJSON $ AV.PBoolean true)
                ]
            , "Empty" /\ []
            ]
        case groupTabular repWithGroupTabular of
          Left err -> A.fail $ "Parse failed: " <> printImportError err
          Right groups -> do
            -- `path` and `index` are generated, so they are not the part of the group's tabular
            groups `A.shouldEqual` expected
            case readRaw repWithGroupTabular of
              Left err -> A.fail $ "Parse failed: " <> printImportError err
              Right report ->
                case groupTabular $ D.toRep @R.RR @SubjectId @RawTag @RawTag R.includeAll report of
                  Left err -> A.fail $ "Parse of the exported `rep` failed: " <> printImportError err
                  Right exportedGroups -> exportedGroups `A.shouldEqual` expected

      it "from `rep` (plain)" do
        let
          __rawValue :: forall r. { rawValue :: NonEmptyArray String | r } -> String
          __rawValue = _.rawValue >>> NEA.head
          __rawValueN :: forall r. Int -> { rawValue :: NonEmptyArray String | r } -> Maybe String
          __rawValueN n = _.rawValue >>> flip NEA.index n
        case I.fromRepP expectedRepAstralChain of
          Left err ->
            A.fail $ "Parse failed: " <> printImportError err
          Right subjects -> do
            -- one subject
            Array.length subjects `A.shouldEqual` 1
            case Array.head subjects of
              Nothing -> A.fail "No subjects parsed"
              Just subj -> do
                -- subject name and tabulars
                subj.name `A.shouldEqual` "Astral Chain"
                Array.length subj.tabulars `A.shouldEqual` 3
                (_.name     <$> Array.head subj.tabulars) `A.shouldEqual` Just "Platform"
                (_.id       <$> Array.head subj.tabulars) `A.shouldEqual` Just (Just "platform")
                (__rawValue <$> Array.head subj.tabulars) `A.shouldEqual` Just "Switch"
                -- (_.name     <$> Array.index subj.tabulars 1) `A.shouldEqual` Just "Id"
                -- (_.id       <$> Array.index subj.tabulars 1) `A.shouldEqual` Just (Just "id")
                -- (__rawValue <$> Array.index subj.tabulars 1) `A.shouldEqual` Just "DHL:astral-chain"
                (_.name     <$> Array.index subj.tabulars 2) `A.shouldEqual` Just "Tracked At"
                (_.id       <$> Array.index subj.tabulars 2) `A.shouldEqual` Just (Just "trackedAt")
                (__rawValue <$> Array.index subj.tabulars 2) `A.shouldEqual` Just "<2025-08-12>"
                -- 16 groups in flat list (subjects + nested all at same level)
                Array.length subj.groups `A.shouldEqual` 16
                -- first group: File
                case Array.head subj.groups of
                  Nothing -> A.fail "No groups parsed"
                  Just g0 -> do
                    g0.title  `A.shouldEqual` "File"
                    g0.depth  `A.shouldEqual` 1
                    g0.pathId `A.shouldEqual` Just "00-file"
                    g0.path   `A.shouldEqual` ["00-file"]
                    Array.length g0.tabulars `A.shouldEqual` 2
                    (_.name     <$> Array.head g0.tabulars) `A.shouldEqual` Just "Path"
                    (__rawValue <$> Array.head g0.tabulars) `A.shouldEqual` Just "00-file"
                    -- 8 items in File (no subgroups)
                    Array.length g0.items `A.shouldEqual` 8
                    case Array.head g0.items of
                      Nothing -> A.fail "No items in File group"
                      Just item0 -> do
                        item0.title `A.shouldEqual` "Time"
                        (_.marker   <$> Array.head item0.decorators) `A.shouldEqual` Just (K.TM "TIM")
                        (__rawValue <$> Array.head item0.decorators) `A.shouldEqual` Just "07:54:00"
                    case Array.last g0.items of
                      Nothing -> A.fail "No last item in File group"
                      Just item7 -> do
                        item7.title `A.shouldEqual` "Play Style"
                        (__rawValue <$> Array.head item7.decorators) `A.shouldEqual` Just "Pt Standard"
                -- Stats group: 1 item only (Hero/Weapons/… are separate groups in flat list)
                case Array.index subj.groups 1 of
                  Nothing -> A.fail "No Stats group"
                  Just g1 -> do
                    g1.title `A.shouldEqual` "Stats"
                    g1.depth `A.shouldEqual` 1
                    g1.path  `A.shouldEqual` ["01-stats"]
                    Array.length g1.items `A.shouldEqual` 1
                    case Array.head g1.items of
                      Nothing -> A.fail "No items in Stats group"
                      Just item0 -> do
                        item0.title `A.shouldEqual` "Order Completion"
                        (_.marker   <$> Array.head item0.decorators) `A.shouldEqual` Just (K.TM "GTI")
                        (__rawValue <$> Array.head item0.decorators) `A.shouldEqual` Just "67 185"
                -- depth-2 group carries path built from parent + self
                case Array.index subj.groups 2 of
                  Nothing -> A.fail "No Hero group"
                  Just g2 -> do
                    g2.title `A.shouldEqual` "Hero"
                    g2.depth `A.shouldEqual` 2
                    g2.path  `A.shouldEqual` ["01-stats", "00-hero"]
                -- depth-2 group carries path built from parent + self
                case Array.index subj.groups 4 of
                  Nothing -> A.fail "No Basic group"
                  Just g4 -> do
                    g4.title `A.shouldEqual` "Basic"
                    g4.depth `A.shouldEqual` 2
                    g4.path  `A.shouldEqual` ["01-stats", "02-basic"]
                    case Array.index g4.items 1 of
                      Nothing -> A.fail "No items in Basic group"
                      Just item1 -> do
                        item1.title `A.shouldEqual` "Red Cases Closed"
                        (_.marker      <$> Array.head item1.decorators) `A.shouldEqual` Just (K.TM "LVI")
                        (__rawValue    <$> Array.head item1.decorators) `A.shouldEqual` Just "90"
                        (__rawValueN 1 =<< Array.head item1.decorators) `A.shouldEqual` Just "1 Lvl. 1"
                        (__rawValueN 4 =<< Array.head item1.decorators) `A.shouldEqual` Just "131 Lvl. Max"
                    case Array.index g4.items 3 of
                      Nothing -> A.fail "No items in Basic group"
                      Just item3 -> do
                        item3.title `A.shouldEqual` "Sword Scholar"
                        (_.marker   <$> Array.head item3.decorators) `A.shouldEqual` Just (K.TM "GTI")
                        (__rawValue <$> Array.head item3.decorators) `A.shouldEqual` Just "0 1"
                -- depth-3 group carries full three-segment path
                case Array.index subj.groups 5 of
                  Nothing -> A.fail "No Chapters group"
                  Just g5 -> do
                    g5.title `A.shouldEqual` "Chapters"
                    g5.depth `A.shouldEqual` 3
                    g5.path  `A.shouldEqual` ["01-stats", "02-basic", "00-chapters"]
                    Array.length g5.items `A.shouldEqual` 11
                -- depth-3 group under a different depth-2 parent has its own distinct path
                case Array.index subj.groups 15 of
                  Nothing -> A.fail "No Photo group"
                  Just g15 -> do
                    g15.title `A.shouldEqual` "Photo"
                    g15.depth `A.shouldEqual` 3
                    g15.path  `A.shouldEqual` ["01-stats", "05-unique", "06-photo"]


repWithGroupTabular :: String
repWithGroupTabular = """SBJ. Games // games
    GRP. Switch // switch
    - Path // path
    ; TXT. switch
    - Index // index
    ; INT. 0
    - Release Year // year
    ; YER. 2017
    - Owned // owned
    ; BOL. true
        Zelda
    GRP. Empty // empty
    - Path // path
    ; TXT. empty
    - Index // index
    ; INT. 1
        Tetris
"""


expectedRepAstralChain = """SBJ. Astral Chain // DHL:astral-chain
# Dhall
# Switch
- Platform // platform
; TXT. Switch
- Playtime // playtime
; REL. > 40:00:00
- Tracked At // trackedAt
; DAT. <2025-08-12>
    GRP. File // 00-file
    - Path // path
    ; TXT. 00-file
    - Index // index
    ; INT. 0
        Time
        : TIM. 07:54:00
        Duration
        : TIM. 36:48:56
        Date
        : DAT. <2001-01-11>
        Name
        : TXT. File 11
        Chapter
        : TXT. Reckoning
        Rank
        : TXT. Riotsu
        Grade
        : TXT. Expert
        Play Style
        : TXT. Pt Standard
    GRP. Stats // 01-stats
    - Path // path
    ; TXT. 01-stats
    - Index // index
    ; INT. 1
        Order Completion
        : GTI. 67 185
        GRP. Hero // 00-hero
        - Path // path
        ; TXT. 01-stats 00-hero
        - Index // index
        ; INT. 2
            Health
            : RGI. 1200 1200
            Resonance
            : PCN. 1.0
            ATK
            : INT. 50
            Money
            : MSI. 628 G
            Gene Codes
            : INT. 514
            Duty Evaluation
            : INT. 41832
            Order Completion
            : PCN. 0.36
        GRP. Weapons // 01-weapons
        - Path // path
        ; TXT. 01-stats 01-weapons
        - Index // index
        ; INT. 3
            X-Baton Level
            : INT. 6
            Baton Atk
            : INT. 130
            Blaster Atk
            : INT. 58
            Gladius Atk
            : INT. 282
            Limiter Refill
            : PCN. 1.1
            Command Skills Unlocked
            : INT. 5
            Legatus Level
            : INT. 4
            AED Recovery
            : PCN. 1.0
            AED Speed
            : MSI. 7 sec
            Limiter Max
            : INT. 130
            Additional AED Batteries
            : INT. 1
        GRP. Basic // 02-basic
        - Path // path
        ; TXT. 01-stats 02-basic
        - Index // index
        ; INT. 4
            All Pure Platinum
            : GTI. 0 1
            Red Cases Closed
            : LVI. 90
            >>> 1 Lvl. 1
            >>> 25 Lvl. 2
            >>> 50 Lvl. 3
            >>> 131 Lvl. Max
            Blue Cases Closed
            : LVI. 68
            >>> 1 Lvl. 1
            >>> 25 Lvl. 2
            >>> 50 Lvl. 3
            >>> 87 Lvl. 4
            Sword Scholar
            : GTI. 0 1
            Sword Master
            : GTI. 0 1
            Arrow Scholar
            : GTI. 1 1
            Arrow Master
            : GTI. 0 1
            Arm Scholar
            : GTI. 1 1
            Arm Master
            : GTI. 0 1
            Beast Scholar
            : GTI. 1 1
            Beast Master
            : GTI. 0 1
            Axe Scholar
            : GTI. 0 1
            Axe Master
            : GTI. 0 1
            Legionis Dominus
            : GTI. 0 0
            X-Baton Master
            : GTI. 0 0
            Legatus Master
            : GTI. 0 0
            GRP. Chapters // 00-chapters
            - Path // path
            ; TXT. 01-stats 02-basic 00-chapters
            - Index // index
            ; INT. 5
                Startup
                : GTI. 1 1
                Awake
                : GTI. 1 1
                Link
                : GTI. 1 1
                Siedge
                : GTI. 1 1
                Accord
                : GTI. 1 1
                Complicit
                : GTI. 1 1
                Wild
                : GTI. 1 1
                Peace
                : GTI. 1 1
                Salvation
                : GTI. 1 1
                Madness
                : GTI. 1 1
                Reckoning
                : GTI. 1 1
            GRP. S+ // 01-s-plus
            - Path // path
            ; TXT. 01-stats 02-basic 01-s-plus
            - Index // index
            ; INT. 6
                Startup
                : GTI. 0 1
                Awake
                : GTI. 0 1
                Link
                : GTI. 0 1
                Siedge
                : GTI. 0 1
                Accord
                : GTI. 0 1
                Complicit
                : GTI. 0 1
                Wild
                : GTI. 0 1
                Peace
                : GTI. 0 1
                Salvation
                : GTI. 0 1
                Madness
                : GTI. 0 1
                Reckoning
                : GTI. 0 1
            GRP. Rank // 03-rank
            - Path // path
            ; TXT. 01-stats 02-basic 03-rank
            - Index // index
            ; INT. 7
                Silver
                : GTI. 0 0
                Gold
                : GTI. 0 0
                Platinum
                : GTI. 0 0
                Pure Platinum
                : GTI. 0 0
        GRP. Combat // 03-combat
        - Path // path
        ; TXT. 01-stats 03-combat
        - Index // index
        ; INT. 8
            Chimeradicator
            : LVI. 781
            >>> 100 Lvl. 1
            >>> 800 Lvl. 2
            >>> 3000 Lvl. 3
            Itemanical
            : LVI. 300
            >>> 30 Lvl. 1
            >>> 300 Lvl. 2
            Round Sword Master
            : GTI. 5 30
            Triple Sword Master
            : GTI. 0 30
            Slow Shot Master
            : GTI. 7 30
            Air Shot Master
            : GTI. 30 30
            Gravity Storm Master
            : GTI. 0 30
            Round Bullet Master
            : GTI. 0 30
            Howl Master
            : GTI. 7 30
            Chain Drive Master
            : GTI. 7 30
            Crash Bomb Master
            : GTI. 0 30
            Blue Shield Master
            : GTI. 0 30
            Hit Rush Master
            : GTI. 9 30
            Auto-Bind Master
            : GTI. 4 30
            Speed Start Master
            : GTI. 0 30
            Sync Keep Master
            : GTI. 0 30
            Power Charge Master
            : GTI. 30 30
            Sync Attack Master
            : GTI. 30 30
            Chain Jump Attack Master
            : GTI. 30 30
            Chain Counter Attack Master
            : GTI. 18 30
            Finishing Move Master
            : GTI. 30 30
            Fusion Master
            : GTI. 2 10
            Stealth Bind Master
            : GTI. 27 30
            Simply Stunning
            : GTI. 30 30
            Baton Maniac
            : GTI. 50000 50000
            Blaster Maniac
            : GTI. 40354 50000
            Gladius Maniac
            : GTI. 50000 50000
            Sharpshooter
            : GTI. 10 10
            Absolute K-9 Unit
            : GTI. 3 10
            Armed & Dangerous
            : GTI. 5 10
            Parry Professional
            : GTI. 0 10
            Ted's Best Customer
            : GTI. 0 5
        GRP. Collection // 04-collection
        - Path // path
        ; TXT. 01-stats 04-collection
        - Index // index
        ; INT. 9
            Supply Snatcher
            : LVI. 201
            >>> 1 Lvl. 1
            >>> 120 Lvl. 2
            >>> 327 Max
            Finders Keepers
            : LVI. 69
            >>> 1 Lvl. 1
            >>> 152 Lvl. 2
            Red Matter Reducer
            : GTI. 1000 1000
            ???
            : UNK. .
            ???
            : UNK. .
            Know Your Enemy
            : LVI. 14
            >>> 1 Lvl. 1
            >>> 30 Lvl. 2
            >>> 80 Lvl. 3
            >>> 167 Lvl. 4
            People Watcher
            : GTI. 1 20
            It's Who You Know
            : GTI. 1 40
            Ask Tourist
            : GTI. 2 28
            Blueshifter
            : LVI. 30
            >>> 1 Lvl. 1
            >>> 10 Lvl. 2
            >>> 30 Lvl. 3
            Retirement Fund
            : LVI. 380128
            >>> 10000 Lvl. 1
            >>> 100000 Lvl. 2
            >>> 500000 Lvl. 3
            Gene Code Glutton
            : LVI. 33814
            >>> 1000 Lvl. 1
            >>> 10000 Lvl. 2
            >>> 100000 Lvl. 3
            Hard Worker
            : GTI. 100000 100000
            Model Officer
            : GTI. 465057 500000
            Long Arm of the Law
            : GTI. 465057 2000000
            Ark Beautification Society
            : GTI. 10 10
            ???
            : UNK. .
            ???
            : UNK. .
            Fashionista
            : GTI. 13 39
            GRP. Red Matter Remover // 00-red-matter
            - Path // path
            ; TXT. 01-stats 04-collection 00-red-matter
            - Index // index
            ; INT. 10
                File 01
                : GTI. 0 1
                File 02
                : GTI. 0 1
                File 03
                : GTI. 1 1
                File 04
                : GTI. 1 1
                File 05
                : GTI. 0 1
                File 06
                : GTI. 1 1
                File 07
                : GTI. 1 1
                File 08
                : GTI. 0 1
                File 09
                : GTI. 1 1
                File 10
                : GTI. 1 1
                File 11
                : GTI. 0 1
            GRP. Slime Splatter // 01-slime
            - Path // path
            ; TXT. 01-stats 04-collection 01-slime
            - Index // index
            ; INT. 11
                File 01
                : GTI. 0 1
                File 02
                : GTI. 0 1
                File 03
                : GTI. 0 1
                File 04
                : GTI. 0 1
                File 05
                : GTI. 0 1
                File 06
                : GTI. 0 1
                File 07
                : GTI. 0 1
                File 08
                : GTI. 0 1
                File 09
                : GTI. 0 1
                File 10
                : GTI. 0 1
                File 11
                : GTI. 0 1
            GRP. Feline Friend // 02-feline
            - Path // path
            ; TXT. 01-stats 04-collection 02-feline
            - Index // index
            ; INT. 12
                File 01
                : GTI. 0 1
                File 02
                : GTI. 0 1
                File 03
                : GTI. 0 1
                File 04
                : GTI. 1 1
                File 05
                : GTI. 0 1
                File 06
                : GTI. 1 1
                File 07
                : GTI. 1 1
                File 08
                : GTI. 1 1
                File 09
                : GTI. 0 1
                File 10
                : GTI. 0 1
                File 11
                : GTI. 0 1
            GRP. Nature Calls // 03-nature
            - Path // path
            ; TXT. 01-stats 04-collection 03-nature
            - Index // index
            ; INT. 13
                HQ
                : CMP. TODO
                File 01
                : GTI. 0 1
                File 02
                : GTI. 0 1
                File 03
                : GTI. 1 1
                File 04
                : GTI. 1 1
                File 05
                : GTI. 1 1
                File 06
                : GTI. 0 1
                File 07
                : GTI. 1 1
                File 08
                : GTI. 0 1
                File 09
                : GTI. 1 1
                File 10
                : GTI. 1 1
                File 11
                : GTI. 1 1
        GRP. Unique // 05-unique
        - Path // path
        ; TXT. 01-stats 05-unique
        - Index // index
        ; INT. 14
            A Who's Who of Hermits
            : GTI. 0 0
            Lappy's Helium Hullaballoo
            : GTI. 0 0
            Sweet Release
            : GTI. 0 0
            Summer Avalanche
            : GTI. 0 0
            Serious Student
            : CMP. DONE
            Doggy Door
            : GTI. 0 0
            Amateur Photographer
            : GTI. 1 1
            Precious Memories
            : GTI. 24 36
            ???
            : UNK. .
            ???
            : UNK. .
            ???
            : UNK. .
            Astral Perfection
            : GTI. 0 0
            GRP. Photo // 06-photo
            - Path // path
            ; TXT. 01-stats 05-unique 06-photo
            - Index // index
            ; INT. 15
                I See You!
                : GTI. 0 0
                Daddy Dearest
                : GTI. 0 0
                Major Malfunction
                : GTI. 0 0
                Get Me Down!
                : GTI. 0 0
                Get Well Soon
                : GTI. 0 0
                Uppers Delight
                : GTI. 0 0
                Do NOT show Marie!
                : GTI. 0 0
                Hello, Partner!
                : GTI. 0 0
                Best Friends!
                : GTI. 0 0
                Packing Heat!
                : GTI. 0 0
                Comfort and Justice!
                : GTI. 0 0""" :: String