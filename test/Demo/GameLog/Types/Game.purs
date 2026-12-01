module GameLog.Types.Game where

import Prelude

import Report.Markup (RepMarkup(..), fromPlainText)

import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, unwrap)
import Data.String as String
import Data.Tuple.Nested ((/\), type (/\))
import Data.Int as Int

import Yoga.JSON (class WriteForeign, writeImpl)

import Report.Class
import Report.Core as CT
import Report.Chain (Chain(..))
import Report.Chain as Chain
import Report.Decorators.Stats (Stats)
import Report.Convert.Keyed (class EncodableKey, encodeKey, decodeKey)
import Report.Tabular as Tabular
import Report.Decorator (Decorator(..))
import Report.Decorators.Tabular.TabularValue as TV
import Report.AtomicValue (AtomicValue(..)) as AV
import Report.Decorators.Progress (Progress(..))

import GameLog.Types as GLT

{- Game -}


data GameId
    = DHL String
    | LGS String (Maybe GLT.Platform)
    | BLG String GLT.Platform
    | IBL Int (Maybe GLT.Platform)
    | EPC String
    | REP String


derive instance Eq GameId
derive instance Ord GameId


data Source
    = S_Dhall
    | S_IBL
    | S_Logseq
    | S_Backloggery


derive instance Eq Source
derive instance Ord Source


allSources = [ S_Dhall, S_IBL, S_Logseq, S_Backloggery ] :: Array Source


newtype Game =
    Game
        { name :: String
        , gameId :: GameId
        , mbPlatform :: Maybe GLT.Platform
        , mbSource :: Maybe Source
        , mbTrackedAt :: Maybe CT.SDate
        , mbPlaytime :: Maybe (CT.Relation /\ CT.STimeRec)
        , stats :: Stats
        }


derive instance Newtype Game _
instance Eq Game where eq a b = toUniqueKey a == toUniqueKey b
instance Ord Game where compare a b = compare (toUniqueKey a) (toUniqueKey b)


toUniqueKey :: Game -> String
toUniqueKey game = gameName game <> " :: " <> encodeKey (gameId game)


gameName :: Game -> String
gameName = unwrap >>> _.name


gameId :: Game -> GameId
gameId = unwrap >>> _.gameId



data GameTag
    = PlatformTag GLT.Platform
    | SourceTag Source


allTags :: Array GameTag
allTags =
    ( SourceTag <$> allSources )
    <>
    ( PlatformTag <$> GLT.allPlatforms )


derive instance Eq GameTag


instance IsTag GameTag where
    tagContent :: GameTag -> Chain String
    tagContent = End <<< case _ of
        PlatformTag platform -> show platform
        SourceTag source ->
            case source of
                S_Dhall -> "Dhall"
                S_Logseq -> "LSeq"
                S_IBL -> "IBL"
                S_Backloggery -> "BLG"
    tagColors :: GameTag -> TagColors
    tagColors = case _ of
        PlatformTag _ ->
            { background : "transparent"
            , text : "black"
            , border : "black"
            }
        SourceTag _ ->
            { background : "lightgray"
            , text : "white"
            , border : "gray"
            }


instance ConvertTo (Chain String) GameTag where
    convertTo :: GameTag -> Chain String
    convertTo = encodeGameTag >>> End


instance ConvertFrom (Chain String) GameTag where
    convertFrom :: Chain String -> Maybe GameTag
    convertFrom = decodeGameTag <<< Chain.last


instance LimitedSet GameTag where
    values :: Array GameTag
    values = allTags


instance EncodableKey GameId where
    encodeKey = case _ of
        DHL code -> "DHL:" <> code
        LGS code mbPlatform ->
            "LGS:" <> code <> maybe "" (\p -> ":" <> GLT.encodePlatform p) mbPlatform
        BLG code platform ->
            "BLG:" <> code <> ":" <> GLT.encodePlatform platform
        IBL id mbPlatform ->
            "IBL:" <> show id <> maybe "" (\p -> ":" <> GLT.encodePlatform p) mbPlatform
        EPC code ->
            "EPC:" <> code
        REP code ->
            "REP:" <> code
    decodeKey str =
        let
            src  = str # String.take 3
            tail = str # String.drop 4
        in case src of
            "REP" -> if tail /= "" then Just $ REP tail else Nothing
            "DHL" -> if tail /= "" then Just $ DHL tail else Nothing
            "LGS" ->
                if tail /= "" then
                    case loadPlatform tail of
                        Just (code /\ mbPlatform) -> Just $ LGS code mbPlatform
                        Nothing -> Nothing
                else Nothing
            "BLG" -> if tail /= "" then
                    case loadPlatform tail of
                        Just (code /\ Just platform) -> Just $ BLG code platform
                        Just (code /\ Nothing) -> Nothing
                        Nothing -> Nothing
                else Nothing
            "IBL" ->
                if tail /= "" then
                    case loadPlatform tail of
                        Just (code /\ mbPlatform) -> Int.fromString code <#> \icode -> IBL icode mbPlatform
                        Nothing -> Nothing
                else Nothing
            "EPC" -> if tail /= "" then Just $ EPC tail else Nothing
            _ -> Nothing
        where
            loadPlatform tail =
                case String.split (String.Pattern ":") tail of
                    [ id, platform ] -> Just $ id /\ (Just $ GLT.parsePlatform platform)
                    [ id ] -> Just $ id /\ Nothing
                    _ -> Nothing


instance HasTabular Game where
    i_tabular (Game gameRec) =
        Tabular.empty
            -- # Tabular.insert "name" (AV.PText gameRec.name)
            # case gameRec.mbPlatform of
                Nothing -> identity
                Just thePlatform ->
                    Tabular.insert' "platform" "Platform" $ TV.TVAtomic $ AV.PText $ fromPlainText $ GLT.encodePlatform thePlatform
            # case gameRec.mbPlaytime of
                Nothing -> identity
                Just (relation /\ thePlaytime) ->
                    Tabular.insert' "playtime" "Playtime" $ TV.TVAtomic $ AV.RelTime relation thePlaytime
            # case gameRec.mbTrackedAt of
                Nothing -> identity
                Just trackedAt ->
                    Tabular.insert' "trackedAt" "Tracked At" $ TV.TVAtomic $ AV.OnDate trackedAt


instance WriteForeign GameTag where
    writeImpl = tagContent >>> writeImpl


instance ConvertTo String GameId where convertTo = encodeKey
instance ConvertFrom String GameId where convertFrom = decodeKey


instance IsSubjectId GameId Game where
    s_id = unwrap >>> _.gameId


instance IsSubject GameId Game where
    s_name  = unwrap >>> _.name >>> RepMarkup -- the names of the games are the markup


instance HasStats Game where
    i_stats = unwrap >>> _.stats


instance HasTags GameTag Game where
    i_tags =
        unwrap >>> case _ of
        { mbSource, mbPlatform } ->
               (maybe [] pure $ SourceTag   <$> mbSource)
            <> (maybe [] pure $ PlatformTag <$> mbPlatform)


instance Show GameId where
    show = case _ of
        DHL code -> "DHL:" <> code
        LGS code mbPlatform ->
            "LGS:" <> code <> maybe "" (\p -> "(" <> show p <> ")") mbPlatform
        BLG code platform ->
            "BLG:" <> code <> "(" <> show platform <> ")"
        IBL id mbPlatform ->
            "IBL:" <> show id <> maybe "" (\p -> "(" <> show p <> ")") mbPlatform
        EPC code ->
            "EPC:" <> code
        REP code ->
            "REP:" <> code


decodeGameTag :: String -> Maybe GameTag
decodeGameTag str =
    case str of
        "Dhall" -> Just $ SourceTag S_Dhall
        "LSeq"  -> Just $ SourceTag S_Logseq
        "IBL"   -> Just $ SourceTag S_IBL
        "BLG"   -> Just $ SourceTag S_Backloggery
        _       -> Just $ PlatformTag $ GLT.parsePlatform str


encodeGameTag :: GameTag -> String
encodeGameTag =
    case _ of
        SourceTag S_Dhall -> "Dhall"
        SourceTag S_Logseq -> "LSeq"
        SourceTag S_IBL -> "IBL"
        SourceTag S_Backloggery -> "BLG"
        PlatformTag platformTag -> GLT.encodePlatform platformTag


loadPlatformFromTag :: GameTag -> Maybe GLT.Platform
loadPlatformFromTag = case _ of
    PlatformTag platform -> Just platform
    SourceTag _ -> Nothing


loadSourceFromTag :: GameTag -> Maybe Source
loadSourceFromTag = case _ of
    PlatformTag _ -> Nothing
    SourceTag source -> Just source

