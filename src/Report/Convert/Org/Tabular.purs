module Report.Convert.Org.Tabular where

{- The tabular values in the `.org` and `.smos` properties.

   Only the atomic values are written, as `RTB_<key>` properties, the value is the same as in `.rep`, but without `; `:

   ```
   :RTB_year: YER. 2017
   :RTB_owned: BOL. true
   :RTB_title: Some title
   ```

   The text has no marker, unless it starts with something that looks like a marker (then it is `TXT. ABC. ...`),
   so any value without a known marker is read as text.

   The lines after the first one of the multi-line values are `:RTB_<key>+: <line>` in `.org`
   (the `+` properties are appended to the property with the same name by `org` itself, though with a space instead of a line break),
   while `.smos` has only the first line. -}

import Prelude

import Report.Markup (RepMarkup(..))

import Control.Alternative (guard)

import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Map (member) as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), contains, drop, joinWith, length, split, stripPrefix, take) as String
import Data.String.CodeUnits (charAt) as CU
import Data.Tuple.Nested ((/\), type (/\))

import Foreign.Object (Object)
import Foreign.Object as Object

import Dodo as D

import Report.AtomicValue (AtomicValue(..))
import Report.AtomicValue.Marker.Rep (TriMarker(..), decoratorKeyByMarker)
import Report.Decorators.Tabular.Marker.Rep (tabularTypeByMarker)
import Report.Decorators.Tabular.TabularValue (TabularValue(..), TabularValueTag(..))
import Report.Decorators.Tabular.TabularValue as TV
import Report.Tabular (Tabular)
import Report.Tabular (fromArray', items, Item(..)) as Tabular
import Report.Convert.Rep.Keys (tmft, tvtftm)
import Report.Convert.Rep.Export (_tabularDocLines) as RepExport
import Report.Convert.Rep.Import.Parser (atomicTabularFromRep) as RepParser


tabularPropertyName :: String -> String
tabularPropertyName key = "RTB_" <> key


tabularKeyOfProperty :: String -> Maybe String
tabularKeyOfProperty = String.stripPrefix $ String.Pattern "RTB_"


-- | The atomic tabular values as property names and the lines of their values, the other values are skipped.
tabularProperties :: Tabular TabularValue -> Array ( String /\ NonEmptyArray String )
tabularProperties =
    Tabular.items >>> Array.mapMaybe \(Tabular.Item { key, value }) -> case value of
        TVAtomic aval -> Just $ tabularPropertyName key /\ atomicPropertyLines aval
        _ -> Nothing


atomicPropertyLines :: AtomicValue -> NonEmptyArray String
atomicPropertyLines aval =
    let
        lines = D.print D.plainText D.twoSpaces <$> RepExport._tabularDocLines aval
        withMarker = case tmft $ TV.typeKeyOf aval of
            TM marker -> NEA.cons' (marker <> ". " <> NEA.head lines) $ NEA.tail lines
    in case aval of
        PText _ | not (looksMarked $ NEA.head lines) -> lines
        _ -> withMarker


-- | Any value which has no known marker or can not be parsed with its marker is text.
atomicFromPropertyLines :: NonEmptyArray String -> AtomicValue
atomicFromPropertyLines lines =
    fromMaybe (PText $ RepMarkup $ String.joinWith "\n" $ NEA.toArray lines) do
        let first = NEA.head lines
            marker = TM $ String.take 3 first
        guard $ looksMarked first
        guard $ Map.member marker tabularTypeByMarker || Map.member marker decoratorKeyByMarker
        case tvtftm marker of
            TVTAtomic tvKey -> RepParser.atomicTabularFromRep tvKey $ NEA.cons' (String.drop 5 first) $ NEA.tail lines
            _ -> Nothing


-- | The tabular values from the `RTB_` properties, the lines of the values are separated with `\n`,
-- | the labels are not stored in properties, so they are the same as the keys.
tabularFromProperties :: Object String -> Tabular TabularValue
tabularFromProperties = Tabular.fromArray' <<< tabularEntriesFromProperties


tabularEntriesFromProperties :: Object String -> Array { key :: String, label :: String, value :: TabularValue }
tabularEntriesFromProperties =
    Object.toUnfoldable
        >>> Array.mapMaybe (\(name /\ value) -> tabularKeyOfProperty name <#> \key ->
                { key
                , label : key
                , value : TVAtomic $ atomicFromPropertyLines $ splitLines value
                }
            )
    where
        splitLines = String.split (String.Pattern "\n") >>> NEA.fromArray >>> fromMaybe (pure "")


-- | `ABC. ...` or `ABC.`
looksMarked :: String -> Boolean
looksMarked str =
    String.length str >= 4
    && CU.charAt 3 str == Just '.'
    && not (String.contains (String.Pattern " ") $ String.take 3 str)
    && (String.length str == 4 || CU.charAt 4 str == Just ' ')
