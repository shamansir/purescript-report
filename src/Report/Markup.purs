module Report.Markup
  ( RepMarkup(..)
  , parse
  , parse'
  , render
  , toPlainText
  , plainText
  , fromPlainText
  , escape
  , toOrgInline
  , fromOrgInline
  , Command
  , class MarkupCommand, fromCommand, toCommand
  , commandToTag
  , commandFromTag
  , collectCommands
  , expandCommands
  ) where

-- | The rich text markup for the `.rep` format, inspired by LaTeX: only `\`, `{` and `}` are special.
-- | It is parsed to and rendered from `Tag` of `purescript-doc`, so it can be converted to all the formats `purescript-doc` supports.
-- | The full description is in `docs/Syntax/Markup`.
-- |
-- | Inline formatting:
-- | ```
-- | \b{bold} \i{italic} \u{underline} \s{strikethrough} \mono{monospaced} \hl{highlighted}
-- | \sub{subscript} \sup{superscript} \blink{} \inverse{} \invisible{} \verb{verbatim} \fixed{fixed width} \comment{}
-- | \link{url}{text} \fg{color}{text} \bg{color}{text} \code{x} \code[language]{x}
-- | \h1{header} .. \h6[anchor]{header} \quote{text} \quote[author]{text} \define{term}{definition}
-- | \footnote{id}{text} \ref{id}{text} \iimg[width=100,height=50]{url}{text}
-- | ```
-- |
-- | Blocks:
-- | ```
-- | \list[bullet]{\item{first}\item{second}}    \list[num]{header}{\item{first}}
-- | \dl{\dt{term}{definition}\dt{term}{definition}}
-- | \table{\head{A}{B}\row{1}{2}\row{3}{4}}
-- | \img[width=100,height=50]{url}{caption}
-- | \para{first}{second} \nest[2]{first}{second} \left{} \right{} \center{}
-- | \split{left}{right} \wrap{start}{end}{text} \join{separator}{first}{second}
-- | \id[block]{id}{text} \class{class}{text} \hr{} \newpage{} \pagebreak[priority]{}
-- | ```
-- |
-- | Multi-line blocks where the content is taken as it is, up to the closing command:
-- | ```
-- | \begin{code}[purescript]
-- | main = log "{}"
-- | \end{code}
-- | \begin{verbatim}
-- | anything \here
-- | \end{verbatim}
-- | ```
-- |
-- | Dates, times and scheduling, optionally with the range end and `org`-like repeater or warning period:
-- | ```
-- | \at{2024-05-01} \at{2024-05-01 10:30}{2024-05-01 12:00}
-- | \scheduled[+1w]{2024-05-01 10:30} \deadline[-2d]{2024-05-03} \closed{2024-05-02 18:00}
-- | ```
-- |
-- | Any command can be written as the environment: `\begin{list}[num] \item{a} \end{list}` is `\list[num]{\item{a}}`.
-- | Colors are the hex strings or the CSS names, the ones having a CSS name are rendered with it.
-- | Other projects can add their own commands with `MarkupCommand` instances, see the Extensions section.
-- | `\n` is the line break (as well as the newline in the source), `\\`, `\{` and `\}` are the escapes.
-- | A command always has at least one `{argument}`, `\foo` without the braces is just a text.
-- | List items, table rows and definitions are the commands inside the according blocks, the whitespace between them is ignored.
-- | Some LaTeX names are accepted as aliases (`\textbf`, `\emph`, `\texttt`, `\href`, ...) and are rendered back using the short ones.
-- | Unknown commands (or known ones with unexpected arguments) are kept as `Custom` (the last argument is the content,
-- | the option and the other arguments are the `option` and `argN` attributes) and are rendered back as they were.
-- | A backslash not followed by a command or an escaped character, as well as an extra `}`, is just a text.
-- | `{...}` without a command just groups the text.

import Prelude

import Control.Alt ((<|>))
import Control.Lazy (defer)
import Control.Plus (empty)
import Data.Array ((:))
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Date (exactDate)
import Data.Either (Either(..), either)
import Data.Enum (toEnum)
import Data.Foldable (foldMap, lookup)
import Data.Int as Int
import Data.List (toUnfoldable) as List
import Data.Maybe (Maybe(..), maybe, fromMaybe, isJust)
import Data.Newtype (class Newtype, unwrap)
import Data.String (Pattern(..), Replacement(..), replaceAll, split, joinWith, trim, contains, stripSuffix) as String
import Data.String.CodePoints (fromCodePointArray) as String
import Data.String.CodeUnits (singleton) as CU
import Data.String.Regex (match) as Regex
import Data.String.Regex.Flags (noFlags) as Regex
import Data.String.Regex.Unsafe (unsafeRegex) as Regex
import Data.Time (Time(..))
import Data.Traversable (traverse)
import Data.Tuple.Nested ((/\), type (/\))


import StringParser (Parser, ParseError, runParser)
import StringParser (char, string, oneOf, regex, eof, try, many, many1, manyTill, optionMaybe, anyCodePoint) as SP

import Yoga.JSON (class ReadForeign, class WriteForeign)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson)

import Data.Text.Format as D
import Data.Text.Input.Org.Table (parse) as OrgTable
import Data.Text.Input.Org.Inline (parse) as OrgInline
import Data.Text.Output.Org.Inline (render) as OrgInline

import Utils.Data.WColor (WColor(..))
import Utils.Data.WColor (fromText, toText) as WColor


-- | The raw markup source, a plain text is the valid markup as long as it has no `\`, `{` or `}` in it
newtype RepMarkup = RepMarkup String

derive instance Newtype RepMarkup _
derive newtype instance Eq RepMarkup
derive newtype instance Ord RepMarkup
derive newtype instance Semigroup RepMarkup
derive newtype instance Monoid RepMarkup
derive newtype instance ReadForeign RepMarkup
derive newtype instance WriteForeign RepMarkup
derive newtype instance EncodeJson RepMarkup
derive newtype instance DecodeJson RepMarkup
instance Show RepMarkup where
  show (RepMarkup src) = "(RepMarkup " <> show src <> ")"


parse :: RepMarkup -> Either ParseError D.Tag
parse (RepMarkup src) = runParser (toTag <$> markupP false <* SP.eof) src


-- | Never fails: when the markup is broken, the whole source is the text
parse' :: RepMarkup -> D.Tag
parse' markup@(RepMarkup src) = either (const $ D.Plain src) identity $ parse markup


render :: D.Tag -> RepMarkup
render = RepMarkup <<< renderTag


toPlainText :: RepMarkup -> String
toPlainText = plainText <<< parse'


fromPlainText :: String -> RepMarkup
fromPlainText = RepMarkup <<< escape


-- | The single line of the inline `org` markup, as in the headlines and the property values;
-- | the formatting which has no inline `org` markup is written as its content
toOrgInline :: RepMarkup -> String
toOrgInline = OrgInline.render <<< parse'


-- | The inline `org` markup (`*bold*`, `/italic/`, `[[url][text]]`, ...) as the markup
fromOrgInline :: String -> RepMarkup
fromOrgInline = render <<< OrgInline.parse


-- | Escapes the special characters and the newlines
escape :: String -> String
escape =
  String.replaceAll (String.Pattern "\\") (String.Replacement "\\\\")
    >>> String.replaceAll (String.Pattern "{") (String.Replacement "\\{")
    >>> String.replaceAll (String.Pattern "}") (String.Replacement "\\}")
    >>> String.replaceAll (String.Pattern "\n") (String.Replacement "\\n")


{- Parsed pieces -}


-- | Commands are kept unresolved when they are not known on their own (i.e. list items), so the containing command can take them
data Piece
  = Done D.Tag
  | Cmd RawCommand


-- | The name of the command, its `[option]` and its `{arguments}`
type RawCommand = { name :: String, option :: Maybe String, args :: NonEmptyArray (Array Piece) }


toTag :: Array Piece -> D.Tag
toTag pieces = sequenceTags $ toTags pieces


-- | Merges the adjacent texts and drops the empty ones
toTags :: Array Piece -> Array D.Tag
toTags pieces = Array.foldl add [] $ pieceToTag <$> pieces
  where
    pieceToTag (Done tag) = tag
    pieceToTag (Cmd cmd) = toCustom cmd
    add acc D.Empty = acc
    add acc (D.Plain "") = acc
    add acc (D.Plain str) =
      case Array.unsnoc acc of
        Just { init, last : D.Plain prev } -> Array.snoc init $ D.Plain $ prev <> str
        _ -> Array.snoc acc $ D.Plain str
    add acc tag = Array.snoc acc tag


sequenceTags :: Array D.Tag -> D.Tag
sequenceTags = case _ of
  [] -> D.Empty
  [ one ] -> one
  many -> D.Join D.Empty many


toCustom :: RawCommand -> D.Tag
toCustom { name, option, args } = customTag { name, option, args : toTag <$> args }


-- | The option and all the arguments except the last one are the attributes (the arguments are rendered as markup),
-- | the last argument is the content
customTag :: Command -> D.Tag
customTag { name, option, args } =
  D.Custom name
    ( maybe [] (\opt -> [ "option" /\ opt ]) option
        <> Array.mapWithIndex (\idx arg -> ("arg" <> show (idx + 1)) /\ renderTag arg) (NEA.init args)
    )
    $ NEA.last args


-- | The arguments of `Custom` except the last one, as they are rendered
customArgs :: Array (String /\ String) -> Array String
customArgs attrs = go 1
  where
    go n = case lookup ("arg" <> show n) attrs of
      Just arg -> arg : go (n + 1)
      Nothing -> []


textOf :: Array Piece -> String
textOf pieces = plainText $ toTag pieces


isWhitespace :: Piece -> Boolean
isWhitespace = case _ of
  Done (D.Plain str) -> String.trim str == ""
  Done D.Newline -> true
  _ -> false


-- | The commands inside the block, when there is nothing but these commands and the whitespace
innerCommands :: Array Piece -> Maybe (Array RawCommand)
innerCommands = traverse asCommand <<< Array.filter (not <<< isWhitespace)
  where
    asCommand (Cmd cmd) = Just cmd
    asCommand _ = Nothing


{- Commands -}


simpleFormats :: Array (Array String /\ D.Format)
simpleFormats =
  [ [ "b", "textbf" ] /\ D.Bold
  , [ "i", "textit", "emph" ] /\ D.Emphasis
  , [ "u", "underline" ] /\ D.Underline
  , [ "s", "sout" ] /\ D.Strikethrough
  , [ "mono", "texttt" ] /\ D.Monospaced
  , [ "hl" ] /\ D.Highlight
  , [ "sub", "textsubscript" ] /\ D.Sub
  , [ "sup", "textsuperscript" ] /\ D.Sup
  , [ "blink" ] /\ D.Blink
  , [ "inverse" ] /\ D.Inverse
  , [ "invisible" ] /\ D.Invisible
  , [ "verb" ] /\ D.Verbatim
  , [ "fixed" ] /\ D.FixedWidth
  , [ "comment" ] /\ D.Comment
  ]


simpleFormatName :: D.Format -> Maybe String
simpleFormatName format = Array.findMap (\(names /\ f) -> if f == format then Array.head names else Nothing) simpleFormats


resolve :: RawCommand -> Piece
resolve cmd = maybe (Cmd cmd) Done $ resolveTag cmd


resolveTag :: RawCommand -> Maybe D.Tag
resolveTag { name, option, args } =
  case option, NEA.toArray args of
    Nothing, [ inner ] | Just format <- lookup name simpleFormats' -> format' format inner
    author, [ inner ] | name == "quote" -> format' (D.Quote $ D.QuoteOf <$> author) inner
    Nothing, [ url, inner ] | name == "link" || name == "href" -> format' (D.Link $ D.Url $ textOf url) inner
    Nothing, [ color, inner ] | name == "fg" || name == "textcolor", Just fg <- colorOf color -> format' (D.Fg fg) inner
    Nothing, [ color, inner ] | name == "bg" || name == "colorbox", Just bg <- colorOf color -> format' (D.Bg bg) inner
    lang, [ inner ] | name == "code" -> format' (D.Code $ D.ProgrammingLanguage $ fromMaybe "" lang) inner
    anchor, [ inner ] | Just level <- headerLevel name -> format' (D.Header level $ D.Anchor <$> anchor) inner
    Nothing, [ ftn, inner ] | name == "footnote" -> format' (D.Footnote $ footnoteId ftn) inner
    Nothing, [ ftn, inner ] | name == "ref" -> format' (D.LinkTo $ footnoteId ftn) inner
    Nothing, [ term, inner ] | name == "define" -> format' (D.Define $ D.Term $ toTag term) inner
    params, [ url, inner ] | name == "iimg", Just imgParams <- imageParams params "" -> format' (D.InlineImage imgParams $ D.Url $ textOf url) inner
    params, [ url ] | name == "img", Just imgParams <- imageParams params "" -> Just $ D.Image imgParams $ D.Url $ textOf url
    params, [ url, caption ] | name == "img", Just imgParams <- imageParams params (textOf caption) -> Just $ D.Image imgParams $ D.Url $ textOf url
    Nothing, [ inner ] | name == "left" -> Just $ D.Align D.Left $ toTag inner
    Nothing, [ inner ] | name == "right" -> Just $ D.Align D.Right $ toTag inner
    Nothing, [ inner ] | name == "center" -> Just $ D.Align D.Center $ toTag inner
    Nothing, [ a, b ] | name == "split" -> Just $ D.Split (toTag a) (toTag b)
    Nothing, [ start, end, inner ] | name == "wrap" -> Just $ D.Wrap (toTag start) (toTag end) (toTag inner)
    Nothing, all_ | name == "join", Just { head : sep, tail } <- Array.uncons all_, not $ Array.null tail -> Just $ D.Join (toTag sep) $ toTag <$> tail
    Nothing, all_ | name == "para" -> Just $ D.Para $ toTag <$> all_
    indent, all_ | name == "nest", Just n <- maybe (Just 1) Int.fromString indent -> Just $ D.Nest (D.Indent n) $ toTag <$> all_
    bullet, [ body ] | name == "list", Just items <- listItems body -> Just $ D.List (bulletOf bullet) D.Empty items
    bullet, [ header, body ] | name == "list", Just items <- listItems body -> Just $ D.List (bulletOf bullet) (toTag header) items
    Nothing, [ body ] | name == "dl", Just defs <- definitions body -> Just $ D.DefList defs
    Nothing, [ body ] | name == "table", Just table <- tableOf body -> Just table
    kind, [ id, inner ] | name == "id", Just wk <- wrapKind kind -> Just $ D.WithId wk (D.ChunkId $ textOf id) $ toTag inner
    kind, [ cls, inner ] | name == "class", Just wk <- wrapKind kind -> Just $ D.WithClass wk (D.ChunkClass $ textOf cls) $ toTag inner
    Nothing, [ [] ] | name == "hr" -> Just D.Hr
    Nothing, [ [] ] | name == "newpage" -> Just D.Newpage
    Nothing, [ [] ] | name == "pagebreak" -> Just $ D.Pagebreak Nothing
    Just priority, [ [] ] | name == "pagebreak", Just n <- Int.fromString priority -> Just $ D.Pagebreak $ Just n
    repeat, [ from ] | Just when <- whenOf name -> timestamp when repeat from Nothing
    repeat, [ from, to ] | Just when <- whenOf name -> timestamp when repeat from $ Just to
    _, _ -> Nothing
  where
    simpleFormats' = Array.concatMap (\(names /\ format) -> (_ /\ format) <$> names) simpleFormats
    format' format inner = Just $ D.Format format $ toTag inner
    colorOf pieces = Right <<< unwrap <$> WColor.fromText (String.trim $ textOf pieces)
    footnoteId pieces = let ftn = textOf pieces in D.FootnoteId $ maybe (Right ftn) Left $ Int.fromString ftn
    timestamp when repeat from mbTo = do
      repeater <- traverse repeaterOf repeat
      fromMoment <- momentOf $ textOf from
      toMoment <- traverse (momentOf <<< textOf) mbTo
      pure $ D.Stamp $ D.Timestamp { when, from : fromMoment, to : toMoment, repeat : repeater }


headerLevel :: String -> Maybe D.HLevel
headerLevel = case _ of
  "h1" -> Just D.H1
  "h2" -> Just D.H2
  "h3" -> Just D.H3
  "h4" -> Just D.H4
  "h5" -> Just D.H5
  "h6" -> Just D.H6
  _ -> Nothing


listItems :: Array Piece -> Maybe (Array D.Tag)
listItems body = innerCommands body >>= traverse item
  where
    item { name : "item", option : Nothing, args } | [ inner ] <- NEA.toArray args = Just $ toTag inner
    item _ = Nothing


definitions :: Array Piece -> Maybe (Array D.TermAndDefinition)
definitions body = innerCommands body >>= traverse definition
  where
    definition { name : "dt", option : Nothing, args } | [ term, def ] <- NEA.toArray args = Just $ D.TAndD $ D.Term (toTag term) /\ D.Definition (toTag def)
    definition _ = Nothing


tableOf :: Array Piece -> Maybe D.Tag
tableOf body = do
  commands <- innerCommands body
  case Array.uncons commands of
    Just { head : { name : "head", option : Nothing, args }, tail } -> D.Table (toTag <$> NEA.toArray args) <$> traverse row tail
    _ -> D.Table [] <$> traverse row commands
  where
    row { name : "row", option : Nothing, args } = Just $ toTag <$> NEA.toArray args
    row _ = Nothing


bulletOf :: Maybe String -> D.Bullet
bulletOf = case _ of
  Nothing -> D.Dash
  Just "none" -> D.None
  Just "disc" -> D.Disc
  Just "asterisk" -> D.Asterisk
  Just "dash" -> D.Dash
  Just "num" -> D.Num
  Just "circle" -> D.Circle
  Just "alpha" -> D.Alpha
  Just "alphainv" -> D.AlphaInv
  Just other -> D.BCustom other


bulletOption :: D.Bullet -> Maybe String
bulletOption = case _ of
  D.Dash -> Nothing
  D.None -> Just "none"
  D.Disc -> Just "disc"
  D.Asterisk -> Just "asterisk"
  D.Num -> Just "num"
  D.Circle -> Just "circle"
  D.Alpha -> Just "alpha"
  D.AlphaInv -> Just "alphainv"
  D.BCustom other -> Just other


-- | `width=100,height=50`, both are optional
imageParams :: Maybe String -> String -> Maybe D.ImageParams
imageParams mbOption caption = do
  sides <- traverse side $ Array.filter (_ /= "") $ String.trim <$> maybe [] (String.split $ String.Pattern ",") mbOption
  pure $ D.ImageParams
    { width : fromMaybe D.Auto $ lookup "width" sides
    , height : fromMaybe D.Auto $ lookup "height" sides
    , caption : D.Caption caption
    }
  where
    side str = case String.trim <$> String.split (String.Pattern "=") str of
      [ key, value ] | key == "width" || key == "height" ->
        (key /\ _) <$> if value == "auto" then Just D.Auto else D.Px <$> Int.fromString value
      _ -> Nothing


imageOption :: D.ImageParams -> Maybe String
imageOption (D.ImageParams { width, height }) =
  case Array.catMaybes [ side "width" width, side "height" height ] of
    [] -> Nothing
    sides -> Just $ String.joinWith "," sides
  where
    side _ D.Auto = Nothing
    side key (D.Px px) = Just $ key <> "=" <> show px


wrapKind :: Maybe String -> Maybe D.WrapKind
wrapKind = case _ of
  Nothing -> Just D.Inline
  Just "inline" -> Just D.Inline
  Just "block" -> Just D.Block
  _ -> Nothing


whenOf :: String -> Maybe D.When
whenOf = case _ of
  "at" -> Just D.At
  "scheduled" -> Just D.Scheduled
  "deadline" -> Just D.Deadline
  "closed" -> Just D.Closed
  _ -> Nothing


whenName :: D.When -> String
whenName = case _ of
  D.At -> "at"
  D.Scheduled -> "scheduled"
  D.Deadline -> "deadline"
  D.Closed -> "closed"


-- | `2024-05-01`, `2024-05-01 10:30`, the weekday is allowed as in `org`: `2024-05-01 Wed 10:30`
momentOf :: String -> Maybe D.Moment
momentOf str = do
  groups <- Regex.match momentRegex $ String.trim str
  let part n = join $ NEA.index groups n
  date <- join $ exactDate <$> (part 1 >>= Int.fromString >>= toEnum) <*> (part 2 >>= Int.fromString >>= toEnum) <*> (part 3 >>= Int.fromString >>= toEnum)
  time <- case part 4, part 5 of
    Just hours, Just minutes ->
      Just <$> (Time <$> (Int.fromString hours >>= toEnum) <*> (Int.fromString minutes >>= toEnum) <*> toEnum 0 <*> toEnum 0)
    _, _ -> Just Nothing
  pure $ D.Moment date time
  where
    momentRegex = Regex.unsafeRegex "^(\\d{4})-(\\d{2})-(\\d{2})(?: [A-Za-z]{2,3})?(?: (\\d{1,2}):(\\d{2}))?$" Regex.noFlags


-- | `+1w`, `++1d`, `.+1m`, `-2d`, `+1w -2d`
repeaterOf :: String -> Maybe D.Repeater
repeaterOf str =
  if isJust $ Regex.match repeaterRegex str then Just $ D.Repeater str else Nothing
  where
    repeaterRegex = Regex.unsafeRegex "^(?:(?:\\.\\+|\\+\\+|\\+)\\d+[hdwmy])?(?: ?-\\d+[hdwmy])?$" Regex.noFlags


{- Rendering -}


renderTag :: D.Tag -> String
renderTag = case _ of
  D.Empty -> ""
  D.Plain str -> escape str
  D.Newline -> "\\n"
  D.Format format inner -> renderFormat format inner
  D.Align D.Left inner -> command "left" Nothing [ inner ]
  D.Align D.Right inner -> command "right" Nothing [ inner ]
  D.Align D.Center inner -> command "center" Nothing [ inner ]
  D.Split a b -> command "split" Nothing [ a, b ]
  D.Pair a b -> renderTag a <> renderTag b
  D.Join D.Empty tags -> foldMap renderTag tags
  D.Join _ [] -> ""
  D.Join sep tags -> command "join" Nothing $ sep : tags
  D.Wrap start end inner -> command "wrap" Nothing [ start, end, inner ]
  D.Para [] -> ""
  D.Para tags -> command "para" Nothing tags
  D.Nest _ [] -> ""
  D.Nest (D.Indent n) tags -> command "nest" (if n == 1 then Nothing else Just $ show n) tags
  D.Image params (D.Url url) ->
    let caption = unwrap (unwrap params).caption
    in commandS "img" (imageOption params) $ escape url : (if caption == "" then [] else [ escape caption ])
  D.List bullet header items ->
    "\\list" <> renderOption (bulletOption bullet)
      <> (if header == D.Empty then "" else group header)
      <> "{" <> foldMap (\item -> command "item" Nothing [ item ]) items <> "}"
  D.DefList defs ->
    "\\dl{" <> foldMap (\(D.TAndD (D.Term term /\ D.Definition def)) -> command "dt" Nothing [ term, def ]) defs <> "}"
  D.Table headers rows ->
    "\\table{"
      <> (if headers == [] then "" else command "head" Nothing headers)
      <> foldMap (command "row" Nothing) rows
      <> "}"
  D.WithId wk (D.ChunkId id) inner -> "\\id" <> renderOption (wrapKindOption wk) <> "{" <> escape id <> "}" <> group inner
  D.WithClass wk (D.ChunkClass cls) inner -> "\\class" <> renderOption (wrapKindOption wk) <> "{" <> escape cls <> "}" <> group inner
  D.Hr -> "\\hr{}"
  D.Newpage -> "\\newpage{}"
  D.Pagebreak priority -> "\\pagebreak" <> renderOption (show <$> priority) <> "{}"
  D.Custom name attrs inner ->
    "\\" <> name <> renderOption (lookup "option" attrs)
      <> foldMap (\arg -> "{" <> arg <> "}") (customArgs attrs)
      <> group inner
  D.Stamp (D.Timestamp ts) ->
    commandS (whenName ts.when) (unwrap <$> ts.repeat) $ escape <<< D.momentToString <$> ts.from : Array.fromFoldable ts.to
  where
    wrapKindOption D.Inline = Nothing
    wrapKindOption D.Block = Just "block"


renderFormat :: D.Format -> D.Tag -> String
renderFormat format inner =
  case format of
    D.Code (D.ProgrammingLanguage lang) | Just raw <- rawContent "code" ->
      "\\begin{code}" <> renderOption (nonEmpty lang) <> "\n" <> raw <> "\n\\end{code}"
    D.Code (D.ProgrammingLanguage lang) -> command "code" (nonEmpty lang) [ inner ]
    D.Verbatim | Just raw <- rawContent "verbatim" ->
      "\\begin{verbatim}\n" <> raw <> "\n\\end{verbatim}"
    D.Header level anchor -> command ("h" <> show (D.hLevelToInt level)) (unwrap <$> anchor) [ inner ]
    D.Quote author -> command "quote" (unwrap <$> author) [ inner ]
    D.Link (D.Url url) -> commandS "link" Nothing [ escape url, renderTag inner ]
    D.Fg color -> commandS "fg" Nothing [ escape $ colorText color, renderTag inner ]
    D.Bg color -> commandS "bg" Nothing [ escape $ colorText color, renderTag inner ]
    D.Footnote ftn -> commandS "footnote" Nothing [ escape $ footnoteText ftn, renderTag inner ]
    D.LinkTo ftn -> commandS "ref" Nothing [ escape $ footnoteText ftn, renderTag inner ]
    D.Define (D.Term term) -> command "define" Nothing [ term, inner ]
    D.InlineImage params (D.Url url) -> commandS "iimg" (imageOption params) [ escape url, renderTag inner ]
    other -> command (fromMaybe "custom" $ simpleFormatName other) Nothing [ inner ]
  where
    nonEmpty str = if str == "" then Nothing else Just str
    colorText = either identity (WColor.toText <<< WColor)
    footnoteText (D.FootnoteId ftn) = either show identity ftn
    -- the multi-line text without formatting is rendered as the block with the content taken as it is
    rawContent env =
      case inner of
        D.Plain str | String.contains (String.Pattern "\n") str
                    , not $ String.contains (String.Pattern $ "\\end{" <> env <> "}") str -> Just str
        _ -> Nothing


command :: String -> Maybe String -> Array D.Tag -> String
command name option args = commandS name option $ renderTag <$> args


-- | The arguments are already rendered
commandS :: String -> Maybe String -> Array String -> String
commandS name option args = "\\" <> name <> renderOption option <> foldMap (\arg -> "{" <> arg <> "}") args


renderOption :: Maybe String -> String
renderOption = maybe "" \opt -> "[" <> opt <> "]"


group :: D.Tag -> String
group tag = "{" <> renderTag tag <> "}"


{- Plain text -}


plainText :: D.Tag -> String
plainText = case _ of
  D.Empty -> ""
  D.Plain str -> str
  D.Newline -> "\n"
  D.Format D.Comment _ -> ""
  D.Format D.Invisible _ -> ""
  D.Format (D.Define (D.Term term)) def -> plainText term <> ": " <> plainText def
  D.Format _ inner -> plainText inner
  D.Align _ inner -> plainText inner
  D.Split a b -> plainText a <> " " <> plainText b
  D.Pair a b -> plainText a <> plainText b
  D.Join sep tags -> String.joinWith (plainText sep) $ plainText <$> tags
  D.Wrap start end inner -> plainText start <> plainText inner <> plainText end
  D.Para tags -> lines tags
  D.Nest _ tags -> lines tags
  D.Image params _ -> unwrap (unwrap params).caption
  D.List _ header items -> lines $ (if header == D.Empty then [] else [ header ]) <> items
  D.DefList defs -> lines $ (\(D.TAndD (D.Term term /\ D.Definition def)) -> D.Format (D.Define $ D.Term term) def) <$> defs
  D.Table headers rows -> String.joinWith "\n" $ (String.joinWith " | " <<< map plainText) <$> (if headers == [] then rows else headers : rows)
  D.WithId _ _ inner -> plainText inner
  D.WithClass _ _ inner -> plainText inner
  D.Hr -> ""
  D.Newpage -> ""
  D.Pagebreak _ -> ""
  custom@(D.Custom _ _ _) -> renderTag custom
  D.Stamp timestamp -> D.timestampToString timestamp
  where
    lines tags = String.joinWith "\n" $ plainText <$> tags


{- Extensions -}


-- | The command as it is written: `\name[option]{arg1}...{argN}`
type Command = { name :: String, option :: Maybe String, args :: NonEmptyArray D.Tag }


-- | The commands which are not known to the markup itself, but are known to some other project,
-- | i.e. `\task-id{42}`. Such commands are parsed as `Custom` tags, the instances convert them to the typed values and back.
class MarkupCommand a where
  fromCommand :: Command -> Maybe a
  toCommand :: a -> Command


-- | The `Custom` tag, which is rendered as the command
commandToTag :: forall a. MarkupCommand a => a -> D.Tag
commandToTag = customTag <<< toCommand


-- | The value of the command when the tag is its `Custom` tag
commandFromTag :: forall a. MarkupCommand a => D.Tag -> Maybe a
commandFromTag = case _ of
  D.Custom name attrs content ->
    fromCommand
      { name
      , option : lookup "option" attrs
      , args : NEA.snoc' (parse' <<< RepMarkup <$> customArgs attrs) content
      }
  _ -> Nothing


-- | All the values of the commands in the tag, including the nested ones
collectCommands :: forall a. MarkupCommand a => D.Tag -> Array a
collectCommands tag = Array.fromFoldable (commandFromTag tag) <> Array.concatMap collectCommands (subtags tag)


-- | Replaces the commands with the tags, i.e. to render them in some specific way
expandCommands :: forall a. MarkupCommand a => (a -> D.Tag) -> D.Tag -> D.Tag
expandCommands f = D.traverse \tag -> maybe tag f $ commandFromTag tag


-- | The direct children of the tag, for `Custom` only the content (the last argument)
subtags :: D.Tag -> Array D.Tag
subtags = case _ of
  D.Format (D.Define (D.Term term)) inner -> [ term, inner ]
  D.Format _ inner -> [ inner ]
  D.Align _ inner -> [ inner ]
  D.Split a b -> [ a, b ]
  D.Pair a b -> [ a, b ]
  D.Join sep tags -> sep : tags
  D.Wrap start end inner -> [ start, end, inner ]
  D.Para tags -> tags
  D.Nest _ tags -> tags
  D.List _ header items -> header : items
  D.DefList defs -> Array.concatMap (\(D.TAndD (D.Term term /\ D.Definition def)) -> [ term, def ]) defs
  D.Table headers rows -> headers <> Array.concat rows
  D.WithId _ _ inner -> [ inner ]
  D.WithClass _ _ inner -> [ inner ]
  D.Custom _ _ inner -> [ inner ]
  _ -> []


{- Parsing -}


-- | When `nested`, stops before the closing `}`; otherwise treats the extra `}` as a text
markupP :: Boolean -> Parser (Array Piece)
markupP nested =
  Array.concat <<< List.toUnfoldable <$> SP.many (itemP nested)


itemP :: Boolean -> Parser (Array Piece)
itemP nested =
  (Array.singleton <$> rawBlockP)
    <|> (Array.singleton <$> orgTableP)
    <|> (Array.singleton <$> environmentP)
    <|> (Array.singleton <$> commandP)
    <|> (Array.singleton <$> escapedP)
    <|> groupP
    <|> textP
    <|> (Array.singleton <$> backslashP)
    <|> (if nested then empty else [ Done $ D.Plain "}" ] <$ SP.char '}')
  where
    escapedP = SP.try $ SP.char '\\' *> (lineBreakP <|> Done <<< D.Plain <<< CU.singleton <$> SP.oneOf [ '\\', '{', '}' ])
    lineBreakP = Done D.Newline <$ SP.char 'n'
    textP = (Array.filter notEmpty <<< Array.intersperse (Done D.Newline) <<< map (Done <<< D.Plain) <<< String.split (String.Pattern "\n")) <$> SP.regex "[^\\\\{}]+"
    notEmpty (Done (D.Plain "")) = false
    notEmpty _ = true
    backslashP = Done (D.Plain "\\") <$ SP.char '\\'


-- | `\n` is never a command, so `\n{x}` is a line break followed by a group
commandP :: Parser Piece
commandP = SP.try do
  _ <- SP.char '\\'
  name <- nameP
  when (name == "n") empty
  option <- SP.optionMaybe optionP
  args <- NEA.fromFoldable1 <$> SP.many1 argP
  pure $ resolve { name, option, args }


-- | Letters, digits and `-`, starting with a letter
nameP :: Parser String
nameP = SP.regex "[a-zA-Z][a-zA-Z0-9-]*"


-- | `\begin{name}[option]{arg}...`, then the content up to `\end{name}`: the same as `\name[option]{arg}...{content}`,
-- | the line break right after the opening command and right before the closing one is not the part of the content
environmentP :: Parser Piece
environmentP = defer \_ -> SP.try do
  _ <- SP.string "\\begin{"
  name <- nameP
  _ <- SP.char '}'
  option <- SP.optionMaybe optionP
  args <- List.toUnfoldable <$> SP.many argP
  content <- Array.concat <<< List.toUnfoldable <$> SP.manyTill (itemP true) (SP.try $ SP.string $ "\\end{" <> name <> "}")
  pure $ resolve { name, option, args : NEA.snoc' args $ trimLineBreaks content }


-- | Removes the line break (with the whitespace around) at the start and at the end
trimLineBreaks :: Array Piece -> Array Piece
trimLineBreaks = Array.reverse <<< dropLineBreak <<< Array.reverse <<< dropLineBreak
  where
    dropLineBreak pieces =
      case Array.span isWhitespace pieces of
        { init, rest } | Array.any isLineBreak init -> rest
        _ -> pieces
    isLineBreak (Done D.Newline) = true
    isLineBreak _ = false


optionP :: Parser String
optionP = SP.try $ SP.char '[' *> SP.regex "[^\\]{}\\\\]*" <* SP.char ']'


-- | `\begin{code}[lang]` or `\begin{verbatim}`, then everything up to `\end{code}` or `\end{verbatim}`,
-- | the newlines right after the opening and right before the closing command are not the part of the content
rawBlockP :: Parser Piece
rawBlockP = SP.try do
  _ <- SP.string "\\begin{"
  env <- SP.string "code" <|> SP.string "verbatim"
  _ <- SP.char '}'
  option <- SP.optionMaybe optionP
  _ <- SP.optionMaybe $ SP.char '\n'
  content <- String.fromCodePointArray <<< List.toUnfoldable <$> SP.manyTill SP.anyCodePoint (SP.string $ "\\end{" <> env <> "}")
  let
    raw = D.Plain $ fromMaybe content $ String.stripSuffix (String.Pattern "\n") content
    format =
      if env == "code"
        then D.Code $ D.ProgrammingLanguage $ fromMaybe "" option
        else D.Verbatim
  pure $ Done $ D.Format format raw


-- | `\begin{table}`, then the `org`-like table up to `\end{table}`, the cells are parsed as markup;
-- | when the content is not the `org`-like table, the table is parsed as the usual environment (with `\head` and `\row`)
orgTableP :: Parser Piece
orgTableP = SP.try do
  _ <- SP.string "\\begin{table}"
  content <- String.fromCodePointArray <<< List.toUnfoldable <$> SP.manyTill SP.anyCodePoint (SP.string "\\end{table}")
  case OrgTable.parse (parse' <<< RepMarkup) content of
    Just table -> pure $ Done table
    Nothing -> empty


argP :: Parser (Array Piece)
argP = defer \_ -> SP.char '{' *> markupP true <* SP.char '}'


-- | `{...}` without a command just groups its content
groupP :: Parser (Array Piece)
groupP = defer \_ -> argP
