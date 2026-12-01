module Test.MarkupInReports where

import Prelude

import Data.Either (Either(..))
import Data.String (contains, Pattern(..)) as String
import Data.Tuple.Nested ((/\), type (/\))
import Effect.Aff (Aff)

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

import Report (build, unfold)
import Report.Group (Group(..))
import Report.Group (mkGroup) as Group
import Report.GroupPath (PathSegment(..))
import Report.Decorators.Tags (RawTag)
import Report.Decorators.Tags (Tags(..)) as Tags
import Report.Decorators.Stats (defaultStats) as Stats
import Report.Decorator (fromArray) as Decorators
import Report.Decorator (Decorator(..), Key(..)) as Dec
import Report.Tabular (fromArray') as Tabular
import Report.Impl.Subject (Subject(..), SubjectId(..)) as Impl
import Report.Impl.Item (Item(..)) as Impl
import Report.Convert.Types (printImportError)
import Report.Convert.Generic (RR, RawReport, includeAll)
import Report.Convert.Org (toOrg, fromOrg) as Org
import Report.Convert.Rep (toRep, fromRep) as Rep
import Report.Convert.Json (toJson, fromJson) as Json
import Report.Markup (RepMarkup(..))
import Report.Markup (toOrgInline, fromOrgInline) as M


codeTitle :: RepMarkup
codeTitle = RepMarkup """Run \b{this}: \begin{code}[sh]
ls -la
  | grep {x}
\end{code}"""


report :: RepMarkup -> RepMarkup -> RepMarkup -> RawReport
report subjectName groupTitle itemTitle =
    build
        [ Impl.Subject
            { id : Impl.SubjectId "subj"
            , name : subjectName
            , stats : Stats.defaultStats
            , tabular : Tabular.fromArray' []
            , tags : []
            }
          /\
            [ Group.mkGroup [ PathSegment "group" ] groupTitle /\
                [ Impl.Item
                    { title : itemTitle
                    , decorators : Decorators.fromArray [ Dec.KDescription /\ Dec.SDescription (RepMarkup """see \i{this}""") ]
                    , tags : Tags.Tags ([] :: Array RawTag)
                    , tabular : Tabular.fromArray' []
                    }
                ]
            ]
        ]


-- | the name of the subject, the titles of the groups and the titles of their items
contentsOf :: RawReport -> Array (RepMarkup /\ Array (RepMarkup /\ Array RepMarkup))
contentsOf rawReport =
    unfold rawReport <#> \(Impl.Subject subj /\ groups) ->
        subj.name /\ (groups <#> \(Group group /\ items) -> group.title /\ (items <#> \(Impl.Item i) -> i.title))


shouldContain :: String -> String -> Aff Unit
shouldContain str exported =
    if String.contains (String.Pattern str) exported then pure unit
    else fail $ "Expected `" <> str <> "` in:\n" <> exported


spec :: Spec Unit
spec =
    describe "markup in reports" do

        describe "inline `org` markup" do

            it "to `org`" do
                M.toOrgInline (RepMarkup """\b{Doom} and \i{Quake} \u{u} \s{s} \link{https://x.y}{site} \link{https://x.y}{https://x.y} H\sub{2}O x\sup{2} \code{a} \verb{b}""")
                    `shouldEqual` "*Doom* and /Quake/ _u_ +s+ [[https://x.y][site]] [[https://x.y]] H_{2}O x^{2} ~a~ =b="

            it "the formatting `org` has no inline markup for is the content" do
                M.toOrgInline (RepMarkup """\fg{red}{alert}\nnext \list{\item{a}\item{b}} \at{2024-05-01}""")
                    `shouldEqual` "alert next a b <2024-05-01 Wed>"

            it "from `org`" do
                M.fromOrgInline "*Doom* and /Quake/ _u_ +s+ [[https://x.y][site *bold*]] [[https://x.y]] H_{2}O x^{2} ~a*b*~ =b="
                    `shouldEqual` RepMarkup """\b{Doom} and \i{Quake} \u{u} \s{s} \link{https://x.y}{site \b{bold}} \link{https://x.y}{https://x.y} H\sub{2}O x\sup{2} \code{a*b*} \verb{b}"""

            it "nested" do
                M.fromOrgInline "*bold /and italic/*" `shouldEqual` RepMarkup """\b{bold \i{and italic}}"""

            it "the markers inside the words are not the markup" do
                M.fromOrgInline "1/2 and 3/4, C++ / 5 * 3 *, snake_case_name, a*b*c, path/to/file"
                    `shouldEqual` RepMarkup "1/2 and 3/4, C++ / 5 * 3 *, snake_case_name, a*b*c, path/to/file"

            it "the special characters of the markup are escaped" do
                M.fromOrgInline """a {b} \c""" `shouldEqual` RepMarkup """a \{b\} \\c"""

        describe "titles" do

            let titles = RepMarkup """\b{Subject}""" /\ RepMarkup """\i{Group}""" /\ codeTitle

            it "multi-line item titles in `rep`" do
                let
                    exported = Rep.toRep @RR @Impl.SubjectId @RawTag @RawTag includeAll $ report (RepMarkup "Subject") (RepMarkup "Group") codeTitle
                exported # shouldContain """        Run \b{this}: \begin{code}[sh]
        >>> ls -la
        >>>   | grep {x}
        >>> \end{code}"""
                case Rep.fromRep @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                    Left err -> fail $ printImportError err <> "\n" <> exported
                    Right imported ->
                        contentsOf imported `shouldEqual` [ RepMarkup "Subject" /\ [ RepMarkup "Group" /\ [ codeTitle ] ] ]

            it "are kept in `rep`" do
                let (subjectName /\ groupTitle /\ itemTitle) = titles
                    exported = Rep.toRep @RR @Impl.SubjectId @RawTag @RawTag includeAll $ report subjectName groupTitle itemTitle
                case Rep.fromRep @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                    Left err -> fail $ printImportError err <> "\n" <> exported
                    Right imported -> contentsOf imported `shouldEqual` contentsOf (report subjectName groupTitle itemTitle)

            it "are kept in `json`" do
                let (subjectName /\ groupTitle /\ itemTitle) = titles
                    exported = Json.toJson @RR @Impl.SubjectId @RawTag @RawTag includeAll $ report subjectName groupTitle itemTitle
                case Json.fromJson @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                    Left err -> fail $ printImportError err <> "\n" <> exported
                    Right imported -> contentsOf imported `shouldEqual` contentsOf (report subjectName groupTitle itemTitle)

            it "are converted to the `org` markup and back" do
                let
                    exported = Org.toOrg @RR @Impl.SubjectId @RawTag @RawTag includeAll
                        $ report (RepMarkup """\b{Subject}""") (RepMarkup """\i{Group}""") (RepMarkup """\link{https://x.y}{Item} \u{one}""")
                exported # shouldContain "* *Subject*"
                exported # shouldContain "** /Group/"
                exported # shouldContain "*** [[https://x.y][Item]] _one_"
                -- the description is in the headline as the italic text
                exported # shouldContain "/ see /this/ /"
                -- the typed properties are as in `rep`
                exported # shouldContain """:RDC_DESCRIPTION: see \i{this}"""
                case Org.fromOrg @RR @Impl.SubjectId @RawTag @RawTag exported :: _ RawReport of
                    Left err -> fail $ printImportError err <> "\n" <> exported
                    Right imported ->
                        -- the suffixes of the headline (here, the description) are not separated from the title on import yet
                        contentsOf imported `shouldEqual`
                            [ RepMarkup """\b{Subject}""" /\ [ RepMarkup """\i{Group}""" /\ [ RepMarkup """\link{https://x.y}{Item} \u{one} / see \i{this} /""" ] ] ]
