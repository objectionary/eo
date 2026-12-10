/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.printer;

import com.jcabi.matchers.XhtmlMatchers;
import com.jcabi.xml.XML;
import com.jcabi.xml.XMLDocument;
import com.yegor256.Together;
import com.yegor256.xsline.StClasspath;
import com.yegor256.xsline.TrDefault;
import com.yegor256.xsline.Xsline;
import java.io.IOException;
import java.util.ArrayList;
import java.util.EnumMap;
import java.util.List;
import java.util.Map;
import org.apache.log4j.Appender;
import org.apache.log4j.AppenderSkeleton;
import org.apache.log4j.Level;
import org.apache.log4j.Logger;
import org.apache.log4j.spi.LoggingEvent;
import org.cactoos.io.InputOf;
import org.cactoos.io.ResourceOf;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.jucs.ClasspathSource;
import org.eolang.parser.EoSyntax;
import org.eolang.parser.TrFull;
import org.eolang.xax.XtSticky;
import org.eolang.xax.XtStrictAfter;
import org.eolang.xax.XtYaml;
import org.eolang.xax.Xtory;
import org.eolang.xax.XtoryMatcher;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.RepeatedTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;

/**
 * Test case for {@link Xmir}.
 *
 * @since 0.5
 */
final class XmirTest {

    @Test
    void restoresOnlyTheReferencedRecursiveHandle() {
        MatcherAssert.assertThat(
            "restore unambiguous handles and keep the inner reference on its own binding",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/restore-local-names.xsl")
            ).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><o name='app'><o name='a🌵rec' local='rec'>",
                        "<o base='ξ.ρ.a🌵rec' name='φ'/></o>",
                        "<o base='ξ.a🌵rec.a🌵rec' name='outer-repeat'/>",
                        "<o name='inner'><o base='Φ.number' name='a🌵rec' local='rec'>42</o>",
                        "<o base='ξ.a🌵rec' name='result'/>",
                        "<o base='ξ.a🌵rec.a🌵kept' name='mixed'/></o>",
                        "<o name='receiver'><o base='Φ.number' name='a🌵kept' local='kept' pipe=''>42</o>",
                        "<o base='ξ.a🌵kept.a🌵kept' name='own-repeat'/></o>",
                        "<o base='ξ.receiver.a🌵kept' name='single'/>",
                        "<o base='ξ.receiver.a🌵kept.a🌵kept' name='repeat'/></o></object>"
                    )
                )
            ),
            XhtmlMatchers.hasXPaths(
                "/object/o[@name='app']/o[@name='rec']/o[@base='ξ.ρ.rec']",
                "/object/o/o[@name='outer-repeat' and @base='ξ.rec.a🌵rec']",
                "/object/o[@name='app']/o[@name='inner']/o[@name='result' and @base='ξ.a🌵rec']",
                "/object/o/o[@name='inner']/o[@name='mixed' and @base='ξ.a🌵rec.kept']",
                "/object/o/o[@name='receiver']/o[@name='own-repeat' and @base='ξ.kept.kept']",
                "/object/o/o[@name='single' and @base='ξ.receiver.kept']",
                "/object/o/o[@name='repeat' and @base='ξ.receiver.kept.kept']"
            )
        );
    }

    @Test
    void inlinesTheDeclarationOfTheReferencedOwner() {
        MatcherAssert.assertThat(
            "each same-named cactus reference must inline its own declaration",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/inline-cactoos.xsl")
            ).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><o name='app'><o base='Φ.number' name='a🌵same'>42</o>",
                        "<o base='ξ.a🌵same' name='outer-result'/>",
                        "<o name='inner'><o base='Φ.number' name='a🌵same'>43</o>",
                        "<o base='ξ.a🌵same' name='inner-result'/></o></o></object>"
                    )
                )
            ),
            XhtmlMatchers.hasXPaths(
                "/object/o/o[@name='outer-result' and @base='Φ.number' and text()='42']",
                "/object/o/o[@name='inner']/o[@name='inner-result' and @base='Φ.number' and text()='43']"
            )
        );
    }

    @Test
    void doesNotInlineAReceiverInsteadOfACactusCandidate() {
        MatcherAssert.assertThat(
            "the receiver segment is not a cactus declaration",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/inline-cactoos.xsl")
            ).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><o name='app'><o base='Φ.number' name='a🌵same'>42</o>",
                        "<o name='inner'><o base='Φ.string' name='receiver'>R</o>",
                        "<o base='Φ.number' name='a🌵same'>43</o>",
                        "<o base='ξ.receiver.a🌵same' name='result'/></o></o></object>"
                    )
                )
            ),
            XhtmlMatchers.hasXPath(
                "/object/o/o[@name='inner']/o[@name='result' and @base='Φ.number']"
            )
        );
    }

    @Test
    void preservesNestedHandleOwnersOnRoundTrip() throws IOException {
        MatcherAssert.assertThat(
            "nested handles keep their owners across a print",
            new EoSyntax(
                new Xmir(
                    new EoSyntax(
                        String.join(
                            System.lineSeparator(),
                            "[^app] > app",
                            "  [n] >> rec",
                            "    rec n > @",
                            "  [^in] > inner",
                            "    [n] >> rec",
                            "      rec n > @",
                            "    rec > local",
                            "    in.rec > outer",
                            "  42 >>! value",
                            "  [^d] > deeper",
                            "    43 >>! value",
                            "    value > own",
                            "    ^.value > other",
                            "  [n] >>! peg",
                            "    n > @",
                            "  foo > x",
                            "    [n] >> peg-1",
                            "      n > @",
                            "  peg-1 > y",
                            "  [] > nonrec",
                            "    42 >> rec",
                            "    rec > result"
                        )
                    ).parsed()
                ).toEO()
            ).parsed(),
            XhtmlMatchers.hasXPaths(
                "//o[@name='local' and @base='ξ.a🌵rec']",
                "//o[@name='outer' and @base='ξ.ρ.a🌵rec']",
                "//o[@name='own' and @base='ξ.a🌵value']",
                "//o[@name='other' and @base='ξ.ρ.a🌵value']",
                "//o[@name='app' and count(o[@name='a🌵peg-1'])=1]",
                "//o[@name='y' and @base='ξ.a🌵peg-1']",
                "//o[@name='nonrec']/o[@name='result' and @base='Φ.number']",
                "//o[@name='nonrec']/o[@name='result']//o[text()='40-45-00-00-00-00-00-00']"
            )
        );
    }

    @ParameterizedTest
    @ClasspathSource(value = "org/eolang/printer/print-packs/yaml", glob = "**.yaml")
    void printsToEo(final String pack) throws IOException {
        final Xtory xtory = new XtSticky(new XtYaml(pack));
        Assumptions.assumeTrue(xtory.map().get("skip") == null);
        final Xmir xmir = this.asXmir(
            (String) xtory.map().get("origin"), this.weights(xtory)
        );
        MatcherAssert.assertThat(
            String.format(
                "Result EO should be equal to original EO, XMIR is:%n%s",
                xmir
            ),
            xmir.toEO(),
            Matchers.equalTo(this.printed(xtory))
        );
    }

    @Test
    void printsATreeThatCarriesTwoPackageMetas() {
        MatcherAssert.assertThat(
            "a tree with a second package meta comes from outside the parser, and the first meta alone must build the prefix of a self-reference (#7448)",
            new Xmir(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><metas>",
                        "<meta line='1'><head>package</head><tail>a</tail><part>a</part></meta>",
                        "<meta line='2'><head>package</head><tail>b</tail><part>b</part></meta>",
                        "</metas><o name='main'><o base='Φ.a.main.x' name='y'/></o></object>"
                    )
                )
            ).toEO(),
            Matchers.allOf(
                Matchers.containsString("+package a"),
                Matchers.containsString("main.x > y")
            )
        );
    }

    @Test
    void doesNotLeakHelperNamespaces() {
        MatcherAssert.assertThat(
            "XSL helper namespaces must not be serialized into printer XML",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/to-eo-tree.xsl")
            ).pass(
                new XMLDocument(
                    "<object><metas/><o name='main'/></object>"
                )
            ).toString(),
            Matchers.allOf(
                Matchers.not(Matchers.containsString("xmlns:eo=")),
                Matchers.not(Matchers.containsString("xmlns:xs="))
            )
        );
    }

    @Test
    void printsPhiArgumentsWithoutAnInvalidAtSuffix() {
        MatcherAssert.assertThat(
            "The printer must not add an '@' suffix to φ arguments",
            new Xmir(
                new XMLDocument(
                    "<object><o base='Φ.foo' name='x'><o base='Φ.bar' as='φ'/></o></object>"
                )
            ).toEO(),
            Matchers.not(Matchers.containsString("bar:@"))
        );
    }

    @Test
    void parsesPrintedPhiArgumentsWithoutErrors() throws IOException {
        MatcherAssert.assertThat(
            "A φ-bound argument must be emitted as a positional argument, not '@'",
            new EoSyntax(
                String.format(
                    "%s%n",
                    new Xmir(
                        new XMLDocument(
                            "<object><o base='Φ.foo' name='x'><o base='Φ.bar' as='φ'/></o></object>"
                        )
                    ).toEO()
                ),
                new TrDefault<>()
            ).parsed(),
            Matchers.not(XhtmlMatchers.hasXPath("//errors/error"))
        );
    }

    @Test
    void parsesPrintedDataizedReceiverWithoutErrors() throws IOException {
        MatcherAssert.assertThat(
            "a dataized const receiver must still parse after printing",
            new EoSyntax(new InputOf(this.printedReceiver())).parsed(),
            Matchers.not(XhtmlMatchers.hasXPath("//errors/error"))
        );
    }

    @Test
    void keepsOneConstAndOnePayload() throws IOException {
        final XML xml = new Xsline(
            new StClasspath("/org/eolang/printer/print/dataized-to-const.xsl")
        ).pass(new EoSyntax(new InputOf(this.printedReceiver())).parsed());
        MatcherAssert.assertThat(
            "the round trip must keep one const and one payload",
            List.of(
                xml.xpath("count(//o[@base='Φ.number' and @const])"),
                xml.xpath(
                    "count(//o[@base='Φ.number' and @const]/o[@base='Φ.bytes']/o)"
                )
            ),
            Matchers.everyItem(Matchers.equalTo(List.of("1")))
        );
    }

    @Test
    void reprintsDataizedReceiverUnchanged() throws IOException {
        final String printed = this.printedReceiver();
        MatcherAssert.assertThat(
            "printing the reparsed receiver again must reproduce the first print",
            new Xmir(new EoSyntax(new InputOf(printed)).parsed()).toEO(),
            Matchers.equalTo(printed)
        );
    }

    @Test
    void keepsHeadWhenPipeChainHasNoTerminalHost() {
        MatcherAssert.assertThat(
            "the head remains in the incomplete chain",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/merge-monikers.xsl")
            ).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><o name='app'><o base='Φ.foo' name='φ'/>",
                        "<o name='a🌵1'><o name='φ'/><o name='q'/></o>",
                        "<o base='ξ.a🌵1' name='a🌵2' pipe=''><o base='Φ.number'>40-00-00-00-00-00-00-00</o></o>",
                        "<o base='ξ.a🌵2' name='a🌵3' pipe=''><o base='Φ.number'>40-08-00-00-00-00-00-00</o></o>",
                        "<o base='Φ.number' name='a🌵4' const='' local='root'>42</o>",
                        "<o base='ξ.a🌵4' name='a🌵5' pipe=''><o base='Φ.number'>40-10-00-00-00-00-00-00</o></o>",
                        "<o base='Φ.foo' name='ρ'><o as='α0' base='ξ.a🌵5' pipe=''><o base='Φ.number'>40-18-00-00-00-00-00-00</o></o></o>",
                        "</o></object>"
                    )
                )
            ),
            XhtmlMatchers.hasXPaths(
                "/object/o[@name='app']/o[@name='a🌵1']",
                "/object/o[@name='app']/o[@name='a🌵5' and @pipe]"
            )
        );
    }

    @Test
    void keepsArgumentsOfAnIdentityShapedFormation() {
        MatcherAssert.assertThat(
            "a formation that decorates its own void but also carries arguments cannot fold into the I glyph, which leaves nowhere for those arguments to go",
            new Xsline(
                new StClasspath("/org/eolang/printer/print/to-eo-tree.xsl")
            ).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><metas/><o name='y'>",
                        "<o base='∅' name='m'/><o base='ξ.m' name='φ'/>",
                        "<o base='Φ.number'>5</o>",
                        "</o></object>"
                    )
                )
            ),
            XhtmlMatchers.hasXPath("//line[@base='[m]']")
        );
    }

    @Test
    void printsAFilledHiddenVoidAsAVoidWithANamedFill() {
        MatcherAssert.assertThat(
            "a formation that holds a filled hidden void must print with the void and a named fill of it, but it doesnt",
            new Xmir(
                new XMLDocument(
                    String.join(
                        "",
                        "<object><metas/><o name='main'><o name='bar'>",
                        "<o base='Φ.number' name='v🌵left'>5</o>",
                        "<o base='ξ.v🌵left' name='value'/>",
                        "</o></o></object>"
                    )
                )
            ).toEO().lines().toList(),
            Matchers.contains("[] > main", "  [left] > bar", "    5:left", "    left > value")
        );
    }

    @RepeatedTest(3)
    void printsSameEoInManyThreads() {
        final XML xml = new XMLDocument(
            String.join(
                "",
                "<object><metas/><o name='foo'>",
                "<o name='a🌵1'><o base='Φ.number' name='@'>42</o></o>",
                "<o base='ξ.a🌵1' name='bar'/>",
                "</o></object>"
            )
        );
        MatcherAssert.assertThat(
            "Printing in parallel threads cannot diverge from printing in one",
            new Together<>(thread -> new Xmir(xml).toEO()),
            Matchers.everyItem(Matchers.equalTo(new Xmir(xml).toEO()))
        );
    }

    @Test
    void avoidsRepeatingHostedLookup() {
        MatcherAssert.assertThat(
            "The hosted template must not repeat the full first-host lookup",
            this.mergeMonikers(),
            XhtmlMatchers.hasXPaths(
                "/*[local-name()='stylesheet' and @version='3.0']",
                "/*/*[local-name()='function' and @name='eo:moniker-refs' and not(@cache)]",
                "/*/*[local-name()='function' and @name='eo:hosted-binding' and not(@cache)]",
                "/*/*[local-name()='template' and @priority='1']/*[local-name()='variable' and @name='owner' and @select='ancestor::o[eo:abstract(.)][1]']",
                "/*/*[local-name()='template' and @priority='1']/*[local-name()='variable' and @name='binding' and @select=\"key('moniker-binding', concat(generate-id($owner), ' ', eo:resolved-ref(.)), root(.))[1]\"]"
            )
        );
    }

    @Test
    void guardsExpensiveTemplatePredicates() {
        MatcherAssert.assertThat(
            "Cheap predicates must reject nodes before hosted/applied lookups",
            this.mergeMonikers(),
            XhtmlMatchers.hasXPaths(
                "/*/*[local-name()='template' and @match=\"o[starts-with(@base, $eo:xi-dot)][exists(eo:hosted-binding(.))]\"]",
                "/*/*[local-name()='template' and @match=\"o[starts-with(@base, $eo:xi-dot)][exists(o)][not(exists(@name))][exists(eo:applied-handle(.))]\"]"
            )
        );
    }

    @Test
    void walksArgumentsOneByOne() {
        MatcherAssert.assertThat(
            "The canonical run of labels must be read one argument at a time, not against the whole tail of siblings",
            this.sheet("unnecessary-as.xsl"),
            XhtmlMatchers.hasXPath(
                "/*/*[local-name()='function' and @name='eo:all-alphas']//*[local-name()='variable' and @name='next' and @select='$elem/following-sibling::o[1]']"
            )
        );
    }

    @Test
    void sortsOnlyMultipleDispatches() {
        MatcherAssert.assertThat(
            "Dispatch ordering must sort only when at least two candidates exist",
            this.mergeMonikers(),
            XhtmlMatchers.hasXPaths(
                "/*/*[local-name()='function' and @name='eo:moniker-refs']/*[local-name()='variable' and @name='dispatch']/*[local-name()='choose']/*[local-name()='when' and @test='exists($dispatches[2])']/*[local-name()='perform-sort' and @select='$dispatches']",
                "/*/*[local-name()='function' and @name='eo:moniker-refs']/*[local-name()='variable' and @name='dispatch']/*[local-name()='choose']/*[local-name()='otherwise']/*[local-name()='sequence' and @select='$dispatches']"
            )
        );
    }

    @Test
    void doesNotWarnOnLocalWithoutName() {
        final List<String> warnings = new ArrayList<>(0);
        final Appender appender = new AppenderSkeleton() {
            @Override
            protected void append(final LoggingEvent event) {
                if (event.getLevel().isGreaterOrEqual(Level.WARN)) {
                    warnings.add(String.valueOf(event.getRenderedMessage()));
                }
            }

            @Override
            public void close() {
                // Nothing to release: this appender holds no resources.
            }

            @Override
            public boolean requiresLayout() {
                return false;
            }
        };
        final Logger root = Logger.getRootLogger();
        root.addAppender(appender);
        try {
            new Xsline(
                new StClasspath("/org/eolang/printer/print/restore-local-names.xsl")
            ).pass(
                new XMLDocument(
                    "<object><o base='.a'><o base='Q.d'><o base='x.r.b' local='h'/></o></o></object>"
                )
            );
        } finally {
            root.removeAppender(appender);
        }
        MatcherAssert.assertThat(
            "restore-local-names.xsl must not warn about an empty sequence when a @local node has no @name",
            warnings.stream().noneMatch(msg -> msg.contains("empty sequence")),
            Matchers.is(true)
        );
    }

    @ParameterizedTest
    @ClasspathSource(value = "org/eolang/printer/print-packs/yaml", glob = "**.yaml")
    void printsToParseableEo(final String pack) throws IOException {
        final Xtory xtory = new XtSticky(new XtYaml(pack));
        Assumptions.assumeTrue(xtory.map().get("skip") == null);
        Assumptions.assumeTrue(
            !Boolean.FALSE.equals(xtory.map().get("reprints")),
            "'reprints: false' packs need not reprint to themselves (#5739)"
        );
        final String printed = this.printed(xtory);
        MatcherAssert.assertThat(
            String.format(
                "Expected EO should reprint to itself, but was:%n%s",
                printed
            ),
            this.asXmir(printed, this.weights(xtory)).toEO(),
            Matchers.equalTo(printed)
        );
    }

    @ParameterizedTest
    @ClasspathSource(value = "org/eolang/printer/eo-packs/print/", glob = "**.yaml")
    void checksPrintPacks(final String yaml) {
        final Xtory story = new XtSticky(
            new XtStrictAfter(
                new XtYaml(
                    yaml,
                    eo -> new EoSyntax(
                        String.format("%s%n", eo), new TrDefault<>()
                    ).parsed(),
                    new TrFull()
                )
            )
        );
        Assumptions.assumeTrue(story.map().get("skip") == null);
        MatcherAssert.assertThat(
            "The printing XSL sheet should transform XMIR as expected",
            story,
            new XtoryMatcher()
        );
    }

    @Test
    void foldsAPayloadOnlyLiteralIntoAConst() {
        MatcherAssert.assertThat(
            "an argument whose own text is its whole payload, with no nested value, must fold into a const carrying that same text",
            new Xsline(new StClasspath("/org/eolang/printer/print/dataized-to-const.xsl")).pass(
                new XMLDocument(
                    "<p><o base='.as-bytes'><o base='Φ.dataized'><o base='Φ.bytes'>2A-</o></o></o></p>"
                )
            ),
            XhtmlMatchers.hasXPath("//o[@base='Φ.bytes' and @const and text()='2A-']")
        );
    }

    @Test
    void foldsALiteralWhoseOwnPayloadIsNested() {
        MatcherAssert.assertThat(
            "an argument with no direct text of its own, only a nested value child (the everyday shape for a number literal), must fold into a const with that child untouched and no direct text of its own",
            new Xsline(new StClasspath("/org/eolang/printer/print/dataized-to-const.xsl")).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<p><o base='.as-bytes'><o base='Φ.dataized'>",
                        "<o base='Φ.number'><o base='Φ.bytes'>2A-</o></o>",
                        "</o></o></p>"
                    )
                )
            ),
            XhtmlMatchers.hasXPath(
                "//o[@base='Φ.number' and @const and not(text()[normalize-space()]) and o[@base='Φ.bytes' and text()='2A-']]"
            )
        );
    }

    @Test
    void copiesTheOriginalUnchangedWhenNoArgumentExists() {
        MatcherAssert.assertThat(
            "a Φ.dataized wrapper with nothing to fold must be copied through untouched",
            new Xsline(new StClasspath("/org/eolang/printer/print/dataized-to-const.xsl")).pass(
                new XMLDocument(
                    "<p><o base='.as-bytes'><o base='Φ.dataized'/></o></p>"
                )
            ),
            XhtmlMatchers.hasXPath("//o[@base='.as-bytes']/o[@base='Φ.dataized' and not(node())]")
        );
    }

    @Test
    void keepsLiteralPayloadApartFromArgument() {
        MatcherAssert.assertThat(
            "the payload of a data literal must not be glued to the text of its argument - this fragment is the shape #5721 would produce, not one the current pipeline can build yet (#6102)",
            new Xsline(new StClasspath("/org/eolang/printer/print/dataized-to-const.xsl")).pass(
                new XMLDocument(
                    String.join(
                        "",
                        "<p><o base='.as-bytes' name='x'><o base='Φ.dataized'>",
                        "<o base='Φ.bytes'>01-02<o base='Φ.number'>5</o></o>",
                        "</o></o></p>"
                    )
                )
            ),
            XhtmlMatchers.hasXPath(
                "//o[@base='Φ.bytes' and @const and text()='01-02' and o[text()='5']]"
            )
        );
    }

    @Test
    void preservesNestedConstHandleFromRuntime() throws IOException {
        MatcherAssert.assertThat(
            "the const handle must survive printing from a nested formation",
            new Xmir(
                new EoSyntax(
                    String.join(
                    System.lineSeparator(),
                    "[^list index] > back",
                    "  index.is-integer.if > @",
                    "    if.",
                    "      0.gt",
                    "        number (list.length.minus index)! >> start",
                    "      list",
                    "      list.reducedi",
                    "        *",
                    "        if. > [^list accum item idx] >>",
                    "          idx.gte start",
                    "          accum.with item",
                    "          accum",
                    "    T \"Given index must be an integer\""
                    )
                ).parsed()
            ).toEO(),
            Matchers.allOf(
                Matchers.containsString("! >> start"),
                Matchers.containsString("idx.gte start")
            )
        );
    }

    @Test
    void keepsConstReferenceOfItsOwner() {
        MatcherAssert.assertThat(
            "the outer const handle owns the explicit outer reference",
            XmirTest.ownedMonikers(),
            XhtmlMatchers.hasXPath("/targets[@const='outer-const']")
        );
    }

    @Test
    void keepsLocalReferenceOfItsOwner() {
        MatcherAssert.assertThat(
            "the outer local handle owns the explicit outer reference",
            XmirTest.ownedMonikers(),
            XhtmlMatchers.hasXPath("/targets[@local='outer-local']")
        );
    }

    private static XML ownedMonikers() {
        return new Xsline(
            new StClasspath("/org/eolang/printer/print/owned-monikers.xsl")
        ).pass(
            new XMLDocument(
                String.join(
                    "",
                    "<object><o name='outer'>",
                    "<o base='Φ.number' name='a🌵const' local='outer-const' const='' pipe=''>42</o>",
                    "<o base='Φ.number' name='a🌵local' local='outer-local' pipe=''>42</o>",
                    "<o name='inner'>",
                    "<o base='Φ.number' name='a🌵const' local='inner-const' const='' pipe=''>43</o>",
                    "<o base='Φ.number' name='a🌵local' local='inner-local' pipe=''>43</o>",
                    "<o base='ξ.ρ.a🌵const' name='constref'/>",
                    "<o base='ξ.ρ.a🌵local' name='localref'/>",
                    "</o></o></object>"
                )
            )
        );
    }

    private String printed(final Xtory xtory) {
        final String origin = (String) xtory.map().get("origin");
        final String expected;
        if (xtory.map().containsKey("printed")) {
            expected = (String) xtory.map().get("printed");
            MatcherAssert.assertThat(
                "The 'printed' section repeats 'origin' verbatim and must be deleted from the pack, since a pack without 'printed' already expects the printer to reproduce its 'origin'",
                expected,
                Matchers.not(Matchers.equalTo(origin))
            );
        } else {
            expected = origin;
        }
        return expected;
    }

    private Xmir asXmir(final String program, final Map<PenaltyKey, Integer> config)
        throws IOException {
        final XML xml = new EoSyntax(new InputOf(program)).parsed();
        MatcherAssert.assertThat(
            "Original EO should be parsed without errors",
            xml,
            Matchers.not(XhtmlMatchers.hasXPath("//errors/error"))
        );
        return new Xmir(xml, config);
    }

    private XML mergeMonikers() {
        return this.sheet("merge-monikers.xsl");
    }

    private XML sheet(final String name) {
        return new XMLDocument(
            new UncheckedText(
                new TextOf(
                    new ResourceOf(
                        String.format("org/eolang/printer/print/%s", name),
                        XmirTest.class
                    )
                )
            ).asString()
        );
    }

    private Map<PenaltyKey, Integer> weights(final Xtory xtory) {
        final Object block = xtory.map().get("penalties");
        MatcherAssert.assertThat(
            "Each print-pack must declare a 'penalties' block",
            block,
            Matchers.notNullValue()
        );
        final Map<PenaltyKey, Integer> weights = new EnumMap<>(PenaltyKey.class);
        for (final Map.Entry<?, ?> entry : ((Map<?, ?>) block).entrySet()) {
            weights.put(
                PenaltyKey.valueOf((String) entry.getKey()),
                ((Number) entry.getValue()).intValue()
            );
        }
        return weights;
    }

    private String printedReceiver() throws IOException {
        return new Xmir(
            new EoSyntax(
                new InputOf(
                    String.join(
                        String.valueOf('\n'),
                        "[] > foo",
                        "",
                        "  eq. ++> can-x",
                        "    as-bytes.",
                        "      dataized 5",
                        "    40-14-00-00-00-00-00-00"
                    )
                )
            ).parsed()
        ).toEO();
    }
}
