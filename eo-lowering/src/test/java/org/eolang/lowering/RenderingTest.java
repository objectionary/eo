/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
import com.jcabi.xml.XSLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.SecureRandom;
import java.util.Arrays;
import java.util.Map;
import java.util.stream.Collectors;
import javax.tools.ToolProvider;
import org.cactoos.list.ListOf;
import org.eolang.jucs.ClasspathSource;
import org.eolang.xax.XtSticky;
import org.eolang.xax.XtYaml;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/**
 * Tests of the class {@link Rendering}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class RenderingTest {

    /**
     * A temporary directory for the test. It is a field, and not an argument
     * of the test method, because a parameterized test cannot take it as an
     * argument.
     */
    @Mktmp
    private Path dir;

    @ParameterizedTest
    @ClasspathSource(value = "org/eolang/lowering/render-packs/", glob = "**.yaml")
    void rendersTheAtomsOfAPack(final String yaml) throws IOException {
        MatcherAssert.assertThat(
            "every demand of the pack must be met by what the rendering wrote, but some werent",
            new RenderPack(new XtSticky(new XtYaml(yaml)), this.dir).unmet(),
            Matchers.empty()
        );
    }

    @ParameterizedTest
    @ClasspathSource(
        value = "org/eolang/lowering/render-packs/",
        glob = "a-deferred-self-call-reads-list-tails-lazily.yaml"
    )
    void readsAListTailOnlyWhenTheNextComparisonNeedsIt(final String yaml) throws Exception {
        MatcherAssert.assertThat(
            "the comparison read a skipped attribute or lost the required failure",
            new RenderPack(new XtSticky(new XtYaml(yaml)), this.dir).run("Lists"),
            Matchers.contains("false", "false", "next")
        );
    }

    @ParameterizedTest
    @ClasspathSource(
        value = "org/eolang/lowering/render-packs/",
        glob = "a-stub-that-fires-inside-its-own-formation-asks-its-exit-before-it-computes-the-next-level.yaml"
    )
    void readsAnInputOnlyWhenTheExitLetsTheRunGoOn(final String yaml) throws Exception {
        MatcherAssert.assertThat(
            "a level read an input its exit skips, or lost the failure of an input it needs",
            new RenderPack(new XtSticky(new XtYaml(yaml)), this.dir).run("Orbits"),
            Matchers.contains("0.0", "0.0", "1.0", "1.0", "0.0", "broken", "broken")
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "<const type='double' bytes='3F-F0-00-00-00-00-00-00'>1.0d</const>|Double.longBitsToDouble(0x3FF0000000000000L)",
            "<const type='double' bytes='80-00-00-00-00-00-00-00'>-0.0d</const>|Double.longBitsToDouble(0x8000000000000000L)",
            "<local name='angle' type='double'/>|angle"
        }
    )
    void takesADoubleOutOfTheBytesItWasTurnedInto(final String value, final String expected) {
        MatcherAssert.assertThat(
            "a double turned into bytes and back was not that double itself",
            new PlacedTree(
                "<main type='Phi'><return><cast from='byte[]' to='double' type='double'>",
                "<cast from='double' to='byte[]' type='byte[]'>", value,
                "</cast></cast></return></main>"
            ).body().strip(),
            Matchers.equalTo(String.format("return %s;", expected))
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "L_number_neg|''|a - b",
            "L_number_times|<const type='double' bytes='BF-F0-00-00-00-00-00-00'>-1.0d</const>|a - b",
            "L_number_times|<const type='double' bytes='C0-00-00-00-00-00-00-00'>-2.0d</const>|a + b * -2.0d"
        }
    )
    void subtractsOnlyWhatIsAddedTimesMinusOne(
        final String lambda, final String factor, final String expected
    ) {
        MatcherAssert.assertThat(
            "a sum with an opposite number was not a difference, or another sum became one",
            new PlacedTree(
                "<main type='double'><return><op λ='L_number_plus' type='double'>",
                "<local name='a' type='double'/><read of='𝜎7' type='double' params=''/>",
                "</op></return></main><slot name='𝜎7' type='double' params=''><return>",
                String.format("<op λ='%s' type='double'>", lambda),
                "<local name='b' type='double'/>", factor,
                "</op></return></slot>"
            ).body().strip(),
            Matchers.equalTo(String.format("return %s;", expected))
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "00-00-00-00-00-00-00-00|0.0d|a < b * c",
            "40-08-00-00-00-00-00-00|3.0d|3.0d > a - b * c"
        }
    )
    void comparesTwoNumbersInsteadOfZeroWithTheirDifference(
        final String bytes, final String zero, final String expected
    ) {
        MatcherAssert.assertThat(
            "zero compared with a difference was not a comparison, or another number became one",
            new PlacedTree(
                "<main type='boolean'><return><op λ='L_number_gt' type='boolean'>",
                String.format("<const type='double' bytes='%s'>%s</const>", bytes, zero),
                "<read of='𝜎9' type='double' params=''/></op></return></main>",
                "<slot name='𝜎9' type='double' params=''><return>",
                "<op λ='L_number_plus' type='double'><local name='a' type='double'/>",
                "<op λ='L_number_neg' type='double'><op λ='L_number_times' type='double'>",
                "<local name='b' type='double'/><local name='c' type='double'/>",
                "</op></op></op></return></slot>"
            ).body().strip(),
            Matchers.equalTo(String.format("return %s;", expected))
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "<local name='x' type='double'/>|-x",
            "<const type='double' bytes='C0-08-00-00-00-00-00-00'>-3.0d</const>|-(-3.0d)",
            "<op λ='L_number_neg' type='double'><local name='y' type='double'/></op>|-(-y)",
            "<op λ='L_number_div' type='double'><local name='x' type='double'/><local name='y' type='double'/></op>|-(x / y)"
        }
    )
    void negatesWhatIsMultipliedByMinusOne(final String value, final String expected) {
        MatcherAssert.assertThat(
            "a number times minus one was not that number negated",
            new PlacedTree(
                "<main type='double'><return><op λ='L_number_times' type='double'>", value,
                "<const type='double' bytes='BF-F0-00-00-00-00-00-00'>-1.0d</const>",
                "</op></return></main>"
            ).body().strip(),
            Matchers.equalTo(String.format("return %s;", expected))
        );
    }

    @Test
    void keepsParenthesesAroundASubtractedDifference() {
        MatcherAssert.assertThat(
            "a difference taken away from a number lost its parentheses",
            new PlacedTree(
                "<main type='double'><return><op λ='L_number_plus' type='double'>",
                "<local name='x' type='double'/><op λ='L_number_neg' type='double'>",
                "<op λ='L_number_plus' type='double'><local name='y' type='double'/>",
                "<op λ='L_number_neg' type='double'><local name='z' type='double'/></op>",
                "</op></op></op></return></main>"
            ).body().strip(),
            Matchers.equalTo("return x - (y - z);")
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "<return><const type='byte[]' bytes='01-'>new byte[] {(byte) 0x01}</const></return>|true",
            "<return><raw type='byte[]'>this.unknown()</raw></return>|true",
            "<return><const type='byte[]' bytes='3F-F0-00-00-00-00-00-00'>ones</const></return>|false",
            "<throw><raw type='String'>message</raw></throw>|false",
            "<return><read of='𝜎1' type='byte[]' params=''/></return>|false"
        }
    )
    void readsTheBytesOfAJoinAsANumberUnlessTheyAreADouble(final String arm, final boolean read) {
        MatcherAssert.assertThat(
            "the join of a double and another value lost a conversion or kept a useless one",
            new PlacedTree(
                "<main type='Phi'><return><cast from='byte[]' to='double' type='double'>",
                "<read of='𝜎2' type='byte[]' params=''/></cast></return></main>",
                "<slot name='𝜎1' type='byte[]' params=''><return>",
                "<cast from='double' to='byte[]' type='byte[]'><local name='input' type='double'/>",
                "</cast></return></slot><slot name='𝜎2' type='byte[]' params=''><fork>",
                "<test><local name='negative' type='boolean'/></test>",
                "<left><return><read of='𝜎1' type='byte[]' params=''/></return></left>",
                "<right>", arm, "</right></fork></slot>"
            ).body().contains("new BytesOf("),
            Matchers.equalTo(read)
        );
    }

    @ParameterizedTest
    @CsvSource({"false, 0, 1", "true, -1, -1"})
    void keepsPredicatesLazy(final boolean value, final int expected, final int mixed)
        throws Exception {
        MatcherAssert.assertThat(
            "the predicate was recomputed or returned the wrong bits",
            new PredicateBranches(this.dir).check(value),
            Matchers.equalTo(new int[]{expected, expected, expected, mixed, 1})
        );
    }

    @Test
    void comparesProvenDoublesTheWayNumberEqDoes() throws Exception {
        MatcherAssert.assertThat(
            "some proven doubles were not compared the way number.eq compares them",
            new DoubleEquality(this.dir, "L_number_eq").mismatches("proven-doubles.csv"),
            Matchers.empty()
        );
    }

    @Test
    void comparesTheBytesOfProvenDoublesBitByBit() throws Exception {
        MatcherAssert.assertThat(
            "some bytes of proven doubles were not compared bit by bit",
            new DoubleEquality(this.dir, "L_bytes_eq").mismatches("double-bytes.csv"),
            Matchers.empty()
        );
    }

    @ParameterizedTest
    @CsvSource({"-0.0, false, 2", "NaN, false, 2", "7.25, true, 3"})
    void keepsPrimitiveCachesLazy(final double value, final boolean retry, final long attempts)
        throws Exception {
        final String methods = new XSLDocument(
            String.join(
                "",
                "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:template match=\"/\"><methods>",
                "<xsl:for-each select=\"/tree/slot\"><xsl:value-of select=\"eo:method(., '    ')\"/></xsl:for-each>",
                "</methods></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).transform(
            new XMLDocument(
                String.join(
                    "",
                    "<tree><slot name='𝜎7' type='double' params=''>",
                    "<return><raw type='double'>this.read()</raw></return></slot>",
                    "<slot name='𝜎8' type='double' params=''>",
                    "<return><raw type='double'>this.read()</raw></return></slot>",
                    "<slot name='𝜎9' type='double' params=''>",
                    "<return><raw type='double'>this.fail()</raw></return></slot></tree>"
                )
            )
        ).xpath("/methods/text()").get(0);
        final Path output = Files.createTempDirectory(this.dir, "cache-");
        final Path source = output.resolve("Cache.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Cache {",
                "    private double value;",
                "    private boolean retry;",
                "    private int attempts;",
                "    private double read() {",
                "        if (++this.attempts == 1 && this.retry) {",
                "            throw new IllegalStateException();",
                "        }",
                "        return this.value;",
                "    }",
                "    private double fail() { throw new IllegalStateException(); }",
                methods,
                "    public static long[] check(double value, boolean retry) {",
                "        Cache cache = new Cache();",
                "        cache.value = value;",
                "        cache.retry = retry;",
                "        if (retry) {",
                "            try { cache.𝜎7(); } catch (IllegalStateException ignored) { }",
                "        }",
                "        return new long[] {",
                "            Double.doubleToRawLongBits(cache.𝜎7()),",
                "            Double.doubleToRawLongBits(cache.attempts > 0 ? cache.𝜎7() : cache.𝜎9()),",
                "            Double.doubleToRawLongBits(cache.𝜎8()),",
                "            cache.attempts",
                "        };",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        final long bits = Double.doubleToRawLongBits(value);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            MatcherAssert.assertThat(
                "the primitive caches did not retain their independently computed bits",
                (long[]) loader.loadClass("Cache")
                    .getMethod("check", double.class, boolean.class).invoke(null, value, retry),
                Matchers.equalTo(new long[]{bits, bits, bits, attempts})
            );
        }
    }

    @ParameterizedTest
    @CsvSource({"16.0, 1.0, 0", "15.0, 8.0, 1", "14.0, 22.0, 1"})
    void readsTheCaptureOnlyOnThePathsThatNeedIt(
        final double depth, final double expected, final int reads
    ) throws Exception {
        MatcherAssert.assertThat(
            "a recursive level computed a wrong number, or read the capture when it did not need it",
            new RecursiveLevel(
                this.dir, "<read of='𝜎8' type='double' params=''/>"
            ).check(depth),
            Matchers.equalTo(new double[]{expected, reads})
        );
    }

    @ParameterizedTest
    @CsvSource({"15.0, 17.0", "14.0, 43.0"})
    void readsAgainAfterAForkWhatOneSideOfItReadAlone(final double depth, final double expected)
        throws Exception {
        MatcherAssert.assertThat(
            "a local of one side of a fork was read out of its scope, or lost its value",
            new RecursiveLevel(
                this.dir,
                String.join(
                    "", "<op λ='L_number_plus' type='double'>",
                    "<read of='𝜎8' type='double' params=''/>",
                    "<read of='𝜎4' type='double' params=''/></op>"
                )
            ).check(depth),
            Matchers.equalTo(new double[]{expected, 2.0d})
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "𝜎1|𝜎6|𝜎1 / Helper.number(𝜎1, 4.0d)",
            "𝜎6|𝜎1|Helper.number(() -> this.𝜎1(), 4.0d) / this.𝜎1()"
        }
    )
    void passesTheCaptureAlreadyReadToTheHelper(
        final String left, final String right, final String expected
    ) {
        MatcherAssert.assertThat(
            "the helper did not take the capture already read, or took one that was not",
            new PlacedTree(
                "<main type='Phi'><return><op λ='L_number_div' type='double'>",
                String.format("<read of='%s' type='double' params=''/>", left),
                String.format("<read of='%s' type='double' params=''/>", right),
                "</op></return></main><slot name='𝜎1' type='double' params=''><return>",
                "<cast from='Phi' to='double' type='double'><raw type='Phi'>origin</raw></cast>",
                "</return></slot><slot name='𝜎6' type='double' params=''><return>",
                "<helper class='Helper' type='double'><supplier type='double'>",
                "<read of='𝜎1' type='double' params=''/></supplier>",
                "<const type='double' bytes='40-10-00-00-00-00-00-00'>4.0d</const>",
                "</helper></return></slot>"
            ).body(),
            Matchers.containsString(expected)
        );
    }

    @ParameterizedTest
    @CsvSource({"true, 12.0", "false, 6.0"})
    void schedulesLiteralBranchesWithoutReadingUnusedOperands(
        final boolean negative, final double expected
    ) throws Exception {
        MatcherAssert.assertThat(
            "the literal did not keep the unused computation lazy",
            new LiteralBranches(
                this.dir, "<read of='𝜎2' type='boolean' params=''/>"
            ).check(negative),
            Matchers.equalTo(new double[]{expected, 1.0d})
        );
    }

    @Test
    void sharesTheFirstReadOfBothLiteralArms() {
        MatcherAssert.assertThat(
            "the common value was not scheduled exactly once before the fork",
            new LiteralBranches(
                this.dir, "<local name='this.negative' type='boolean'/>"
            ).body().lines()
                .map(String::strip).filter(line -> line.contains("capture")).toList(),
            Matchers.contains("final double 𝜎4 = capture.getAsDouble();")
        );
    }

    @ParameterizedTest
    @CsvSource({"0", "1", "255", "256", "257", "1023", "1024", "1025", "4696", "10000", "65536"})
    void preservesTheBytesOfACompiledLiteral(final int size) throws Exception {
        final byte[] expected = new byte[size];
        for (int idx = 0; idx < size; ++idx) {
            expected[idx] = (byte) idx;
        }
        final StringBuilder bytes = new StringBuilder();
        for (final byte value : expected) {
            bytes.append(String.format("%02X-", value));
        }
        if (size == 0) {
            bytes.append("--");
        }
        final String expression = new XSLDocument(
            String.join(
                "", "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:param name=\"bytes\"/>",
                "<xsl:template match=\"/\"><literal>",
                "<xsl:value-of select=\"eo:literal-of($bytes, 'byte[]')\"/>",
                "</literal></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).with("bytes", bytes.toString())
            .transform(new XMLDocument("<input/>"))
            .xpath("/literal/text()").get(0);
        final Path output = Files.createTempDirectory(this.dir, "literal-");
        final Path source = output.resolve("Literal.java");
        Files.writeString(
            source,
            String.format(
                "public final class Literal { public static byte[] bytes() { return %s; } }",
                expression
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            Assertions.assertArrayEquals(
                expected, (byte[]) loader.loadClass("Literal").getMethod("bytes").invoke(null),
                "the compiled literal must preserve every byte"
            );
        }
    }

    @Test
    void rendersNothingOfAnEntryWithNoProtocol(@Mktmp final Path temp) throws IOException {
        final Path home = Files.createDirectories(temp);
        Files.write(
            home.resolve("entries.tsv"),
            String.format("3\tΦ.slow%n").getBytes(StandardCharsets.UTF_8)
        );
        Files.write(home.resolve("voids.tsv"), new byte[0]);
        Files.createDirectories(temp.resolve("2-protocols"));
        new Rendering(
            RenderingTest.planted(temp, "slow", String.format("[] > slow%n  42 > @%n"))
        ).exec(temp);
        MatcherAssert.assertThat(
            "an entry whose run was killed must be rendered into nothing, but it is",
            temp.resolve("3-atoms").toFile().list(),
            Matchers.emptyArray()
        );
    }

    @Test
    void removesTheAtomsOfAnEarlierBuild(@Mktmp final Path temp) throws IOException {
        final Path home = Files.createDirectories(temp);
        Files.write(
            home.resolve("entries.tsv"),
            String.format("3\tΦ.slow%n").getBytes(StandardCharsets.UTF_8)
        );
        Files.write(home.resolve("voids.tsv"), new byte[0]);
        Files.createDirectories(temp.resolve("2-protocols"));
        final Path tables = RenderingTest.planted(
            temp, "slow", String.format("[] > slow%n  42 > @%n")
        );
        final Path stale = Files.createDirectories(
            temp.resolve("3-atoms").resolve("org").resolve("eolang")
        ).resolve("EOstale$EOφ.java");
        Files.write(stale, "// nothing".getBytes(StandardCharsets.UTF_8));
        new Rendering(tables).exec(temp);
        MatcherAssert.assertThat(
            "an atom of an earlier build must not survive the rendering, but it did",
            Files.exists(stale),
            Matchers.is(false)
        );
    }

    @Test
    void rendersTwoAnonymousEntriesInDistinctClasses(@Mktmp final Path temp)
        throws IOException {
        Files.write(
            temp.resolve("entries.tsv"),
            String.format("1\tΦ.foo.φ.α0%n2\tΦ.foo.φ.α1%n").getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            temp.resolve("voids.tsv"),
            String.format("𝜎1\t1\tx\tobject%n𝜎2\t2\ty\tobject%n").getBytes(StandardCharsets.UTF_8)
        );
        final Path tables = RenderingTest.planted(
            temp,
            "foo",
            String.format("[] > foo%n  bar > @%n    [x]%n      x > @%n    [y]%n      y > @%n")
        );
        for (final int idx : new ListOf<>(0, 1)) {
            final Path protocol = temp.resolve("2-protocols").resolve(
                new Locator(String.format("Φ.foo.φ.α%d", idx)).protocol()
            );
            Files.createDirectories(protocol.getParent());
            Files.write(
                protocol,
                String.format(
                    "<protocol><dataize at=\"Φ.l🌵.e1\"><manufactured meta=\"𝛿·0·1\">𝜎%d</manufactured></dataize></protocol>",
                    idx + 1
                ).getBytes(StandardCharsets.UTF_8)
            );
        }
        new Rendering(tables).exec(temp);
        MatcherAssert.assertThat(
            "two anonymous entries were not both rendered",
            Files.readString(temp.resolve("rendered.tsv"), StandardCharsets.UTF_8),
            Matchers.equalTo(String.format("1\tΦ.foo.φ.α0%n2\tΦ.foo.φ.α1%n"))
        );
    }

    @Test
    void foldsASymbolOfAStubThroughTheProtocolOfItsFormation(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a symbol the stub of minus minted must be computed by the body of minus, but it wasnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_neg\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><minted symbol=\"𝜎7\">𝜎5</minted></evaluate>",
                        "<evaluate λ=\"L_number_plus\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·2·1\">𝜎4</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·2·2\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿2·2\">𝛿·2·2</bound><minted symbol=\"𝜎8\">𝜎4 𝜎7</minted></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "new BytesOf(this.𝜎1()).asNumber() - new BytesOf(this.𝜎2()).asNumber()"
            )
        );
    }

    @Test
    void foldsTheStubAnotherStubFiresThoughItsEntryComesLater(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a stub that fires minus must compute it by the body of minus, but it didnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_neg\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><minted symbol=\"𝜎7\">𝜎5</minted></evaluate>",
                        "<evaluate λ=\"L_number_plus\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·2·1\">𝜎4</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·2·2\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿2·2\">𝛿·2·2</bound><minted symbol=\"𝜎8\">𝜎4 𝜎7</minted></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    ),
                    "L_number_less\tΦ.number.less\tΦ.number.less\tρ:number\tv🌵b:number"
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "new BytesOf(this.𝜎1()).asNumber() - new BytesOf(this.𝜎2()).asNumber()"
            )
        );
    }

    @Test
    void callsTheStubOfAFormationWhoseRootIsNoOperation(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a symbol of a stub whose formation computes no operation must dataize the stub, but it didnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_twice\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎4</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><minted symbol=\"𝜎9\">𝜎4</minted></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎9</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(".take(\"minus\")")
        );
    }

    @Test
    void foldsTheStubOfAFormationThatForksIntoATernary(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a symbol of a stub whose formation forks must be computed by a Java ternary, but it wasnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_bytes_eq\" by=\"morph\" at=\"Φ.a🌵1\">",
                        "<dataize at=\"Φ.a🌵2\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                        "<dataize at=\"Φ.a🌵3\"><dataized meta=\"𝛿·1·2\" number=\"0.0\">",
                        "00-00-00-00-00-00-00-00</dataized></dataize>",
                        "<bound meta=\"𝛿2·1\">𝛿·1·2</bound>",
                        "<minted symbol=\"𝜎7\">𝜎5 00-00-00-00-00-00-00-00</minted></evaluate>",
                        "<evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.a🌵4\">",
                        "<dataize at=\"Φ.a🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<joined symbol=\"𝜎8\" on=\"𝛿1·2\" left=\"𝜎4\" right=\"𝜎5\"/></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "Double.doubleToRawLongBits(new BytesOf(this.𝜎2()).asNumber()) == 0x0000000000000000L ? new BytesOf(this.𝜎1()).asNumber() : new BytesOf(this.𝜎2()).asNumber()"
            )
        );
    }

    @Test
    void foldsAJoinedBoolOfAStubIntoItsCondition(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a stub whose formation joins true and false on a condition must be computed by that condition, but it wasnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_gt\" by=\"dataize\" at=\"Φ.a🌵1\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎4</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                        "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·1·2\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿2·1\">𝛿·1·2</bound><minted symbol=\"𝜎7\">𝜎4 𝜎5</minted></evaluate>",
                        "<symbolized symbol=\"𝜎9\">FF-</symbolized><symbolized symbol=\"𝜎10\">00-</symbolized>",
                        "<evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.a🌵4\">",
                        "<dataize at=\"Φ.a🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<joined symbol=\"𝜎8\" on=\"𝛿1·2\" left=\"𝜎9\" right=\"𝜎10\"/></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "(new BytesOf(this.𝜎1()).asNumber() > new BytesOf(this.𝜎2()).asNumber() ? 0xFF : 0x00)"
            )
        );
    }

    @Test
    void foldsAJoinedBoolOfFalseAndTrueIntoTheNegationOfItsCondition(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a stub whose formation joins false and true on a condition must be computed by the negation of that condition, but it wasnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_gt\" by=\"dataize\" at=\"Φ.a🌵1\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎4</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                        "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·1·2\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿2·1\">𝛿·1·2</bound><minted symbol=\"𝜎7\">𝜎4 𝜎5</minted></evaluate>",
                        "<symbolized symbol=\"𝜎9\">00-</symbolized><symbolized symbol=\"𝜎10\">FF-</symbolized>",
                        "<evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.a🌵4\">",
                        "<dataize at=\"Φ.a🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<joined symbol=\"𝜎8\" on=\"𝛿1·2\" left=\"𝜎9\" right=\"𝜎10\"/></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "(!(new BytesOf(this.𝜎1()).asNumber() > new BytesOf(this.𝜎2()).asNumber()) ? 0xFF : 0x00)"
            )
        );
    }

    @Test
    void foldsAJoinedSymbolWhoseSidesDisagreeAsBytes(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a stub whose formation joins a number and a bool must be computed as bytes, but it wasnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_bytes_eq\" by=\"morph\" at=\"Φ.a🌵1\">",
                        "<dataize at=\"Φ.a🌵2\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                        "<dataize at=\"Φ.a🌵3\"><dataized meta=\"𝛿·1·2\" number=\"0.0\">",
                        "00-00-00-00-00-00-00-00</dataized></dataize>",
                        "<bound meta=\"𝛿2·1\">𝛿·1·2</bound>",
                        "<minted symbol=\"𝜎7\">𝜎5 00-00-00-00-00-00-00-00</minted></evaluate>",
                        "<symbolized symbol=\"𝜎9\">FF-</symbolized>",
                        "<evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.a🌵4\">",
                        "<dataize at=\"Φ.a🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<joined symbol=\"𝜎8\" on=\"𝛿1·2\" left=\"𝜎4\" right=\"𝜎9\"/></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                "Double.doubleToRawLongBits(new BytesOf(this.𝜎2()).asNumber()) == 0x0000000000000000L ? java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(this.𝜎1()).asNumber()).array() : new byte[] {(byte) 0xFF};"
            )
        );
    }

    @Test
    void callsTheStubOfAFormationThatThrowsOnASideOfItsFork(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a symbol of a stub whose formation throws on a side of a fork must dataize the stub, but it didnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_bytes_eq\" by=\"morph\" at=\"Φ.t🌵1\">",
                        "<dataize at=\"Φ.t🌵2\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                        "<dataize at=\"Φ.t🌵3\"><dataized meta=\"𝛿·1·2\" number=\"0.0\">",
                        "00-00-00-00-00-00-00-00</dataized></dataize>",
                        "<bound meta=\"𝛿2·1\">𝛿·1·2</bound>",
                        "<minted symbol=\"𝜎7\">𝜎5 00-00-00-00-00-00-00-00</minted></evaluate>",
                        "<evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.t🌵4\">",
                        "<dataize at=\"Φ.t🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎7</manufactured></dataize>",
                        "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                        "<joined symbol=\"𝜎8\" on=\"𝛿1·2\" left=\"𝜎4\" right=\"𝜎5\" terminator=\"𝜎5\"/></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎8</manufactured>"
                    )
                ).resolve("3-atoms/org/eolang/EOnumber$EOless$EOφ.java"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString(
                ".take(\"minus\")"
            )
        );
    }

    @Test
    void listsTheRenderedEntriesInTheirOrderThoughStubsComeFirst(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "the rendered entries must keep the order of the entries, but they didnt",
            Files.readString(
                RenderingTest.folded(
                    temp,
                    String.join(
                        "",
                        "<evaluate λ=\"L_number_neg\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                        "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                        "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><minted symbol=\"𝜎7\">𝜎5</minted></evaluate>",
                        "<manufactured meta=\"𝛿·0·1\">𝜎7</manufactured>"
                    )
                ).resolve("rendered.tsv"),
                StandardCharsets.UTF_8
            ),
            Matchers.equalTo(String.format("1\tΦ.number.less%n2\tΦ.number.minus%n"))
        );
    }

    @Test
    @Timeout(value = 120L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void rendersAnEntryWithManyAliasedMetasInTime(@Mktmp final Path temp) throws IOException {
        final int count = new SecureRandom().nextInt(500) + 2000;
        final StringBuilder records = new StringBuilder();
        final StringBuilder binds = new StringBuilder();
        for (int idx = 1; idx <= count; ++idx) {
            records.append(
                String.format(
                    "<applied meta=\"𝑒·0·%1$d\" of=\"Φ.bytes\"><symbol attr=\"φ\">𝜎1</symbol></applied><morphed meta=\"𝑛·%1$d·1\">𝑒·0·%1$d</morphed><answered meta=\"𝑛·%1$d·2\">𝑛·%1$d·1</answered><bound meta=\"𝛿%1$d·1\">𝑛·%1$d·2</bound>",
                    idx
                )
            );
            binds.append(String.format("<meta attr=\"a%1$d\">𝛿%1$d·1</meta>", idx));
        }
        Files.write(
            temp.resolve("entries.tsv"),
            String.format("4\tΦ.mix%n").getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            temp.resolve("voids.tsv"),
            String.format("𝜎1\t4\tv🌵b\tbytes%n").getBytes(StandardCharsets.UTF_8)
        );
        final Path tables = RenderingTest.planted(
            temp, "mix", String.format("[b] > mix%n  T b > @%n")
        );
        final Path protocol = temp.resolve("2-protocols").resolve(new Locator("Φ.mix").protocol());
        Files.createDirectories(protocol.getParent());
        Files.write(
            protocol,
            String.format(
                "<protocol><dataize at=\"Φ.l🌵.e4\"><boxed meta=\"𝑛·0·1\">Φ.l🌵.e4.φ</boxed><morph at=\"𝑛·0·1\">%s<applied meta=\"𝑛·0·2\" of=\"Φ.tuple\">%s</applied><applied meta=\"𝑛·0·3\" of=\"Φ.l🌵.throw\"><meta attr=\"x\">𝑛·0·2</meta></applied><morphed meta=\"𝑛·0·4\">𝑛·0·3</morphed></morph><unanswered λ=\"L_throw\" by=\"dataize\">𝑛·0·3</unanswered><stuck λ=\"L_throw\"/></dataize></protocol>",
                records, binds
            ).getBytes(StandardCharsets.UTF_8)
        );
        new Rendering(tables).exec(temp);
        MatcherAssert.assertThat(
            "an entry that throws a message of many aliased metas must not stay in EO, but it did",
            Files.readString(temp.resolve("rendered.tsv"), StandardCharsets.UTF_8),
            Matchers.equalTo(String.format("4\tΦ.mix%n"))
        );
    }

    @Test
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void triesToFoldASharedSymbolOnlyOnce(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a symbol many others share must not keep its entry from being rendered, but it did",
            Files.readString(
                RenderingTest.folded(
                    temp, new SharedSymbols(new SecureRandom().nextInt(10) + 40).xml()
                ).resolve("rendered.tsv"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString("Φ.number.minus")
        );
    }

    @Test
    @Timeout(value = 60L, threadMode = Timeout.ThreadMode.SEPARATE_THREAD)
    void rendersAnEntryWithManyJoinedSymbolsInTime(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "an entry with many joined symbols must not stay in EO, but it did",
            Files.readString(
                RenderingTest.folded(
                    temp, new JoinedSymbols(new SecureRandom().nextInt(100) + 3000).xml()
                ).resolve("rendered.tsv"),
                StandardCharsets.UTF_8
            ),
            Matchers.containsString("Φ.number.minus")
        );
    }

    @Test
    void failsNamingTheHomeWithoutProtocols(@Mktmp final Path temp) throws IOException {
        Files.write(
            Files.createDirectories(temp).resolve("entries.tsv"),
            String.format("5\tΦ.idle%n").getBytes(StandardCharsets.UTF_8)
        );
        final Path tables = RenderingTest.planted(
            temp, "idle", String.format("[] > idle%n  42 > @%n")
        );
        MatcherAssert.assertThat(
            "the failure must name the home with no protocols, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Rendering(tables).exec(temp),
                "a home without protocols must fail the rendering"
            ).getMessage(),
            Matchers.containsString(temp.toString())
        );
    }

    @Test
    void failsNamingTheAnswersItCannotFind(@Mktmp final Path temp) throws IOException {
        final Path tables = Files.createDirectories(temp.resolve("tables"));
        Files.write(tables.resolve("facts.xml"), "<facts/>".getBytes(StandardCharsets.UTF_8));
        MatcherAssert.assertThat(
            "the failure must name the answers that are missing, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Rendering(tables).exec(temp),
                "tables without the answers must fail the rendering"
            ).getMessage(),
            Matchers.containsString("answers.xml")
        );
    }

    static void compile(final Path source) {
        Assertions.assertNotNull(
            ToolProvider.getSystemJavaCompiler(), "a JDK compiler is required"
        );
        Assertions.assertEquals(
            0,
            ToolProvider.getSystemJavaCompiler().run(
                null, null, null, "--release", "17", "-encoding", "UTF-8", source.toString()
            ),
            source.toString()
        );
    }

    private static Path planted(final Path temp, final String name, final String program)
        throws IOException {
        Files.write(
            Files.createDirectories(temp.resolve("1-planting"))
                .resolve(String.format("%s.xmir", name)),
            new FixtureSyntax(program).parsed().toString().getBytes(StandardCharsets.UTF_8)
        );
        return new Inferred(
            temp.resolve("engine"),
            Map.of(String.format("%s.eo", name), program)
        ).value();
    }

    private static Path folded(final Path temp, final String body, final String... stubs)
        throws IOException {
        Files.write(
            temp.resolve("entries.tsv"),
            String.format("1\tΦ.number.less%n2\tΦ.number.minus%n")
                .getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            temp.resolve("voids.tsv"),
            String.format(
                "𝜎1\t1\tρ\tnumber%n𝜎2\t1\tv🌵b\tnumber%n𝜎4\t2\tρ\tnumber%n𝜎5\t2\tv🌵b\tnumber%n"
            ).getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            temp.resolve("stubs.tsv"),
            String.format(
                "%s%n%s%n%s",
                "L_number_minus\tΦ.number.minus\tΦ.number.minus\tρ:number\tv🌵b:number",
                "L_number_twice\tΦ.number.twice\tΦ.number.twice\tρ:number",
                Arrays.stream(stubs).map(stub -> String.format("%s%n", stub))
                    .collect(Collectors.joining())
            ).getBytes(StandardCharsets.UTF_8)
        );
        final Path tables = RenderingTest.planted(
            temp,
            "number",
            String.join(
                System.lineSeparator(),
                "+package",
                "",
                "[@] > number",
                "  [^ b] > less",
                "    ^.minus b > @",
                "  [^ b] > minus",
                "    ^.plus b.neg > @",
                "  [^] > twice",
                "    ^.plus ^ > @",
                "  [^] > neg",
                "    ^.times -1 > @",
                "  [] > plus /Q.number",
                "    ? > ^",
                "    ? > b /Q.number",
                "  [] > times /Q.number",
                "    ? > ^",
                "    ? > b /Q.number",
                ""
            )
        );
        final Path protocols = Files.createDirectories(temp.resolve("2-protocols"));
        Files.createDirectories(
            protocols.resolve(new Locator("Φ.number.less").protocol()).getParent()
        );
        Files.write(
            protocols.resolve(new Locator("Φ.number.less").protocol()),
            String.join(
                "",
                "<protocol><dataize at=\"Φ.l🌵.e1\">",
                "<evaluate λ=\"L_number_minus\" by=\"morph\" at=\"Φ.l🌵.e1\">",
                "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎1</manufactured></dataize>",
                "<bound meta=\"𝛿1·1\">𝛿·1·1</bound>",
                "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·1·2\">𝜎2</manufactured></dataize>",
                "<bound meta=\"𝛿2·1\">𝛿·1·2</bound><minted symbol=\"𝜎3\">𝜎1 𝜎2</minted></evaluate>",
                "<manufactured meta=\"𝛿·0·1\">𝜎3</manufactured></dataize></protocol>"
            ).getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            protocols.resolve(new Locator("Φ.number.minus").protocol()),
            String.format("<protocol><dataize at=\"Φ.l🌵.e2\">%s</dataize></protocol>", body)
                .getBytes(StandardCharsets.UTF_8)
        );
        new Rendering(tables).exec(temp);
        return temp;
    }
}
