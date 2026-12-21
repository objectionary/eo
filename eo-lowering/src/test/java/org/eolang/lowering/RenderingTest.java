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
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.tools.ToolProvider;
import org.cactoos.list.ListOf;
import org.cactoos.map.MapEntry;
import org.cactoos.map.MapOf;
import org.eolang.jucs.ClasspathSource;
import org.eolang.xax.XtSticky;
import org.eolang.xax.XtYaml;
import org.eolang.xax.Xtory;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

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
            new RenderingTest.Pack(new XtSticky(new XtYaml(yaml)), this.dir).unmet(),
            Matchers.empty()
        );
    }

    @ParameterizedTest
    @CsvSource(
        delimiter = '|',
        value = {
            "return this.𝜎2423 = (this.𝜎2422() + (new BytesOf(((java.nio.ByteBuffer.allocate(8).putDouble(1.0d).array()))).asNumber() * -1.0d));|return this.𝜎2423 = (this.𝜎2422() + (1.0d * -1.0d));",
            "new BytesOf(((java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(((java.nio.ByteBuffer.allocate(8).putDouble(0.0d).array()))).asNumber()).array()))).asNumber()|0.0d",
            "new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(-0.0d).array()).asNumber()|-0.0d",
            "new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(Double.longBitsToDouble(0x8000000000000000L)).array()).asNumber()|Double.longBitsToDouble(0x8000000000000000L)",
            "new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(2.5e-7d).array()).asNumber()|2.5e-7d",
            "new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(1.0d).array()).take()|new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(1.0d).array()).take()",
            "java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(-0.0d).array()).asNumber()).array()|java.nio.ByteBuffer.allocate(8).putDouble(-0.0d).array()",
            "\"new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(1.0d).array()).asNumber()\"|\"new BytesOf(java.nio.ByteBuffer.allocate(8).putDouble(1.0d).array()).asNumber()\""
        }
    )
    void simplifiesRoundTripsOfDoubleLiterals(final String java, final String expected) {
        MatcherAssert.assertThat(
            "the double literal was not rendered as expected",
            new XSLDocument(
                String.join(
                    "", "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                    "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                    "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                    "<xsl:param name=\"java\"/>",
                    "<xsl:template match=\"/\"><result>",
                    "<xsl:value-of select=\"eo:round-trip($java)\"/>",
                    "</result></xsl:template></xsl:stylesheet>"
                )
            ).with(new Hrefs()).with("java", java)
                .transform(new XMLDocument("<input/>"))
                .xpath("/result/text()").get(0),
            Matchers.equalTo(expected)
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
                "<xsl:value-of select=\"eo:primitive-cache(eo:cached('double', '𝜎7', 'this.read()'), '𝜎7')\"/>",
                "<xsl:value-of select=\"eo:primitive-cache(eo:cached('double', '𝜎8', 'this.read()'), '𝜎8')\"/>",
                "<xsl:value-of select=\"eo:primitive-cache(eo:cached('double', '𝜎9', 'this.fail()'), '𝜎9')\"/>",
                "</methods></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).transform(new XMLDocument("<input/>")).xpath("/methods/text()").get(0);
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
    @CsvSource({"16.0, 1.0, 0", "15.0, 8.0, 1", "14.0, 22.0, 2"})
    void schedulesRecursiveLevelsAtTheirFirstReads(
        final double depth, final double expected, final int reads
    ) throws Exception {
        final String body = this.scheduled("this.𝜎8()");
        final Path output = Files.createTempDirectory(this.dir, "level-");
        final Path source = output.resolve("Recursive.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Recursive {",
                "    static double number(java.util.function.DoubleSupplier capture, double 𝜎2) {",
                body,
                "    }",
                "    public static double[] check(double depth) {",
                "        var reads = new java.util.concurrent.atomic.AtomicInteger();",
                "        double result = number(() -> {",
                "            if (depth > 15.0d) { throw new IllegalStateException(); }",
                "            reads.incrementAndGet();",
                "            return 3.0d;",
                "        }, depth);",
                "        return new double[] { result, reads.get() };",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            MatcherAssert.assertThat(
                "a recursive level must compute each shared slot once and skip unused arms",
                (double[]) loader.loadClass("Recursive")
                    .getMethod("check", double.class).invoke(null, depth),
                Matchers.equalTo(new double[]{expected, reads})
            );
        }
    }

    @ParameterizedTest
    @CsvSource({"true, 12.0", "false, 6.0"})
    void schedulesLiteralBranchesWithoutReadingUnusedOperands(
        final boolean negative, final double expected
    ) throws Exception {
        final String body = this.literal();
        final Path output = Files.createTempDirectory(this.dir, "literal-");
        final Path source = output.resolve("Branch.java");
        Files.writeString(
            source,
            String.join(
                System.lineSeparator(),
                "public final class Branch {",
                "    private int reads;",
                "    private boolean chosen;",
                "    private boolean choose() { this.chosen = true; return this.negative; }",
                "    private double read() {",
                "        if (!this.chosen) { throw new IllegalStateException(); }",
                "        this.reads++;",
                "        return 6.0d;",
                "    }",
                "    private double fail() { throw new IllegalStateException(); }",
                "    private boolean negative;",
                "    private double number() {",
                body,
                "    }",
                "    public static double[] check(boolean negative) {",
                "        Branch branch = new Branch();",
                "        branch.negative = negative;",
                "        return new double[] { branch.number(), branch.reads };",
                "    }",
                "}"
            ),
            StandardCharsets.UTF_8
        );
        RenderingTest.compile(source);
        try (URLClassLoader loader = new URLClassLoader(new URL[]{output.toUri().toURL()})) {
            MatcherAssert.assertThat(
                "the literal did not keep the unused computation lazy",
                (double[]) loader.loadClass("Branch").getMethod("check", boolean.class)
                    .invoke(null, negative),
                Matchers.equalTo(new double[]{expected, 1.0d})
            );
        }
    }

    @Test
    void sharesTheFirstReadOfBothLiteralArms() {
        MatcherAssert.assertThat(
            "the common value was not scheduled exactly once before the fork",
            this.literal(),
            Matchers.containsString(
                "𝜎3 = 𝜎4;\n        }\n        final double 𝜎8;\n        if ("
            )
        );
    }

    @Test
    void keepsFramesWhoseBranchLocalsEscapeTheirScope() {
        MatcherAssert.assertThat(
            "a slot first read in one arm must not be scheduled again after the fork",
            this.scheduled("this.𝜎8() + this.𝜎4()"),
            Matchers.isEmptyString()
        );
    }

    @ParameterizedTest
    @ValueSource(ints = {0, 1, 255, 256, 257, 1023, 1024, 1025, 4696, 10_000, 65_536})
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
                "return this.𝜎3 = (new BytesOf(this.𝜎1()).asNumber() + (new BytesOf(this.𝜎2()).asNumber() * -1.0d));"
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
                "return this.𝜎3 = (new BytesOf(this.𝜎1()).asNumber() + (new BytesOf(this.𝜎2()).asNumber() * -1.0d));"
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
                "return this.𝜎3 = ((java.util.Arrays.equals(java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(this.𝜎2()).asNumber()).array(), new byte[] {(byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00})) ? new BytesOf(this.𝜎1()).asNumber() : new BytesOf(this.𝜎2()).asNumber());"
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
                "return this.𝜎3 = new byte[] {(byte) ((new BytesOf(this.𝜎1()).asNumber() > new BytesOf(this.𝜎2()).asNumber()) ? 0xFF : 0x00)};"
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
                "return this.𝜎3 = new byte[] {(byte) (!(new BytesOf(this.𝜎1()).asNumber() > new BytesOf(this.𝜎2()).asNumber()) ? 0xFF : 0x00)};"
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
                "return this.𝜎3 = ((java.util.Arrays.equals(java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(this.𝜎2()).asNumber()).array(), new byte[] {(byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00})) ? java.nio.ByteBuffer.allocate(8).putDouble(new BytesOf(this.𝜎1()).asNumber()).array() : new byte[] {(byte) 0xFF});"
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

    private String literal() {
        return new XSLDocument(
            String.join(
                "",
                "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:template match=\"/\"><body>",
                "<xsl:value-of select=\"eo:literal-schedule('        return this.𝜎8();&#10;', map{",
                "'𝜎4': eo:cached('double', '𝜎4', 'this.read()'),",
                "'𝜎3': replace(eo:cached('double', '𝜎3', '1.0d'),",
                "'        return this.𝜎3 = 1.0d;',",
                "'        if (this.negative) {&#10;",
                "            return this.𝜎3 = this.𝜎4();&#10;",
                "        } else {&#10;",
                "            return this.𝜎3 = this.𝜎4();&#10;        }', 'q'),",
                "'𝜎5': eo:cached('double', '𝜎5', 'this.𝜎3() * 2.0d'),",
                "'𝜎6': eo:cached('double', '𝜎6', 'this.fail()'),",
                "'𝜎7': replace(eo:cached('double', '𝜎7', '1.0d'),",
                "'        return this.𝜎7 = 1.0d;',",
                "'        if (this.negative) {&#10;",
                "            return this.𝜎7 = this.𝜎6();&#10;",
                "        } else {&#10;",
                "            return this.𝜎7 = this.𝜎3();&#10;        }', 'q'),",
                "'𝜎8': replace(eo:cached('double', '𝜎8', '1.0d'),",
                "'        return this.𝜎8 = 1.0d;',",
                "'        if (this.choose()) {&#10;",
                "            return this.𝜎8 = this.𝜎5();&#10;",
                "        } else {&#10;",
                "            return this.𝜎8 = this.𝜎3() + this.𝜎7() * 0.0d;&#10;        }', 'q')",
                "})?body\"/>",
                "</body></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).transform(new XMLDocument("<input/>"))
            .xpath("string(/body)").get(0);
    }

    private String scheduled(final String expression) {
        return new XSLDocument(
            String.join(
                "",
                "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ",
                "xmlns:eo=\"https://www.eolang.org\" version=\"3.0\">",
                "<xsl:import href=\"/org/eolang/lowering/rendering.xsl\"/>",
                "<xsl:param name=\"expression\"/>",
                "<xsl:template match=\"/\"><body>",
                "<xsl:value-of select=\"eo:scheduled(concat('        return ', $expression, ';&#10;'), map{",
                "'𝜎3': eo:cached('byte[]', '𝜎3', 'new byte[] {(byte) (this.𝜎2 &gt; 15.0d ? 0xFF : 0x00)}'),",
                "'𝜎4': eo:cached('double', '𝜎4', 'this.𝜎9()'),",
                "'𝜎6': eo:cached('double', '𝜎6', 'new Level((this.𝜎2 + 1.0d)).lambda()'),",
                "'𝜎7': eo:cached('double', '𝜎7', 'this.𝜎4() + this.𝜎4() + this.𝜎6() + this.𝜎6()'),",
                "'𝜎8': replace(eo:cached('double', '𝜎8', '1.0d'),",
                "'        return this.𝜎8 = 1.0d;',",
                "'        if (this.𝜎3()[0] == -1) {&#10;",
                "            return this.𝜎8 = 1.0d;&#10;",
                "        } else {&#10;",
                "            return this.𝜎8 = this.𝜎7();&#10;        }', 'q')",
                "}, '𝜎2', '𝜎9')\"/>",
                "</body></xsl:template></xsl:stylesheet>"
            )
        ).with(new Hrefs()).with("expression", expression)
            .transform(new XMLDocument("<input/>")).xpath("string(/body)").get(0);
    }

    private static void compile(final Path source) {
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
            new MapOf<String, String>(new MapEntry<>(String.format("%s.eo", name), program))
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

    private static String planted(final String name, final String text) throws IOException {
        final String xmir;
        if (name.endsWith(".xmir")) {
            xmir = text;
        } else {
            xmir = new FixtureSyntax(text).parsed().toString();
        }
        return xmir;
    }

    /**
     * One YAML file with an example for {@link Rendering}.
     *
     * <p>The file has EO sources, one entry, its protocol and either the
     * whole Java atom or an exact {@code fragment} of its source.
     * The tables of {@code eo:infer} are what the engine writes
     * for the sources, unless the keys {@code facts} and {@code answers}
     * hold them, see {@link Tables}. So the sources hold what the engine
     * needs to tell what the body gives, the atoms it calls and a caller
     * that hands its voids their data, besides the object of the entry.
     * When the file names no Java file, the entry must be a taint, and no
     * atom may be written.</p>
     *
     * @since 0.64.0
     */
    private static final class Pack {

        /**
         * The content of the YAML file.
         */
        private final Xtory story;

        /**
         * The temporary directory of the test.
         */
        private final Path temp;

        /**
         * Ctor.
         *
         * @param pack The content of the YAML file
         * @param home The temporary directory of the test
         */
        Pack(final Xtory pack, final Path home) {
            this.story = pack;
            this.temp = home;
        }

        /**
         * Every check of the YAML file that failed after the rendering.
         *
         * @return The checks that failed, or an empty list when all of them passed
         * @throws IOException If a file cannot be read or written
         */
        Collection<String> unmet() throws IOException {
            final Collection<String> failed = new ArrayList<>(0);
            for (final Object key : this.story.map().keySet()) {
                if (!Arrays.asList(
                    "locator", "number", "eo", "voids", "stubs", "facts", "answers",
                    "protocol", "file", "java", "fragment", "numeric"
                ).contains(key)) {
                    failed.add(String.format("unknown key: %s", key));
                }
            }
            final Path atoms = this.rendered();
            final String listed = Files.readString(
                this.temp.resolve("rendered.tsv"), StandardCharsets.UTF_8
            );
            String suffix = "";
            if (this.story.map().containsKey("numeric")) {
                suffix = "\tnumeric";
            }
            final String row = String.format(
                "%s\t%s%s%n", this.story.map().get("number"), this.story.map().get("locator"),
                suffix
            );
            if (this.story.map().containsKey("file")) {
                failed.addAll(this.missing(atoms));
                if (!listed.equals(row)) {
                    failed.add(String.format("rendered.tsv: %s, while %s", row, listed));
                }
            } else if (!this.files(atoms).isEmpty() || !listed.isEmpty()) {
                failed.add(String.format("no file, while %s and %s", this.files(atoms), listed));
            }
            return failed;
        }

        private Collection<String> missing(final Path atoms) throws IOException {
            final Collection<String> failed = new ArrayList<>(0);
            final Path file = atoms.resolve(this.story.map().get("file").toString());
            if (Files.exists(file)) {
                final String java = Files.readString(file, StandardCharsets.UTF_8);
                final boolean matches;
                if (this.story.map().containsKey("fragment")) {
                    matches = java.contains(this.story.map().get("fragment").toString());
                } else {
                    matches = java.equals(this.story.map().get("java"));
                }
                if (!matches) {
                    failed.add(String.format("java differs, the rendering wrote:%n%s", java));
                }
            } else {
                failed.add(String.format("file: %s, only %s", file, this.files(atoms)));
            }
            return failed;
        }

        private Path rendered() throws IOException {
            final String locator = this.story.map().get("locator").toString();
            final Path home = Files.createDirectories(this.temp);
            Files.write(
                home.resolve("entries.tsv"),
                String.format("%s\t%s%n", this.story.map().get("number"), locator)
                    .getBytes(StandardCharsets.UTF_8)
            );
            for (final String table : new ListOf<>("voids", "stubs")) {
                Files.write(
                    home.resolve(String.format("%s.tsv", table)),
                    this.demands(table).stream()
                        .map(row -> String.format("%s%n", row))
                        .collect(Collectors.joining())
                        .getBytes(StandardCharsets.UTF_8)
                );
            }
            final Path sources = Files.createDirectories(
                this.temp.resolve("1-planting")
            );
            for (final Map.Entry<?, ?> source
                : ((Map<?, ?>) this.story.map().get("eo")).entrySet()) {
                Files.write(
                    sources.resolve(source.getKey().toString().replace(".eo", ".xmir")),
                    RenderingTest.planted(
                        source.getKey().toString(), source.getValue().toString()
                    ).getBytes(StandardCharsets.UTF_8)
                );
            }
            final Path protocol = this.temp.resolve("5-protocols")
                .resolve(new Locator(locator).protocol());
            Files.createDirectories(protocol.getParent());
            Files.write(
                protocol,
                this.story.map().get("protocol").toString().getBytes(StandardCharsets.UTF_8)
            );
            new Rendering(new Tables(this.temp, this.story.map()).value()).exec(this.temp);
            return this.temp.resolve("6-atoms");
        }

        private List<Path> files(final Path atoms) throws IOException {
            final List<Path> files;
            if (Files.exists(atoms)) {
                try (Stream<Path> all = Files.walk(atoms)) {
                    files = all.filter(Files::isRegularFile)
                        .map(atoms::relativize)
                        .collect(Collectors.toList());
                }
            } else {
                files = new ListOf<>();
            }
            return files;
        }

        private List<?> demands(final String key) {
            return (List<?>) this.story.map().getOrDefault(key, new ListOf<>());
        }
    }
}
