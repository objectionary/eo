/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import com.yegor256.xsline.TrClasspath;
import com.yegor256.xsline.Xsline;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.io.ResourceOf;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.parser.EoSyntax;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Transpilation}.
 *
 * @since 0.74
 */
@ExtendWith(MktmpResolver.class)
final class TranspilationTest {

    @Test
    void tellsTrackedStepsApartInTheCacheKey() {
        MatcherAssert.assertThat(
            "a build that writes the XMIRs of the train must not take the result of one that didnt",
            this.transpilation(new Tracking(true, false)).version(),
            Matchers.not(
                Matchers.equalTo(this.transpilation(new Tracking(false, false)).version())
            )
        );
    }

    @Test
    void tellsXmirJavadocApartInTheCacheKey() {
        MatcherAssert.assertThat(
            "a build that puts the XMIR into the Javadoc must not take the result of one that didnt",
            this.transpilation(new Tracking(false, false, true)).version(),
            Matchers.not(
                Matchers.equalTo(this.transpilation(new Tracking(false, false)).version())
            )
        );
    }

    @Test
    void writesNoXmirIntoJavadocByDefault(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a class must not open with the XMIR of its object unless eo.transpile.xmir asks for it",
            TranspilationTest.java(
                this.transpilation(new Tracking(false, false), temp), "[] > app", "  42 > @"
            ),
            Matchers.not(Matchers.containsString(" * <o "))
        );
    }

    @Test
    void writesXmirIntoJavadocWhenAsked(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a class must open with the XMIR of its object when eo.transpile.xmir asks for it",
            TranspilationTest.java(
                this.transpilation(new Tracking(false, false, true), temp), "[] > app", "  42 > @"
            ),
            Matchers.containsString(" * <o ")
        );
    }

    @Test
    void doublesBackslashOfNameInXmirJavadoc(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a backslash in the XMIR Javadoc must be doubled, or javac reads x\\u as a unicode escape (#9347)",
            TranspilationTest.java(
                this.transpilation(new Tracking(false, false, true), temp),
                "[] > app", "  \"a\" > x\\u", "  x\\u > @"
            ),
            Matchers.containsString("name=\"x\\\\u\"")
        );
    }

    @Test
    void tellsInferenceTablesApartInTheCacheKey(@Mktmp final Path temp) throws IOException {
        final Path tables = Files.createDirectories(temp.resolve("tables"));
        Files.writeString(
            tables.resolve("answers.xml"),
            "<answers><o loc='Q.f' copies='1'><is loc='Q.f'/></o></answers>"
        );
        MatcherAssert.assertThat(
            "a build that read the rows of this object must not take one that had none",
            this.transpilation(tables).version(Collections.singletonList("Q.f")),
            Matchers.not(
                Matchers.equalTo(
                    this.transpilation(temp.resolve("absent"))
                        .version(Collections.singletonList("Q.f"))
                )
            )
        );
    }

    @Test
    void tellsDeadlinesApartInTheCacheKey() {
        MatcherAssert.assertThat(
            "a build whose tests run under one deadline took the result of one whose tests run under another",
            this.transpilation(3L, "1G").version(),
            Matchers.not(Matchers.equalTo(this.transpilation(11L, "1G").version()))
        );
    }

    @Test
    void tellsMemoryBudgetsApartInTheCacheKey() {
        MatcherAssert.assertThat(
            "a build whose tests run under one memory budget took the result of one whose tests run under another",
            this.transpilation(1L, "257M").version(),
            Matchers.not(Matchers.equalTo(this.transpilation(1L, "3G").version()))
        );
    }

    @Test
    void passesGivenDeadlineToGeneratedTimeout(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "The given deadline didnt reach the timeout of a generated test",
            TranspilationTest.tested(this.transpilation(13L, "1G", temp)),
            Matchers.containsString("@Timeout(value = 13, unit = TimeUnit.SECONDS)")
        );
    }

    @Test
    void passesGivenMemoryToGeneratedBudget(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "The given memory budget didnt reach the budget of a generated test",
            TranspilationTest.tested(this.transpilation(1L, "389M", temp)),
            Matchers.containsString("@Budget(\"389M\")")
        );
    }

    @Test
    void passesDeadlineToTestsOfNewRuntime(@Mktmp final Path temp) throws IOException {
        TranspilationTest.junit(this.transpilation(7L, "1G", temp, true));
        MatcherAssert.assertThat(
            "The deadline of this build didnt reach its tests, they have the one of another build",
            TranspilationTest.junit(this.transpilation(17L, "1G", temp, true)),
            Matchers.containsString("@Timeout(value = 17, unit = TimeUnit.SECONDS)")
        );
    }

    @Test
    void passesMemoryToTestsOfNewRuntime(@Mktmp final Path temp) throws IOException {
        TranspilationTest.junit(this.transpilation(1L, "211M", temp, true));
        MatcherAssert.assertThat(
            "The memory of this build didnt reach its tests, they have the one of another build",
            TranspilationTest.junit(this.transpilation(1L, "307M", temp, true)),
            Matchers.containsString("@Budget(\"307M\")")
        );
    }

    @Test
    void givesAnyTimeToTestsOfNewRuntime(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "Zero seconds mean no deadline, but the tests have one",
            TranspilationTest.junit(this.transpilation(0L, "1G", temp, true)),
            Matchers.allOf(
                Matchers.containsString("@Test"),
                Matchers.not(Matchers.containsString("@Timeout("))
            )
        );
    }

    @Test
    void tellsLimitsOfTestsApartInTheCacheKeyOfNewRuntime(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "builds whose tests have different limits took Java from each other",
            Stream.of(
                this.transpilation(5L, "1G", temp, true),
                this.transpilation(6L, "1G", temp, true),
                this.transpilation(5L, "2G", temp, true)
            ).map(Transpilation::version).collect(Collectors.toSet()),
            Matchers.iterableWithSize(3)
        );
    }

    @Test
    void refusesTwoTestsWithOneNameInJava() {
        MatcherAssert.assertThat(
            "Java cannot have two methods with one name, but nobody says which tests they are",
            Assertions.assertThrows(
                IllegalArgumentException.class,
                () -> TranspilationTest.classes(
                    "true()",
                    "[] > house", "  5 > width", "",
                    "  ++> can-hold", "    true > @", "",
                    "  --> can-hold", "    T > @"
                ),
                "The object has two tests with one name in Java, and nobody refused it"
            ),
            Matchers.hasToString(
                Matchers.containsString(
                    "The object \"house\" has 2 tests that are \"can_hold\" in Java"
                )
            )
        );
    }

    @Test
    void foldsInImportedXslLibrariesIntoVersion() {
        MatcherAssert.assertThat(
            "the cache-key version must differ from a fingerprint of the top-level XSLS alone, proving the xsl:import-ed libraries are actually folded in",
            this.transpilation(new Tracking(false, false)).version(),
            Matchers.not(
                Matchers.startsWith(new Fingerprint(Transpilation.XSLS).get())
            )
        );
    }

    @Test
    void tellsListsOfSheetsApartInTheCacheKey() {
        MatcherAssert.assertThat(
            "a build for the new runtime must not take the Java made for the old one",
            this.transpilation(true).version(),
            Matchers.not(Matchers.equalTo(this.transpilation(false).version()))
        );
    }

    @Test
    void countsEveryImportedSheetInTheCacheKey() {
        MatcherAssert.assertThat(
            "the cache does not see changes in a sheet that another one imports or includes",
            Stream.of(
                Transpilation.XSLS, Transpilation.CLASS_PER_OBJECT, Transpilation.IMPORTS
            )
                .flatMap(Arrays::stream)
                .flatMap(TranspilationTest::imported)
                .collect(Collectors.toSet()),
            Matchers.everyItem(Matchers.is(Matchers.in(Transpilation.IMPORTS)))
        );
    }

    @Test
    void buildsSourceFunctionForParentlessMeasuresPath() {
        Assertions.assertDoesNotThrow(
            () -> new Transpilation(
                new Tracking(false, false),
                false,
                "PhDefault",
                1L,
                "1G",
                Paths.get("xsl-measures.csv"),
                Paths.get("target"),
                Paths.get("target/eo/6-inference")
            ).forSource("foo"),
            "forSource() must not throw when eo.measures is a bare relative path with no parent directory"
        );
    }

    @Test
    void givesClassOfItsOwnToEveryObject() throws IOException {
        MatcherAssert.assertThat(
            "the new train must not leave an object inside the class of its owner",
            TranspilationTest.classes(
                "starts-with(java, '/* ')",
                "[] > zoo", "  [^ food] > lion", "    food.size > @"
            ),
            Matchers.contains("org.eolang.EOzoo", "org.eolang.EOzoo$EOlion")
        );
    }

    @Test
    void keepsTextThatFitsIntoOneConstant() throws IOException {
        MatcherAssert.assertThat(
            "a text that javac accepts as one constant must not be cut",
            TranspilationTest.cut(
                "[] > poem", String.format("  \"%s\" > @", "z".repeat(65_534))
            ),
            Matchers.empty()
        );
    }

    @Test
    void cutsTextTooLongForOneConstant() throws IOException {
        MatcherAssert.assertThat(
            "a text that javac refuses as one constant must not stay whole",
            TranspilationTest.cut(
                "[] > novel", String.format("  \"%s\" > @", "z".repeat(65_535))
            ),
            Matchers.contains("org.eolang.EOnovel")
        );
    }

    @Test
    void countsSixBytesForCharacterThatIsTwoInJava() throws IOException {
        MatcherAssert.assertThat(
            "the size of a text in a class file must not be taken for its size in UTF-8",
            TranspilationTest.cut(
                "[] > desert", String.format("  \"%s\" > @", "🌵".repeat(10_923))
            ),
            Matchers.contains("org.eolang.EOdesert")
        );
    }

    @Test
    void leavesNoHalfOfCharacterAtTheEndOfPiece() throws IOException {
        MatcherAssert.assertThat(
            "a cut text must not have one half of a cactus in one piece and the other in the next",
            TranspilationTest.classes(
                "contains(java, '\\uD83C\"')",
                "[] > border", String.format("  \"x%s\" > @", "🌵".repeat(10_923))
            ),
            Matchers.empty()
        );
    }

    @Test
    void keepsBytesThatFitIntoOneMethod() throws IOException {
        MatcherAssert.assertThat(
            "bytes that fit into one method of Java must not be cut",
            TranspilationTest.cut("[] > icon", String.format("  %s > @", TranspilationTest.bytes(9000))),
            Matchers.empty()
        );
    }

    @Test
    void cutsBytesTooLongForOneMethod() throws IOException {
        MatcherAssert.assertThat(
            "bytes that leave no place in a method of Java must not stay in a list",
            TranspilationTest.cut("[] > photo", String.format("  %s > @", TranspilationTest.bytes(9001))),
            Matchers.contains("org.eolang.EOphoto")
        );
    }

    @Test
    void cutsBytesThatFitIntoOneMethodOnlyAlone() throws IOException {
        MatcherAssert.assertThat(
            "two arguments that are ready go to one method, so their bytes must not be counted apart",
            TranspilationTest.cut(
                "[] > album",
                "  pair > @",
                String.format("    %s", TranspilationTest.bytes(4500)),
                String.format("    %s", TranspilationTest.bytes(4501))
            ),
            Matchers.contains("org.eolang.EOalbum")
        );
    }

    @Test
    void keepsBytesOfDifferentMethods() throws IOException {
        MatcherAssert.assertThat(
            "two arguments that wait have a method each, so their bytes must not be counted together",
            TranspilationTest.cut(
                "[] > shelf",
                "  pair > @",
                String.format("    photo %s", TranspilationTest.bytes(4500)),
                String.format("    photo %s", TranspilationTest.bytes(4501))
            ),
            Matchers.empty()
        );
    }

    private static String bytes(final int size) {
        return String.join("-", Collections.nCopies(size, "A7"));
    }

    private static List<String> cut(final String... lines) throws IOException {
        return TranspilationTest.classes("contains(java, 'String.join(')", lines);
    }

    private static List<String> classes(final String condition, final String... lines)
        throws IOException {
        return new Xsline(
            new TrClasspath<>(Transpilation.CLASS_PER_OBJECT).back()
        ).pass(
            new EoSyntax(
                String.format("%s%n", String.join(System.lineSeparator(), lines))
            ).parsed()
        ).xpath(String.format("/object/class[%s]/@java-name", condition));
    }

    private static Stream<String> imported(final String sheet) {
        return new XMLDocument(
            new UncheckedText(new TextOf(new ResourceOf(sheet.substring(1)))).asString()
        ).xpath("/*/*[local-name()='import' or local-name()='include']/@href").stream();
    }

    private Transpilation transpilation(final boolean apart) {
        return new Transpilation(
            new Tracking(false, false),
            false,
            "PhDefault",
            1L,
            "1G",
            Paths.get("xsl-measures.csv"),
            Paths.get("target"),
            Paths.get("target/eo/6-inference"),
            apart
        );
    }

    private Transpilation transpilation(final Tracking tracking) {
        return new Transpilation(
            tracking,
            false,
            "PhDefault",
            1L,
            "1G",
            Paths.get("xsl-measures.csv"),
            Paths.get("target"),
            Paths.get("target/eo/6-inference")
        );
    }

    private Transpilation transpilation(final long deadline, final String memory) {
        return new Transpilation(
            new Tracking(false, false),
            false,
            "PhDefault",
            deadline,
            memory,
            Paths.get("xsl-measures.csv"),
            Paths.get("target"),
            Paths.get("target/eo/6-inference")
        );
    }

    private Transpilation transpilation(
        final long deadline, final String memory, final Path temp
    ) {
        return new Transpilation(
            new Tracking(false, false),
            false,
            "PhDefault",
            deadline,
            memory,
            temp.resolve("xsl-measures.csv"),
            temp.resolve("target"),
            temp.resolve("inference")
        );
    }

    private Transpilation transpilation(
        final long deadline, final String memory, final Path temp, final boolean apart
    ) {
        return new Transpilation(
            new Tracking(false, false),
            false,
            "PhDefault",
            deadline,
            memory,
            temp.resolve("xsl-measures.csv"),
            temp.resolve("target"),
            temp.resolve("inference"),
            apart
        );
    }

    private Transpilation transpilation(final Tracking tracking, final Path temp) {
        return new Transpilation(
            tracking,
            false,
            "PhDefault",
            1L,
            "1G",
            temp.resolve("xsl-measures.csv"),
            temp.resolve("target"),
            temp.resolve("inference")
        );
    }

    private static String java(final Transpilation train, final String... lines)
        throws IOException {
        return String.join(
            "",
            train.forSource("app").apply(
                new EoSyntax(
                    String.format("%s%n", String.join(System.lineSeparator(), lines))
                ).parsed()
            ).xpath("//class/java/text()")
        );
    }

    private static String junit(final Transpilation train) throws IOException {
        return String.join(
            "",
            train.forSource("bar").apply(
                new EoSyntax(
                    String.join(
                        System.lineSeparator(),
                        "[] > bar", "  5 > size", "", "  ++> can-work", "    true > @", ""
                    )
                ).parsed()
            ).xpath("//class[@java-name='org.eolang.TestEObar']/java/text()")
        );
    }

    private static String tested(final Transpilation train) throws IOException {
        return String.join(
            "",
            train.forSource("foo").apply(
                new EoSyntax(
                    String.join(
                        System.lineSeparator(),
                        "[] > foo", "  [] +> works", "    true > @", ""
                    )
                ).parsed()
            ).xpath("//tests/text()")
        );
    }

    private Transpilation transpilation(final Path tables) {
        return new Transpilation(
            new Tracking(false, false),
            false,
            "PhDefault",
            1L,
            "1G",
            Paths.get("xsl-measures.csv"),
            Paths.get("target"),
            tables
        );
    }
}
