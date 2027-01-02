/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import com.yegor256.xsline.TrClasspath;
import com.yegor256.xsline.TrDefault;
import com.yegor256.xsline.Xsline;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.io.InputOf;
import org.cactoos.io.ResourceOf;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.jucs.ClasspathSource;
import org.eolang.parser.EoSyntax;
import org.eolang.xax.XtSticky;
import org.eolang.xax.XtYaml;
import org.eolang.xax.Xtory;
import org.eolang.xax.XtoryMatcher;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link MjTranspile}.
 *
 * @since 0.1
 */
@ExtendWith(MktmpResolver.class)
@ExtendWith(RandomProgramResolver.class)
final class MjTranspileTest {

    @ParameterizedTest
    @ClasspathSource(value = "org/eolang/maven/transpile-packs/", glob = "**.yaml")
    void checksTranspilePacks(final String yaml) {
        final Xtory story = new XtSticky(
            new XtYaml(
                yaml,
                eo -> new EoSyntax(
                    new InputOf(String.format("%s%n", eo))
                ).parsed(),
                new TrDefault<>()
            )
        );
        Assumptions.assumeTrue(story.map().get("skip") == null);
        MatcherAssert.assertThat(
            "passed without exceptions",
            story,
            new XtoryMatcher()
        );
    }

    @Test
    void givesDistinctClassNamesToLongNamesDifferingBeyondTheLimit() throws IOException {
        final String head = String.join("", Collections.nCopies(249, "a"));
        MatcherAssert.assertThat(
            "two names that differ only past the length limit must not share a Java class name",
            this.javaName(String.format("%sAaaaazaaaaaaaaaaaaaaa", head)),
            Matchers.not(
                Matchers.equalTo(
                    this.javaName(String.format("%staaaaHaaaaaaaaaaaaaaa", head))
                )
            )
        );
    }

    @Test
    void transpilesSimpleProgram(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "+architect yegor256@gmail.com",
                    "+package examples",
                    "",
                    "[] > x"
                )
                ).with("tracking", true)
                .execute(MjParse.class)
                .execute(MjTranspile.class),
            "We should be able to transpile a simple EO program without exceptions when tracking transformation steps"
        );
    }

    @Test
    void tracksStepsOfASourceTheCacheAlreadyHolds(@Mktmp final Path temp) throws IOException {
        final Path cache = temp.resolve("cache");
        final String src = MjTranspileTest.pair();
        new FakeMaven(temp.resolve("first"))
            .withProgram(src)
            .with("cache", cache.toFile())
            .with("tracking", true)
            .execute(MjParse.class)
            .execute(MjTranspile.class);
        final FakeMaven maven = new FakeMaven(temp.resolve("second"))
            .withProgram(src)
            .with("cache", cache.toFile())
            .with("tracking", true);
        MatcherAssert.assertThat(
            "a second build with the same flag and source must write the steps again, but the cache took them away",
            maven
                .execute(MjParse.class)
                .execute(MjTranspile.class)
                .result(),
            Matchers.hasKey(
                String.format(
                    "target/%s/examples/x/00-name-classes.xml", maven.dirName("pre-transpile")
                )
            )
        );
    }

    @Test
    void tracksStepsOfProgramWithTwoObjects(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(MjTranspileTest.pair())
            .with("tracking", true);
        MatcherAssert.assertThat(
            "the first tracked step of a program holding two objects did not leave its XMIR in the pre-transpile directory",
            maven
                .execute(MjParse.class)
                .execute(MjTranspile.class)
                .result(),
            Matchers.hasKey(
                String.format(
                    "target/%s/examples/x/00-name-classes.xml", maven.dirName("pre-transpile")
                )
            )
        );
    }

    @Test
    void transpilesSecondObjectOfProgramWhileTrackingSteps(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "the second object of a tracked program did not reach the generated Java",
            new FakeMaven(temp).withProgram(MjTranspileTest.pair())
                .with("tracking", true)
                .execute(MjParse.class)
                .execute(MjTranspile.class)
                .result(),
            Matchers.hasKey("target/generated/org/eolang/EOexamples$EOy.java")
        );
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "org.example.Ph Inspected", "42Nope"})
    void rejectsPhiDefaultClassThatIsNotAJavaName(final String name, @Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "a phiDefaultClass that is not a Java class name must be refused by naming the option, instead of emitting an extends clause that cannot compile",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjTranspileTest.program())
                            .with("superclass", name)
                            .execute(new PpTranspile()),
                        "a phiDefaultClass that is not a Java class name must not reach the generated Java"
                    )
                )
            ).asString(),
            Matchers.containsString("eo.transpile.superclass")
        );
    }

    @Test
    void writesNoTimeoutWhenDeadlineIsZero(@Mktmp final Path temp)
        throws Exception {
        MatcherAssert.assertThat(
            "a zero eo.transpile.deadline must take the deadline away from a generated test, while keeping its budget, since JUnit refuses a timeout of zero",
            new TextOf(
                new FakeMaven(temp)
                    .withProgram(MjTranspileTest.truthy())
                    .with("deadline", 0L)
                    .execute(new PpTranspile())
                    .result()
                    .get("target/generated-test-sources/org/eolang/TestEOfoo_EOx_EOmain.java")
            ).asString(),
            Matchers.allOf(
                Matchers.containsString("@Budget(\"1G\")"),
                Matchers.not(Matchers.containsString("@Timeout("))
            )
        );
    }

    @Test
    void rejectsNegativeDeadline(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "a negative eo.transpile.deadline must be refused by naming the option, instead of emitting a timeout that JUnit refuses",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjTranspileTest.truthy())
                            .with("deadline", -1L)
                            .execute(new PpTranspile()),
                        "a negative eo.transpile.deadline must not reach the generated tests"
                    )
                )
            ).asString(),
            Matchers.containsString("eo.transpile.deadline")
        );
    }

    @Test
    void throwsDetailedError(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "TranspileMojo should throw an exception with detailed message on invalid EO code",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram("# Absent.")
                            .execute(MjParse.class)
                            .execute(MjTranspile.class),
                        "TranspileMojo should throw an exception on invalid EO code"
                    )
                )
            ).asString(),
            Matchers.allOf(
                Matchers.containsString(
                    "XMIR should have either '/object/o/@name' or '/object/class/@name' attribute"
                ),
                Matchers.containsString("main.xmir' encountered some problems, broken syntax?")
            )
        );
    }

    @Test
    void namesTheAtomOfAPackageMemberAfterItsPackageObject(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "the class of an atom in a package must be named after the whole path to it, since the body written by hand has the same name (#8295)",
            MjTranspileTest.withMember(temp)
                .execute(MjParse.class)
                .execute(MjTranspile.class)
                .result(),
            Matchers.hasKey("target/generated/org/eolang/EOfoo$EObar$EObaz.java")
        );
    }

    @Test
    void compilesAPackageMemberAsAPartOfItsObject(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = MjTranspileTest.withMember(temp);
        MatcherAssert.assertThat(
            "a member of a package this build compiles an object for must not be compiled apart, even when the merge goal was never named",
            maven.execute(MjParse.class).execute(MjTranspile.class).result(),
            Matchers.not(
                Matchers.hasKey(
                    String.format("target/%s/foo/bar.xmir", maven.dirName("transpile"))
                )
            )
        );
    }

    @Test
    void recompilesIfModified(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Map<String, Path> res = maven
            .withProgram(MjTranspileTest.program())
            .execute(new PpTranspile())
            .result();
        final Path java = res.get(MjTranspileTest.compiled());
        final long before = java.toFile().lastModified();
        Assumptions.assumeTrue(
            res.get("foo/x/main.eo").toFile().setLastModified(before + 1L),
            "The filesystem refused to touch the source, cannot tell modified from intact"
        );
        maven.execute(new PpTranspile());
        MatcherAssert.assertThat(
            "The Java file should be recompiled",
            java.toFile().lastModified(),
            Matchers.greaterThan(before)
        );
    }

    @Test
    void recompilesIfExpired(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Map<String, Path> res = maven
            .withProgram(MjTranspileTest.program())
            .execute(new PpTranspile())
            .result();
        final Path java = res.get(MjTranspileTest.compiled());
        Assumptions.assumeTrue(
            java.toFile().setLastModified(0L)
                && maven.targetPath()
                    .resolve(String.format("%s/foo/x/main.xmir", maven.dirName("transpile")))
                    .toFile()
                    .setLastModified(0L),
            "The filesystem refused to expire the transpiled files, cannot tell expired from fresh"
        );
        maven.execute(MjTranspile.class);
        MatcherAssert.assertThat(
            "The Java file should be recompiled once it and its XMIR expired",
            java.toFile().lastModified(),
            Matchers.greaterThan(0L)
        );
    }

    @Test
    void doesNotRetranspileIfNotModified(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Path java = maven
            .withProgram(MjTranspileTest.program())
            .allTojosWithHash(CommitHash.FAKE)
            .execute(new PpTranspile())
            .result()
            .get(MjTranspileTest.compiled());
        Assumptions.assumeTrue(
            java.toFile().setLastModified(0L),
            "The filesystem refused to expire the generated file, cannot tell reused from regenerated"
        );
        maven.execute(MjTranspile.class);
        MatcherAssert.assertThat(
            "The .java file must not be regenerated after repeat transpilation",
            java.toFile().lastModified(),
            Matchers.is(0L)
        );
    }

    @Test
    void transpilesSimpleEoProgram(@Mktmp final Path temp) throws Exception {
        MatcherAssert.assertThat(
            String.format(
                "Transpiled %s must contain the class of main, but it didnt", MjTranspileTest.compiled()
            ),
            new TextOf(
                new FakeMaven(temp)
                    .withProgram(MjTranspileTest.program())
                    .execute(new PpTranspile())
                    .result()
                    .get(MjTranspileTest.compiled())
            ).asString(),
            Matchers.containsString("class EOfoo$EOx$EOmain ")
        );
    }

    @Test
    void transpilesSeveralEoProgramsInParallel(@Mktmp final Path temp) throws Exception {
        final int total = 30;
        final FakeMaven maven = new FakeMaven(temp);
        for (int prog = 1; prog < total; ++prog) {
            final String main = String.format("main%s", FakeMaven.suffix(prog));
            maven.withProgram(
                MjTranspileTest.program().replace("main", main),
                String.format("foo.x.%s", main),
                String.format("foo/x/%s.eo", main)
            );
        }
        final List<Path> files;
        try (
            Stream<Path> list = Files.list(
                maven
                    .execute(new PpTranspile())
                    .generatedPath()
                    .resolve("org/eolang")
            )
        ) {
            files = list
                .filter(file -> MjTranspileTest.filename(file).startsWith("EOfoo$EOx$"))
                .collect(Collectors.toList());
        }
        MatcherAssert.assertThat(
            String.format(
                "Every one of %s must be transpiled into an intact Java source, but a concurrent transpilation race truncated or garbled some of them",
                files
            ),
            files.stream().filter(MjTranspileTest::intact).collect(Collectors.toList()),
            Matchers.hasSize(total - 1)
        );
    }

    @Test
    void transpilesSourcesForDifferentScopesWithoutIntersections(
        @Mktmp final Path temp
    ) throws IOException {
        final Path target = temp.resolve("target");
        final Path sources = target.resolve("generated-sources");
        final Path tests = target.resolve("generated-test-sources");
        final FakeMaven maven = new FakeMaven(temp);
        maven
            .with("generated", sources.toFile())
            .with("target", target.resolve("eo-sources").toFile())
            .withHelloWorld()
            .execute(new PpTranspile());
        maven
            .with("scope", "test")
            .with("generated", tests.toFile())
            .with("target", target.resolve("eo-test-sources").toFile()).withProgram(
                MjTranspileTest.program().replace("main", "main-1")
            )
            .execute(new PpTranspile());
        final Set<String> intersection = MjTranspileTest.classes(tests);
        intersection.retainAll(MjTranspileTest.classes(sources));
        MatcherAssert.assertThat(
            String.format(
                "The main and test scopes should share nothing but Q and the directories, but they didnt, out of %d transpiled program(s)",
                maven.foreign().size()
            ),
            intersection,
            Matchers.containsInAnyOrder("Q.java", "EOfoo.java", "EOfoo$EOx.java")
        );
    }

    private static String truthy() {
        return String.join(
            System.lineSeparator(),
            "+architect yegor256@gmail.com",
            "+package foo.x",
            "",
            "[] > main",
            "",
            "  ++> can-dispatch-on-a-number",
            "    42.plus 1 > @"
        );
    }

    private static String pair() {
        return String.join(
            System.lineSeparator(),
            "+architect yegor256@gmail.com",
            "+package examples",
            "",
            "# First.",
            "[] > x",
            "",
            "# Second.",
            "[] > y"
        );
    }

    private static String program() {
        return new UncheckedText(
            new TextOf(new ResourceOf("org/eolang/maven/mess.eo"))
        ).asString();
    }

    private static String compiled() {
        return "target/generated/org/eolang/EOfoo$EOx$EOmain.java";
    }

    private static Set<String> classes(final Path root) throws IOException {
        try (Stream<Path> walk = Files.walk(root)) {
            return walk.filter(MjTranspileTest::isJava)
                .map(MjTranspileTest::filename)
                .collect(Collectors.toSet());
        }
    }

    private static boolean isJava(final Path path) {
        return Files.isRegularFile(path) && path.toString().endsWith(".java");
    }

    private static String filename(final Path path) {
        return path.getFileName().toString();
    }

    private static boolean intact(final Path file) {
        final String java = new UncheckedText(new TextOf(file)).asString();
        return MjTranspileTest.balanced(java, '{', '}')
            && MjTranspileTest.balanced(java, '(', ')')
            && java.contains("class EOfoo$EOx$EOmain");
    }

    private static boolean balanced(final String text, final char open, final char close) {
        int depth = 0;
        boolean valid = true;
        for (int idx = 0; idx < text.length(); ++idx) {
            final char chr = text.charAt(idx);
            if (chr == open) {
                depth = depth + 1;
            } else if (chr == close) {
                depth = depth - 1;
            }
            if (depth < 0) {
                valid = false;
                break;
            }
        }
        return valid && depth == 0;
    }

    private String javaName(final String name) throws IOException {
        return new Xsline(
            new TrClasspath<>(Transpilation.XSLS).back()
        ).pass(
            new EoSyntax(String.format("[] > %s%n  42 > @%n", name)).parsed()
        ).xpath("//@java-name").get(0);
    }

    private static FakeMaven withMember(final Path temp) throws IOException {
        return new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "[] > foo",
                "  42 > @"
            ),
            "foo",
            "foo.eo"
        ).withProgram(
            String.join(
                System.lineSeparator(),
                "+package foo",
                "+rt jvm org.eolang:eo-runtime:0.0.0",
                "",
                "[] > bar",
                "  [] > baz /bytes",
                "    ? > x"
            ),
            "foo.bar",
            "foo/bar.eo"
        );
    }
}
