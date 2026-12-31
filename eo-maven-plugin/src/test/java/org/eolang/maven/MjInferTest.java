/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.matchers.XhtmlMatchers;
import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Stream;
import org.eolang.parser.EoSyntax;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test cases for {@link MjInfer}.
 *
 * @since 0.67.0
 */
@ExtendWith(MktmpResolver.class)
final class MjInferTest {

    @Test
    void writesTableOfWholeProgram(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "[] > app",
                "  [] > t",
                "    [] > next",
                ""
            )
        );
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the facts must say what the innermost formation has, but they dont",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("facts.xml")
            ),
            XhtmlMatchers.hasXPath("/facts/objects/type[@id='Φ.app.t']/attr[@name='next']")
        );
    }

    @Test
    void writesAnswersBesideFacts(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "[] > app",
                "  [] > t",
                "    [] > next",
                ""
            )
        );
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the answers must name what each place is, but they dont",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("answers.xml")
            ),
            XhtmlMatchers.hasXPath("/answers/o[@loc='Φ.app.t']/is[@loc='Φ.app.t']")
        );
    }

    @Test
    void readsOnlyTheXmirOfARegisteredSource(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.join(System.lineSeparator(), "[] > app", "")
        );
        maven.execute(MjParse.class);
        Files.writeString(
            maven.targetPath().resolve(maven.dirName("parse")).resolve("bee.xmir"),
            new EoSyntax(
                String.join(System.lineSeparator(), "[] > bee", "")
            ).parsed().toString()
        );
        maven.execute(MjInfer.class);
        MatcherAssert.assertThat(
            "an XMIR that no tojo names must stay out of the facts, but it didnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("facts.xml")
            ).nodes("/facts/objects/type[@id='Φ.bee']"),
            Matchers.empty()
        );
    }

    @Test
    void writesFactsForModuleWithoutSources(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the facts must be written for a module with no sources, but they werent",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("facts.xml")
            ),
            XhtmlMatchers.hasXPath("/facts/calls[not(*)]")
        );
    }

    @Test
    void takesCanonOfRuntimeWhenUnset(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(String.join(System.lineSeparator(), "[] > app", "  number 5 > five", ""))
            .withProgram("[@] > bytes", "bytes")
            .withProgram("[@] > number", "number")
            .withProgram("[@] > string", "string");
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "a number must hold bytes and nothing else, as in the canon of eo-runtime, but it didnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("answers.xml")
            ),
            XhtmlMatchers.hasXPath(
                "/answers/o[@loc='Φ.number.φ' and count(*)=2]/is[@loc='Φ.bytes']"
            )
        );
    }

    @Test
    void takesCanonOfRuntimeWhenEmpty(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(String.join(System.lineSeparator(), "[] > app", "  number 5 > five", ""))
            .withProgram("[@] > bytes", "bytes")
            .withProgram("[@] > number", "number")
            .withProgram("[@] > string", "string")
            .with("canon", List.of())
            .with("roots", List.of())
            .with("scalars", List.of());
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "empty lists, which Maven gives when nothing is set, must mean the canon of eo-runtime, but they didnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("answers.xml")
            ),
            XhtmlMatchers.hasXPath(
                "/answers/o[@loc='Φ.number.φ' and count(*)=2]/is[@loc='Φ.bytes']"
            )
        );
    }

    @Test
    void keepsPreparedXmirOfProgram(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "[x] > box",
                "  x.lid.hinge > @",
                ""
            )
        );
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the prepared XMIR must have one object per name of a chain, but it doesnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("pre-inference"))
                    .resolve("foo")
                    .resolve("x")
                    .resolve("main.xmir")
            ),
            XhtmlMatchers.hasXPath(
                "//o[@base='.hinge']/o[@base='.lid']/o[@base='.v🌵x']/o[@base='ξ']"
            )
        );
    }

    @Test
    void givesKindsThatShareNoObjectObjectOfTheirOwn(@Mktmp final Path temp)
        throws IOException {
        final FakeMaven maven = MjInferTest.lonely(temp);
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the void must be seen as the object made up for its kinds, but it isnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("answers.xml")
            ),
            XhtmlMatchers.hasXPath("/answers/o[@loc='Φ.app.keep.v🌵x']/least[@loc='Φ.a🌵inf-1']")
        );
    }

    @Test
    void writesObjectMadeUpForKindsBesideAnswers(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = MjInferTest.lonely(temp);
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the object made up for the kinds must lie in the directory of the tables, but it doesnt",
            new XMLDocument(
                maven.targetPath()
                    .resolve(maven.dirName("inference"))
                    .resolve("decorated")
                    .resolve("a🌵inf-1.xmir")
            ),
            XhtmlMatchers.hasXPath("/object/o[@name='a🌵inf-1']/o[@name='run' and @base='⊥']")
        );
    }

    @Test
    void leavesXmirOfProgramAsItWas(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = MjInferTest.lonely(temp);
        maven.execute(MjParse.class).execute(MjInfer.class);
        MatcherAssert.assertThat(
            "the XMIR later goals compile must not decorate the made-up object, but it does",
            new XMLDocument(maven.foreignTojos().find("app").xmir())
                .nodes("//o[@base='Φ.a🌵inf-1']"),
            Matchers.empty()
        );
    }

    @Test
    void restoresOutputsWithoutInferringAgain(@Mktmp final Path temp) throws IOException {
        MjInferTest.tampered(temp);
        MatcherAssert.assertThat(
            "unchanged program was inferred again",
            MjInferTest.facts(temp, "second", false, "[] > app"),
            XhtmlMatchers.hasXPath("/cached")
        );
    }

    @Test
    void infersChangedProgramAgain(@Mktmp final Path temp) throws IOException {
        MjInferTest.tampered(temp);
        MatcherAssert.assertThat(
            "changed program got old facts",
            MjInferTest.facts(temp, "second", false, "[] > app", "  [] > t"),
            XhtmlMatchers.hasXPath("/facts/objects/type[@id='Φ.app.t']")
        );
    }

    @Test
    void infersAgainWhenCacheIsBypassed(@Mktmp final Path temp) throws IOException {
        MjInferTest.tampered(temp);
        MatcherAssert.assertThat(
            "bypassed cache was read",
            MjInferTest.facts(temp, "second", true, "[] > app"),
            XhtmlMatchers.hasXPath("/facts")
        );
    }

    private static FakeMaven lonely(final Path temp) throws IOException {
        return new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "[] > app",
                "  [] > ant",
                "    [] > run",
                "  [] > bee",
                "    [] > run",
                "  [x] > keep",
                "    x.run > @",
                "  keep ant > a",
                "  keep bee > b",
                ""
            ),
            "app",
            "app.eo"
        );
    }

    private static void tampered(final Path temp) throws IOException {
        MjInferTest.facts(temp, "first", false, "[] > app");
        try (Stream<Path> files = Files.walk(temp.resolve("cache").resolve("inferred"))) {
            Files.writeString(
                files.filter(file -> file.endsWith("facts.xml")).findFirst().get(),
                "<cached/>"
            );
        }
    }

    private static XMLDocument facts(
        final Path temp, final String home, final boolean bypass, final String... program
    ) throws IOException {
        final FakeMaven maven = new FakeMaven(temp.resolve(home))
            .withProgram(program)
            .with("cache", temp.resolve("cache").toFile())
            .with("uncached", bypass);
        maven.execute(MjParse.class).execute(MjInfer.class);
        return new XMLDocument(
            maven.targetPath().resolve(maven.dirName("inference")).resolve("facts.xml")
        );
    }
}
