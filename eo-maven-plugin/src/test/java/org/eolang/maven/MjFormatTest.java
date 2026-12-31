/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.parser.EoSyntax;
import org.eolang.printer.Xmir;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test cases for {@link MjFormat}.
 *
 * @since 0.57.0
 */
@ExtendWith(MktmpResolver.class)
final class MjFormatTest {

    @Test
    void passesWhenSourceIsCanonical(@Mktmp final Path temp) throws IOException {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp)
                .withProgram(MjFormatTest.canonical(new HelloWorld().asString()))
                .execute(MjFormat.class),
            "canonical source must pass the format check without failing the build"
        );
    }

    @Test
    void reusesTheCanonicalFormFromTheCache(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(MjFormatTest.canonical(new HelloWorld().asString()));
        maven.execute(MjFormat.class);
        final Path slot = MjFormatTest.slot(temp);
        final String text = new TextOf(slot).asString();
        Files.writeString(
            slot,
            String.format("%s // replaced by the test", text.substring(0, text.indexOf(' ')))
        );
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> maven.execute(MjFormat.class),
            "the poisoned form the cache serves must diverge from the source"
        );
        MatcherAssert.assertThat(
            "the second run must serve the cached form instead of computing it again",
            new TextOf(MjFormatTest.theCanonical(temp)).asString(),
            Matchers.containsString("replaced by the test")
        );
    }

    @Test
    void checksAnEditedSourceAgain(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(MjFormatTest.canonical(new HelloWorld().asString()));
        maven.execute(MjFormat.class);
        final String before = MjFormatTest.shaOf(MjFormatTest.slot(temp));
        Files.write(
            temp.resolve("foo/x/main.eo"),
            MjFormatTest.canonical(String.format("[x] > main%n  x > @"))
                .getBytes(StandardCharsets.UTF_8)
        );
        maven.execute(MjFormat.class);
        MatcherAssert.assertThat(
            "an edited source must be canonicalized again under its new bytes",
            MjFormatTest.shaOf(MjFormatTest.slot(temp)),
            Matchers.not(Matchers.equalTo(before))
        );
    }

    @Test
    void bypassComputesTheCanonicalFormAgain(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(MjFormatTest.canonical(new HelloWorld().asString()));
        maven.execute(MjFormat.class);
        final Path slot = MjFormatTest.slot(temp);
        final String text = new TextOf(slot).asString();
        Files.writeString(
            slot,
            String.format("%s // poisoned by the test", text.substring(0, text.indexOf(' ')))
        );
        maven.with("uncached", true).execute(MjFormat.class);
        MatcherAssert.assertThat(
            "the bypass must leave the cache out and compute the form again",
            new TextOf(MjFormatTest.theCanonical(temp)).asString(),
            Matchers.not(Matchers.containsString("poisoned by the test"))
        );
    }

    @Test
    void checksAgainWhenTheWeightsChange(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram(MjFormatTest.canonical(new HelloWorld().asString()));
        maven.execute(MjFormat.class);
        final Path slot = MjFormatTest.slot(temp);
        final String text = new TextOf(slot).asString();
        Files.writeString(
            slot,
            String.format("%s // replaced by the test", text.substring(0, text.indexOf(' ')))
        );
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> maven.with("step", 6).execute(MjFormat.class),
            "the source canonical under the old weights must not pass under the new ones"
        );
        MatcherAssert.assertThat(
            "another weight of the printer must miss the cache and compute the form again",
            new TextOf(MjFormatTest.theCanonical(temp)).asString(),
            Matchers.not(Matchers.containsString("replaced by the test"))
        );
    }

    @Test
    void failsOnInvalidUnicode(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram("[] > a");
        Files.write(
            temp.resolve("foo/x/main.eo"),
            String.join(
                System.lineSeparator(),
                "[] > a",
                String.format("  \"%c\" > x", 0xE9),
                ""
            ).getBytes(StandardCharsets.ISO_8859_1)
        );
        MatcherAssert.assertThat(
            "a source that is not UTF-8 must fail with its file and line, not be reformatted",
            String.join(
                System.lineSeparator(),
                new Causes(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> maven.execute(MjFormat.class)
                    )
                )
            ),
            Matchers.allOf(
                Matchers.containsString("main.eo"),
                Matchers.containsString(":2:"),
                Matchers.containsString("not valid UTF-8")
            )
        );
    }

    @Test
    void keepsCanonicalSourceUntouched(@Mktmp final Path temp) throws Exception {
        final String canonical = MjFormatTest.canonical(new HelloWorld().asString());
        MatcherAssert.assertThat(
            "the canonical source must be left exactly as it was",
            new TextOf(
                new FakeMaven(temp)
                    .withProgram(canonical)
                    .execute(MjFormat.class)
                    .result()
                    .get("foo/x/main.eo")
            ).asString(),
            Matchers.equalTo(canonical)
        );
    }

    @Test
    void failsWhenSourceDiverges(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a divergent source must fail the build in check mode",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp)
                    .withProgram(MjFormatTest.divergent(new HelloWorld().asString()))
                    .execute(MjFormat.class)
            ).getMessage(),
            Matchers.notNullValue()
        );
    }

    @Test
    void reformatsDivergentSourceWhenAutoFixIsOn(@Mktmp final Path temp) throws Exception {
        MatcherAssert.assertThat(
            "the divergent source must be rewritten into its canonical form",
            new TextOf(
                new FakeMaven(temp)
                    .with("autofix", true)
                    .withProgram(MjFormatTest.divergent(new HelloWorld().asString()))
                    .execute(MjFormat.class)
                    .result()
                    .get("foo/x/main.eo")
            ).asString(),
            Matchers.equalTo(MjFormatTest.canonical(new HelloWorld().asString()))
        );
    }

    @Test
    void reformatsEverySourceOfABatch(@Mktmp final Path temp) throws Exception {
        final int total = 24;
        final String canonical = MjFormatTest.canonical(new HelloWorld().asString());
        final String divergent = MjFormatTest.divergent(new HelloWorld().asString());
        final FakeMaven maven = new FakeMaven(temp).with("autofix", true);
        for (int idx = 0; idx < total; ++idx) {
            maven.withProgram(divergent);
        }
        final Map<String, Path> result = maven.execute(MjFormat.class).result();
        final Collection<String> formatted = new ArrayList<>(total);
        for (int idx = 0; idx < total; ++idx) {
            formatted.add(
                new TextOf(
                    result.get(String.format("foo/x/main%s.eo", FakeMaven.suffix(idx)))
                ).asString()
            );
        }
        MatcherAssert.assertThat(
            "every source of the batch must be rewritten into its canonical form",
            formatted,
            Matchers.everyItem(Matchers.equalTo(canonical))
        );
    }

    @Test
    void failsWhenSourceDoesNotParse(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must explain that the source does not fully parse",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjFormatTest.unparsable())
                            .execute(MjFormat.class),
                        "a source that fails to parse must not be silently formatted"
                    )
                )
            ).asString(),
            Matchers.containsString("does not fully parse")
        );
    }

    @Test
    void failsWhenErrorRecoveredWithPlaceholder(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must explain that the source does not fully parse",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjFormatTest.placeholder())
                            .execute(MjFormat.class),
                        "a source recovered with a placeholder node must not be silently formatted"
                    )
                )
            ).asString(),
            Matchers.containsString("does not fully parse")
        );
    }

    @Test
    void failsWhenErrorRecoveredByDroppingABinding(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must explain that the source does not fully parse",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjFormatTest.droppedBinding())
                            .execute(MjFormat.class),
                        "a source recovered by dropping a whole binding must not be silently formatted"
                    )
                )
            ).asString(),
            Matchers.containsString("does not fully parse")
        );
    }

    @Test
    void failsWhenNameOnlyLivesInAnEnclosingScope(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must explain that the source does not fully parse",
            new UncheckedText(
                new TextOf(
                    Assertions.assertThrows(
                        IllegalStateException.class,
                        () -> new FakeMaven(temp)
                            .withProgram(MjFormatTest.enclosing())
                            .execute(MjFormat.class),
                        "a name reachable only through the parent must not be silently formatted"
                    )
                )
            ).asString(),
            Matchers.containsString("does not fully parse")
        );
    }

    @Test
    void doesNotOverwriteEnclosingScopeReferenceWhenAutoFixIsOn(@Mktmp final Path temp) {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new FakeMaven(temp)
                .with("autofix", true)
                .withProgram(MjFormatTest.enclosing())
                .execute(MjFormat.class),
            "a name the printer would home into the root package must not be rewritten"
        );
    }

    @Test
    void doesNotOverwriteDroppedBindingRecoveryWhenAutoFixIsOn(@Mktmp final Path temp) {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new FakeMaven(temp)
                .with("autofix", true)
                .withProgram(MjFormatTest.droppedBinding())
                .execute(MjFormat.class),
            "a source the parser only recovered by dropping a binding must not be rewritten"
        );
    }

    @Test
    void doesNotOverwritePlaceholderRecoveryWhenAutoFixIsOn(@Mktmp final Path temp) {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new FakeMaven(temp)
                .with("autofix", true)
                .withProgram(MjFormatTest.placeholder())
                .execute(MjFormat.class),
            "a source the parser only recovered with a placeholder must not be rewritten"
        );
    }

    private static String canonical(final String program) throws IOException {
        return new Xmir(new EoSyntax(program).parsed()).toEO();
    }

    private static String unparsable() {
        return String.join(
            System.lineSeparator(),
            "+package foo.x",
            "",
            "[x] > main",
            "  (stdout \"Hello!\" x.print > @",
            ""
        );
    }

    private static String placeholder() {
        return String.join(
            System.lineSeparator(),
            "+package foo.x",
            "",
            "[] > foo",
            "  if. > @",
            "    if.",
            "    true",
            "    1",
            "    2",
            ""
        );
    }

    private static String enclosing() {
        return String.join(
            System.lineSeparator(),
            "+package foo.x",
            "",
            "[fallback] > outer",
            "  [rest] > inner",
            "    fallback > @",
            ""
        );
    }

    private static String divergent(final String program) throws IOException {
        return String.format("%s%n%n", MjFormatTest.canonical(program));
    }

    private static String droppedBinding() {
        return String.join(
            System.lineSeparator(),
            "+package foo.x",
            "",
            "[x] > foo",
            "  seq * > @",
            "    last",
            "    last.plus 1",
            "  x! > last",
            "",
            "[] > bar",
            "  42 > @",
            ""
        );
    }

    private static Path cache(final Path temp, final String step) {
        return temp.resolve("eo/cache/parsed").resolve(step);
    }

    private static Path slot(final Path temp) throws Exception {
        return MjFormatTest.theOnly(MjFormatTest.filesUnder(MjFormatTest.cache(temp, "canonical")));
    }

    private static Path theCanonical(final Path temp) throws Exception {
        return MjFormatTest.theOnly(
            MjFormatTest.filesUnder(temp.resolve("target")).stream()
                .filter(path -> path.toString().contains("canonical"))
                .collect(Collectors.toList())
        );
    }

    private static Collection<Path> filesUnder(final Path root) throws IOException {
        final Collection<Path> found = new ArrayList<>(0);
        if (Files.exists(root)) {
            try (Stream<Path> walk = Files.walk(root)) {
                walk.filter(Files::isRegularFile).forEach(found::add);
            }
        }
        return found;
    }

    private static Path theOnly(final Collection<Path> files) {
        MatcherAssert.assertThat("exactly one file must be there", files, Matchers.hasSize(1));
        return files.iterator().next();
    }

    private static String shaOf(final Path slot) throws IOException {
        final String text = new UncheckedText(new TextOf(slot)).asString();
        return text.substring(0, text.indexOf(' '));
    }
}
