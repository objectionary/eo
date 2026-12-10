/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.matchers.XhtmlMatchers;
import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import com.yegor256.WeAreOnline;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.attribute.FileTime;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.apache.log4j.Appender;
import org.apache.log4j.AppenderSkeleton;
import org.apache.log4j.Level;
import org.apache.log4j.Logger;
import org.apache.log4j.spi.LoggingEvent;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.cactoos.bytes.Sha256DigestOf;
import org.cactoos.io.InputOf;
import org.cactoos.io.ResourceOf;
import org.cactoos.text.HexOf;
import org.cactoos.text.TextOf;
import org.cactoos.text.UncheckedText;
import org.eolang.cache.Cache;
import org.eolang.cache.Saved;
import org.eolang.parser.Canonical;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link MjParse}.
 *
 * @since 0.1
 */
@ExtendWith(MktmpResolver.class)
final class MjParseTest {

    @Test
    void parsesSuccessfully(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp).withHelloWorld();
        final Map<String, Path> result = maven.execute(new PpParse()).result();
        final String parsed = String.format(
            "target/%s/foo/x/main.%s",
            maven.dirName("parse"),
            MjAssemble.XMIR
        );
        MatcherAssert.assertThat(
            String.format("ParseMojo should have parsed stdout object %s, but didn't", parsed),
            result,
            Matchers.hasKey(parsed)
        );
    }

    @Test
    void failsOnInvalidUnicodeWithFileAndLine(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram("[] > a");
        Files.write(
            temp.resolve("foo/x/main.eo"),
            new byte[] {
                '[', ']', ' ', '>', ' ', 'a', '\n',
                ' ', ' ', '"', (byte) 0xE9, '"', ' ', '>', ' ', 'x', '\n',
            }
        );
        final Throwable thrown = Assertions.assertThrows(
            IllegalStateException.class,
            () -> maven.execute(new PpParse())
        );
        final StringBuilder chain = new StringBuilder();
        for (Throwable cause = thrown; cause != null; cause = cause.getCause()) {
            chain.append(cause.getMessage()).append('\n');
        }
        MatcherAssert.assertThat(
            "a source that is not UTF-8 must fail with its file and line, not parse as U+FFFD",
            chain.toString(),
            Matchers.allOf(
                Matchers.containsString("main.eo"),
                Matchers.containsString(":2:"),
                Matchers.containsString("not valid UTF-8")
            )
        );
    }

    @Test
    void parsesSuccessfullyAndSavesToForeign(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp);
        maven.withHelloWorld().execute(new PpParse()).result();
        MatcherAssert.assertThat(
            "The resource must exist, but it doesn't",
            maven.foreign().getById("foo.x.main").exists("xmir"),
            Matchers.is(true)
        );
    }

    @Test
    void parsesAgainWhatTheMergeReplaced(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.join(System.lineSeparator(), "[n] > foo", "  n > @"),
            "foo",
            "foo.eo"
        ).withProgram(
            String.join(System.lineSeparator(), "+package foo", "", "[] > bar", "  42 > @"),
            "foo.bar",
            "foo/bar.eo"
        );
        maven.execute(new PpMerge()).execute(MjParse.class);
        MatcherAssert.assertThat(
            "the merged XMIR cannot stand for a parsed one, or the next build lints the merge",
            maven.foreignTojos().find("foo").xmir().toString(),
            Matchers.endsWith(Paths.get(maven.dirName("parse")).resolve("foo.xmir").toString())
        );
    }

    @Test
    void failsOnTimeout(@Mktmp final Path temp) {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new FakeMaven(temp)
                .withHelloWorld()
                .with("timeout", 0)
                .execute(Infinite.class),
            "Expected IllegalStateException on timeout"
        );
    }

    @Test
    @ExtendWith(WeAreOnline.class)
    void parsesWithCache(@Mktmp final Path temp) throws Exception {
        final Path cache = temp.resolve("cache");
        final FakeMaven maven = new FakeMaven(temp)
            .withProgram("invalid content")
            .with("cache", cache.toFile());
        final String expected = new UncheckedText(
            new TextOf(new ResourceOf("org/eolang/maven/main.xmir"))
        ).asString();
        final CommitHash hash = new ChCached(new ChNarrow(new ChRemote("0.40.5")));
        final Path base = maven.targetPath().resolve(maven.dirName("parse"));
        final Path target = new Place("foo.x.main").make(base, MjAssemble.XMIR);
        new Cache(
            cache.resolve(Parsing.CACHE)
                .resolve(MjParseTest.cacheVersion(maven.programTojo().identifier()))
                .resolve(hash.value()),
            src -> expected
        ).apply(maven.programTojo().source(), target, base.relativize(target));
        target.toFile().delete();
        final String actual = String.format(
            "target/%s/foo/x/main.%s",
            maven.dirName("parse"),
            MjAssemble.XMIR
        );
        MatcherAssert.assertThat(
            String.format("We expect that that %s is taken from the cache, but it didn't", actual),
            new TextOf(
                maven.allTojosWithHash(hash)
                    .execute(new PpParse())
                    .result()
                    .get(actual)
            ).toString(),
            Matchers.equalTo(expected)
        );
    }

    @Test
    void doesNotCrashesOnError(@Mktmp final Path temp) throws Exception {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            String.format("+package foo.x%n"),
            "[] > main",
            "  seq *-1 > @",
            "    true"
        );
        MatcherAssert.assertThat(
            "Even if the eo program invalid we still have to parse it, but we didn't",
            maven.execute(new PpParse()).result(),
            Matchers.hasKey(
                String.format("target/%s/foo/x/main.%s", maven.dirName("parse"), MjAssemble.XMIR)
            )
        );
    }

    @Test
    void homesBareReferenceToSamePackageObject(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        maven.withProgram(
            String.join(
                System.lineSeparator(),
                "+package foo",
                "",
                "[] > bar",
                "  42 > @"
            ),
            "foo.bar",
            "foo/bar.eo"
        ).withProgram(
            String.join(
                System.lineSeparator(),
                "+package foo",
                "",
                "[] > app",
                "  bar > @"
            ),
            "foo.app",
            "foo/app.eo"
        );
        MatcherAssert.assertThat(
            "bare reference 'bar' must be resolved into the same package as 'Φ.foo.bar'",
            new XMLDocument(
                maven.execute(new PpParse()).result().get(
                    String.format("target/%s/foo/app.%s", maven.dirName("parse"), MjAssemble.XMIR)
                )
            ),
            XhtmlMatchers.hasXPath("//o[@base='Φ.foo.bar']")
        );
    }

    @Test
    void keepsBareGlobalReferenceAtRoot(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        maven.withProgram(
            String.join(
                System.lineSeparator(),
                "+package foo",
                "",
                "[] > app",
                "  bar > @"
            ),
            "foo.app",
            "foo/app.eo"
        );
        MatcherAssert.assertThat(
            "bare reference 'bar' must stay at the root when no 'Φ.foo.bar' object exists",
            new XMLDocument(
                maven.execute(new PpParse()).result().get(
                    String.format("target/%s/foo/app.%s", maven.dirName("parse"), MjAssemble.XMIR)
                )
            ),
            XhtmlMatchers.hasXPath("//o[@base='Φ.bar']")
        );
    }

    @Test
    void crashesIfWrongPackage(@Mktmp final Path temp) throws IOException {
        new FakeMaven(temp).withProgram(
            String.join(
                System.lineSeparator(),
                "+package wrong.package",
                "",
                "[] > hello",
                "  42 > @"
            )
        ).execute(new PpParse());
        MatcherAssert.assertThat(
            "The XMIR with broken content must exist, but it doesn't",
            new WkDefault(temp.resolve("target")).stream().anyMatch(
                path -> path.toFile().getName().startsWith("broken-")
                    && path.toFile().getName().endsWith(".xmir")
            ),
            Matchers.is(true)
        );
    }

    @Test
    void doesNotParseIfAlreadyParsed(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Map<String, Path> result = maven
            .withHelloWorld()
            .execute(new PpParse())
            .result();
        final File parsed = result.get(
            String.format("target/%s/foo/x/main.%s", maven.dirName("parse"), MjAssemble.XMIR)
        ).toFile();
        final long before = parsed.lastModified();
        maven.execute(MjParse.class);
        MatcherAssert.assertThat(
            "File was modified",
            before,
            Matchers.equalTo(parsed.lastModified())
        );
    }

    @Test
    void parsesAgainWhenTheSourceChangesUnderTheSameTimestamp(@Mktmp final Path temp)
        throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final Path parsed = maven
            .withHelloWorld()
            .execute(new PpParse())
            .result()
            .get(String.format("target/%s/foo/x/main.%s", maven.dirName("parse"), MjAssemble.XMIR));
        final Path source = temp.resolve(Paths.get("foo", "x", "main.eo"));
        new Saved(
            String.join(
                System.lineSeparator(),
                "+package foo.x",
                "",
                "[greeting] > main",
                "  greeting > @"
            ),
            source
        ).value();
        Files.setLastModifiedTime(source, Files.getLastModifiedTime(parsed));
        maven.execute(MjParse.class);
        MatcherAssert.assertThat(
            "the XMIR stayed as it was, while the source it came from had changed",
            new XMLDocument(parsed),
            XhtmlMatchers.hasXPaths("//o[@name='v🌵greeting']")
        );
    }

    /**
     * The test with high number of eo programs reveals concurrency problems of the ParseMojo.
     * Since other tests works only with single program - it's hard to find concurrency mistakes.
     *
     * @param temp Test directory
     * @throws IOException If problem with filesystem happened.
     */
    @Test
    void parsesConcurrentlyWithLotsOfPrograms(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final int total = 50;
        final Collection<String> xmirs = new ArrayList<>(total);
        for (int program = 0; program < total; ++program) {
            maven.withProgram(
                String.format("+package foo.x%n%n[] > main%s", FakeMaven.suffix(program))
            );
            xmirs.add(
                String.format(
                    "target/%s/foo/x/main%s.%s",
                    maven.dirName("parse"),
                    FakeMaven.suffix(program),
                    MjAssemble.XMIR
                )
            );
        }
        MatcherAssert.assertThat(
            "All programs must be parsed in a single concurrent run, but some XMIRs are absent",
            maven.execute(new PpParse()).result().keySet(),
            Matchers.hasItems(xmirs.toArray(new String[0]))
        );
    }

    @Test
    void addsErrorsIfObjectNameDoesNotMatchFilename(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram(
            "[] > app",
            "main"
        );
        MatcherAssert.assertThat(
            "Errors are not present in the resulted XMIR, but they should",
            new XMLDocument(
                maven.execute(new PpParse()).result().get(
                    String.format("target/%s/main.%s", maven.dirName("parse"), MjAssemble.XMIR)
                )
            ),
            XhtmlMatchers.hasXPaths(
                "/object/errors[count(error)=1]",
                "//error[@severity='critical']",
                "//error[contains(text(), \"does not match the name of the object\")]"
            )
        );
    }

    @Test
    void addsErrorsWhenObjectNameFails(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp).withProgram("# App.");
        MatcherAssert.assertThat(
            "Errors are not present in the resulted XMIR, but they should",
            new XMLDocument(
                maven.execute(new PpParse()).result().get(
                    String.format("target/%s/foo/x/main.xmir", maven.dirName("parse"))
                )
            ),
            XhtmlMatchers.hasXPaths(
                "//error[@severity='critical']",
                "//error[@check='mandatory-object-name'][contains(text(), 'XMIR should have either')]"
            )
        );
    }

    @Test
    void parsesWithTargetCache(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        final File parsed = maven
            .withHelloWorld()
            .execute(new PpParse())
            .result().get(
                String.format("target/%s/foo/x/main.%s", maven.dirName("parse"), MjAssemble.XMIR)
            )
            .toFile();
        Files.setLastModifiedTime(
            parsed.toPath(), FileTime.fromMillis(System.currentTimeMillis() + 60_000L)
        );
        final long before = parsed.lastModified();
        maven.execute(new PpParse());
        final long after = parsed.lastModified();
        maven.withProgram(
            String.join(
                System.lineSeparator(),
                "[] > foo",
                "  boom > @"
            ),
            "foo",
            "foo/x/foo.eo"
        ).execute(new PpParse());
        MatcherAssert.assertThat(
            "Parser re-parsed sources, but it should not",
            parsed.lastModified(),
            Matchers.allOf(
                Matchers.equalTo(before),
                Matchers.equalTo(after)
            )
        );
    }

    @Test
    void logsParserWarningWithoutCallingItAFailure(@Mktmp final Path temp) throws Exception {
        final List<String> messages = new ArrayList<>(0);
        final String home = com.jcabi.log.Logger.format("%[file]s", temp);
        final Appender appender = new AppenderSkeleton() {
            @Override
            protected void append(final LoggingEvent event) {
                if (event.getRenderedMessage().contains(home)) {
                    messages.add(
                        String.format("[%s] %s", event.getLevel(), event.getRenderedMessage())
                    );
                }
            }

            @Override
            public void close() {
                // Nothing to release.
            }

            @Override
            public boolean requiresLayout() {
                return false;
            }
        };
        final Logger logger = Logger.getLogger(Parsing.class);
        final Level level = logger.getLevel();
        final boolean additive = logger.getAdditivity();
        logger.setLevel(Level.ALL);
        logger.setAdditivity(false);
        logger.addAppender(appender);
        try {
            new FakeMaven(temp).withProgram(
                String.join(
                    System.lineSeparator(),
                    "+package foo.x",
                    "",
                    "[x] > main",
                    "  x?.y.a > @"
                )
            ).execute(new PpParse());
        } finally {
            logger.removeAppender(appender);
            logger.setAdditivity(additive);
            logger.setLevel(level);
        }
        MatcherAssert.assertThat(
            "A parser warning must be logged as a warning, not as a parsing failure, but it was not",
            messages.stream()
                .filter(line -> line.contains(temp.getFileName().toString()))
                .collect(Collectors.toList()),
            Matchers.both(
                Matchers.<String>hasItem(
                    Matchers.allOf(
                        Matchers.containsString("[WARN]"),
                        Matchers.containsString("fragile object requires")
                    )
                )
            ).and(
                Matchers.not(
                    Matchers.<String>hasItem(Matchers.containsString("Failed to parse"))
                )
            )
        );
    }

    @Test
    void keepsChecksByDefault(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the unit tests must stay in the XMIR, unless they are asked to go",
            MjParseTest.parsedWithChecks(new FakeMaven(temp)),
            XhtmlMatchers.hasXPaths(
                "/object/o[@name='main']/o[@name='p🌵keeps-it']",
                "/object/o[@name='main']/o[@name='n🌵throws-it']"
            )
        );
    }

    @Test
    void dropsChecksWhenAsked(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the unit tests must not stay in the XMIR, since they were asked to go",
            MjParseTest.parsedWithChecks(new FakeMaven(temp).with("parseTests", false)),
            XhtmlMatchers.hasXPaths(
                "/object/o[@name='main']/o[@name='φ']",
                "/object/o[@name='main' and not(o[starts-with(@name, 'p🌵')])]",
                "/object/o[@name='main' and not(o[starts-with(@name, 'n🌵')])]"
            )
        );
    }

    @Test
    void doesNotTakeChecksFromCacheWhenTheyAreDropped(@Mktmp final Path temp)
        throws IOException {
        final File cache = temp.resolve("cache").toFile();
        MjParseTest.parsedWithChecks(new FakeMaven(temp.resolve("first")).with("cache", cache));
        MatcherAssert.assertThat(
            "the XMIR with the unit tests, kept in the cache, must not serve a build without them",
            MjParseTest.parsedWithChecks(
                new FakeMaven(temp.resolve("second"))
                    .with("cache", cache)
                    .with("parseTests", false)
            ),
            XhtmlMatchers.hasXPaths(
                "/object/o[@name='main' and not(o[starts-with(@name, 'p🌵')])]"
            )
        );
    }

    private static XMLDocument parsedWithChecks(final FakeMaven maven) throws IOException {
        return new XMLDocument(
            maven.withProgram(
                "+package foo.x",
                "",
                "# The object with unit tests.",
                "[] > main",
                "  42 > @",
                "",
                "  # This unit test is true.",
                "  [] +> keeps-it",
                "    true > @",
                "",
                "  # This unit test throws.",
                "  [] -> throws-it",
                "    error \"oops\" > @"
            ).execute(new PpParse()).result().get(
                String.format("target/%s/foo/x/main.%s", maven.dirName("parse"), MjAssemble.XMIR)
            )
        );
    }

    private static String cacheVersion(final String identifier) {
        return String.format(
            "%s-%s-%s",
            FakeMaven.pluginVersion(),
            new Fingerprint(
                Stream.concat(
                    Canonical.XSLS.stream(), Canonical.IMPORTS.stream()
                ).toArray(String[]::new)
            ).get(),
            new UncheckedText(
                new HexOf(new Sha256DigestOf(new InputOf(identifier)))
            ).asString()
        );
    }

    /**
     * The mojo that does nothing, but executes infinitely.
     *
     * @since 0.29
     */
    @Mojo(name = "infinite", defaultPhase = LifecyclePhase.VALIDATE)
    private static final class Infinite extends MjSafe {

        @Override
        public void exec() {
            try {
                Thread.sleep(Long.MAX_VALUE);
            } catch (final InterruptedException ex) {
                Thread.currentThread().interrupt();
                throw new IllegalStateException(ex);
            }
        }
    }
}
