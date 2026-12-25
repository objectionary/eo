/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.time.Duration;
import java.util.Arrays;
import java.util.Collections;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.list.ListOf;
import org.cactoos.map.MapEntry;
import org.cactoos.map.MapOf;
import org.eolang.cache.GcShared;
import org.eolang.cache.GlobalCache;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.hamcrest.io.FileMatchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Tests of the class {@link Morphing}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class MorphingTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesOneProtocolPerEntryOfTheWorld(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 1, 2);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        try (Stream<Path> made = Files.list(protocols)) {
            MatcherAssert.assertThat(
                "every entry must get a protocol of its own, but one is missing",
                made.map(Path::getFileName).map(Path::toString).collect(Collectors.toList()),
                Matchers.containsInAnyOrder("e1.xml", "e2.xml")
            );
        }
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsOnlyTheEntriesTheFilterMatches(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 3, 71, 12);
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope("Φ\\.e7.", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        try (Stream<Path> made = Files.list(temp.resolve("2-protocols"))) {
            MatcherAssert.assertThat(
                "only the entries the filter matches must be morphed, but others were",
                made.map(Path::getFileName).map(Path::toString).collect(Collectors.toList()),
                Matchers.contains("e71.xml")
            );
        }
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesTheProtocolOfAnEntryUnderItsLocator(@Mktmp final Path temp)
        throws IOException {
        final Path home = Files.createDirectories(temp);
        Files.createDirectories(home.resolve("1-planting"));
        Files.write(home.resolve("world.phi"), "⟦ ⟧".getBytes(StandardCharsets.UTF_8));
        Files.write(home.resolve("atoms.yaml"), "# none".getBytes(StandardCharsets.UTF_8));
        Files.write(
            home.resolve("entries.tsv"),
            String.format("4\tΦ.bytes.as-hex.a🌵16-3%n").getBytes(StandardCharsets.UTF_8)
        );
        Files.write(home.resolve("entries.xmir"), "<object/>".getBytes(StandardCharsets.UTF_8));
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the protocol must be named after the locator of its entry, but it isnt",
            temp.resolve("2-protocols/bytes/as-hex/a🌵16-3.xml").toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void keepsTheProtocolOfARunOutOfItsBudget(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 5);
        new Morphing(
            MorphingTest.phino(
                temp,
                String.join(
                    " ",
                    "for a; do case $a in --protocol=*) p=${a#--protocol=};; esac; done;",
                    "echo '<protocol><dataize><timeout limit=\"1\"/></dataize><msec>1000</msec></protocol>' > \"$p\""
                )
            ),
            new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMillis(900L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "a run out of its budget must keep its protocol for study, but it doesnt",
            temp.resolve("2-protocols/e5.xml").toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void takesTheProtocolFromTheCacheWhenTheWorldIsTheSame(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 3);
        final Phino phino = MorphingTest.counting(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.1.2"),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.1.2"),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the second build over the same world must not run the binary again, but it does",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(1)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsAgainOnlyWhenAnObjectTheEntryUsesChanges(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 3);
        MorphingTest.xmir(temp, "e3", "<o name=\"φ\" base=\"Φ.number\"/>");
        MorphingTest.xmir(temp, "number", "<o name=\"φ\" base=\"∅\"/>");
        final Phino phino = MorphingTest.counting(temp);
        for (final String changed : new ListOf<>("", "string", "number")) {
            if (!changed.isEmpty()) {
                MorphingTest.xmir(temp, changed, "<o name=\"Δ\" base=\"∅\"/>");
            }
            new Morphing(
                phino, new GcShared(temp.resolve("cache"), "0.3.4"),
                new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
            ).exec(temp);
        }
        MatcherAssert.assertThat(
            "only the build where an object the entry reaches changed may run the binary again",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(2)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void retriesARunOutOfTimeInAnEarlierBuild(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 8);
        new Morphing(
            MorphingTest.phino(
                temp,
                String.join(
                    " ",
                    "for a; do case $a in --protocol=*) p=${a#--protocol=};; esac; done;",
                    "echo '<protocol><dataize><timeout limit=\"1\"/></dataize><msec>1000</msec></protocol>' > \"$p\""
                )
            ),
            new GcShared(temp.resolve("cache"), "0.5.6"),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMillis(700L), false
        ).exec(temp);
        new Morphing(
            MorphingTest.counting(temp), new GcShared(temp.resolve("cache"), "0.5.6"),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "a run out of time in an earlier build must be tried again, but it isnt",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(1)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void dropsTheProtocolsOfAnEarlierBuild(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 2);
        final Path stale = Files.write(
            Files.createDirectories(temp.resolve("2-protocols/gone")).resolve("x.xml"),
            "<protocol/>".getBytes(StandardCharsets.UTF_8)
        );
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the protocol of an entry the world no longer has must be gone, but it stays",
            stale.toFile(),
            Matchers.not(FileMatchers.anExistingFile())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesTheMinutesOfAnEntryBesideItsProtocolWhenAsked(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 8);
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), true
        ).exec(temp);
        final Path minutes = MorphingTest.minutes(temp);
        MatcherAssert.assertThat(
            "the minutes of an entry must be written by phino into the minutes, but they arent",
            MorphingTest.text(minutes.resolve("e8.txt")),
            Matchers.containsString("--minutes=".concat(minutes.resolve("e8.txt").toString()))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesNoMinutesUnlessAsked(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 6);
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        final boolean disabled = new Seqdir(temp, 1).dirs().find("minutes").isEmpty();
        new Morphing(
            new Phino("absent", "1.3.8"), new GlobalCache.GcFresh(),
            new Scope("Φ\\.missing", "(?!)"), 16, 2, Duration.ofMinutes(1L), true
        ).exec(temp);
        MatcherAssert.assertThat(
            "minutes must not be written unless asked or reserved with covered entries",
            new ListOf<>(disabled, new Seqdir(temp, 1).dirs().find("minutes").isEmpty()),
            Matchers.contains(true, true)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void takesTheMinutesFromTheCacheWhenTheWorldIsTheSame(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 4);
        for (int build = 0; build < 2; ++build) {
            new Morphing(
                MorphingTest.counting(temp), new GcShared(temp.resolve("cache"), "0.2.7"),
                new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), true
            ).exec(temp);
        }
        MatcherAssert.assertThat(
            "the second build over the same world must not run the binary for the minutes, but it does",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(1)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesTheMinutesInTheSameRunAsTheProtocolAfterABuildWithoutThem(
        @Mktmp final Path temp
    ) throws IOException {
        MorphingTest.merged(temp, 6);
        final Phino phino = MorphingTest.counting(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.1"),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.1"),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), true
        ).exec(temp);
        MatcherAssert.assertThat(
            "the minutes must come from the run that writes the protocol too, but they dont",
            MorphingTest.text(MorphingTest.minutes(temp).resolve("e6.txt")),
            Matchers.containsString("--protocol=")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void keepsTheMinutesOfARunOutOfItsBudget(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 7);
        new Morphing(
            MorphingTest.phino(
                temp,
                String.join(
                    " ",
                    "for a; do case $a in --protocol=*) p=${a#--protocol=};;",
                    "--minutes=*) m=${a#--minutes=};; esac; done;",
                    "echo '<protocol><timeout limit=\"1\"/></protocol>' > \"$p\";",
                    "echo '  timeout 1' > \"$m\""
                )
            ),
            new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 32, 2, Duration.ofMillis(900L), true
        ).exec(temp);
        MatcherAssert.assertThat(
            "the minutes of a run out of its budget must stay for study, but they dont",
            MorphingTest.minutes(temp).resolve("e7.txt").toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void writesIntoTheVeryProtocolsOfAnEarlierBuild(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 6);
        Files.setPosixFilePermissions(
            Files.createDirectories(temp.resolve("7-protocols")),
            PosixFilePermissions.fromString("rwx------")
        );
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        try (Stream<Path> files = Files.walk(temp)) {
            MatcherAssert.assertThat(
                "the protocol must land in the very directory of an earlier build, but it didnt",
                PosixFilePermissions.toString(
                    Files.getPosixFilePermissions(
                        files.filter(path -> path.endsWith("e6.xml")).findFirst().get().getParent()
                    )
                ),
                Matchers.equalTo("rwx------")
            );
        }
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void dropsTheMinutesOfAnEarlierBuild(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 2);
        final Path stale = Files.write(
            Files.createDirectories(temp.resolve("minutes/gone")).resolve("x.txt"),
            "𝕄(Φ.gone.x)".getBytes(StandardCharsets.UTF_8)
        );
        final Path numbered = Files.createDirectories(temp.resolve("7-minutes"));
        final Path other = Files.write(
            numbered.resolve("gone.txt"), "𝕄(Φ.gone.x)".getBytes(StandardCharsets.UTF_8)
        );
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "old minutes must be removed while the existing numbered directory is reused",
            new ListOf<>(
                stale.toFile().exists(), temp.resolve("minutes").toFile().exists(),
                other.toFile().exists(), MorphingTest.minutes(temp)
            ),
            Matchers.contains(false, false, false, numbered)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void aimsTheRunAtItsEntry(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 1, 2);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run of an entry must be aimed at that entry, but it isnt",
            MorphingTest.text(protocols.resolve("e2.xml")),
            Matchers.containsString("--locator=Q.l🌵.e2")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void dataizesEveryEntryOverTheWorldWithTheTable(@Mktmp final Path temp) throws IOException {
        final Path home = MorphingTest.merged(temp, 1);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must dataize the entry of the world with the table, but it doesnt",
            MorphingTest.text(protocols.resolve("e1.xml")),
            Matchers.stringContainsInOrder(
                "dataize",
                String.format("--symbolic=%s", home.resolve("atoms.yaml")),
                home.resolve("world.phi").toString()
            )
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void boundsEveryRunWithTheStepsItWasGiven(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 1);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 7, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must stop at the step ceiling it was given, but it doesnt",
            MorphingTest.text(protocols.resolve("e1.xml")),
            Matchers.containsString("--max-steps=7")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void letsEveryRunEnterAFormationAgainAsOftenAsItWasGiven(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 1);
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 5, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must re-enter a formation as often as it was told, but it doesnt",
            MorphingTest.text(temp.resolve("2-protocols/e1.xml")),
            Matchers.containsString("--max-loops=5")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsAgainWhenTheLoopsChange(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 3);
        final Phino phino = MorphingTest.counting(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.4"),
            new Scope(".*", "(?!)"), 16, 1, Duration.ofMinutes(1L), false
        ).exec(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.4"),
            new Scope(".*", "(?!)"), 16, 4, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "a build with other loops must not take the protocol from the cache, but it does",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(2)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsAgainWhenTheFiringsChange(@Mktmp final Path temp) throws IOException {
        MorphingTest.typed(temp, 5);
        final Phino phino = MorphingTest.counting(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.7"),
            new Scope(".*", "(?!)"), 16, 2, 310, Duration.ofMinutes(1L), false
        ).exec(temp);
        new Morphing(
            phino, new GcShared(temp.resolve("cache"), "0.3.7"),
            new Scope(".*", "(?!)"), 16, 2, 90, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "a build with other firings must not take the protocol from the cache, but it does",
            Files.readAllLines(temp.resolve("runs.txt")),
            Matchers.hasSize(2)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void replacesTheProtocolOfARunThatSpentItsFirings(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.typed(temp, 7);
        new Morphing(
            MorphingTest.phino(
                temp,
                String.join(
                    " ",
                    "for a; do case $a in --protocol=*) p=${a#--protocol=};; --max-firings=*) f=y;; esac; done;",
                    "if [ -n \"$f\" ]; then echo '<protocol><spent limit=\"40\"/></protocol>' > \"$p\";",
                    "else echo \"<protocol>$*</protocol>\" > \"$p\"; fi"
                )
            ),
            new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 3, 40, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the retry must leave the protocol that cuts every loop, but it doesnt",
            MorphingTest.text(temp.resolve("2-protocols/e7.xml")),
            Matchers.containsString("--max-loops=0")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void printsEveryProtocolSweetAndWithoutRho(@Mktmp final Path temp) throws IOException {
        MorphingTest.merged(temp, 1);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.recording(temp), new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must print its protocol sweet and without any rho, but it doesnt",
            MorphingTest.text(protocols.resolve("e1.xml")),
            Matchers.stringContainsInOrder("--sweet", "--hide-rho")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsTheEntriesSideBySide(@Mktmp final Path temp) throws IOException {
        Assumptions.assumeTrue(
            Runtime.getRuntime().availableProcessors() > 1,
            "this machine has one processor, so the entries cannot be morphed side by side here"
        );
        MorphingTest.merged(temp, 1, 2);
        final Path protocols = temp.resolve("2-protocols");
        new Morphing(
            MorphingTest.phino(
                temp,
                String.join(
                    " ",
                    "for a; do case $a in --protocol=*) p=${a#--protocol=};; esac; done;",
                    ": > \"$p.started\"; n=0;",
                    "while [ \"$(ls \"${p%/*}\"/*.started | wc -l)\" -lt 2 ]; do",
                    "n=$((n+1)); if [ $n -gt 50 ]; then",
                    "echo 'the other entry never started' >&2; exit 4; fi; sleep 0.1; done;",
                    "echo \"$@\" > \"$p\""
                )
            ),
            new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the second entry must be morphed while the first one still runs, but it waits",
            protocols.resolve("e2.xml").toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void failsNamingTheTableOfOperationsItCannotFind(@Mktmp final Path temp)
        throws IOException {
        final Path table = MorphingTest.merged(temp).resolve("atoms.yaml");
        Files.delete(table);
        final Phino phino = MorphingTest.recording(temp);
        MatcherAssert.assertThat(
            "the failure must name the table of operations that is missing, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Morphing(
                    phino, new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
                ).exec(temp),
                "a table of operations that is not there must fail the morphing"
            ).getMessage(),
            Matchers.containsString(table.toString())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void quotesWhatTheBinaryPrintedWhenItRefusesARun(@Mktmp final Path temp)
        throws IOException {
        MorphingTest.merged(temp, 1);
        final Phino phino = MorphingTest.phino(temp, "echo 'no run for this one' >&2; exit 3");
        MatcherAssert.assertThat(
            "the failure must quote what the binary printed, but it doesnt",
            Assertions.assertThrows(
                UncheckedIOException.class,
                () -> new Morphing(
                    phino, new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
                ).exec(temp),
                "a binary that exits with an error must fail the morphing"
            ).getMessage(),
            Matchers.containsString("no run for this one")
        );
    }

    @Test
    void failsNamingTheWorldItCannotFind(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must name the world that is missing, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Morphing(
                    new Phino("absent", "1.3.8"), new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
                ).exec(temp),
                "a world that was not merged must fail the morphing"
            ).getMessage(),
            Matchers.containsString(temp.resolve("world.phi").toString())
        );
    }

    @Test
    void failsNamingTheEntriesItCannotFind(@Mktmp final Path temp) throws IOException {
        final Path home = Files.createDirectories(temp);
        Files.write(home.resolve("world.phi"), "⟦ ⟧".getBytes(StandardCharsets.UTF_8));
        Files.write(home.resolve("atoms.yaml"), "# none".getBytes(StandardCharsets.UTF_8));
        MatcherAssert.assertThat(
            "the failure must name the entries that are missing, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Morphing(
                    new Phino("absent", "1.3.8"), new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2, Duration.ofMinutes(1L), false
                ).exec(temp),
                "entries that were not planted must fail the morphing"
            ).getMessage(),
            Matchers.containsString(home.resolve("entries.tsv").toString())
        );
    }

    @Test
    void morphsTheWorldThePinnedPhinoFolds(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino("phino", "0.0.183");
        Assumptions.assumeTrue(
            MorphingTest.pinned(phino),
            "the pinned phino is not on this machine, so the world cannot be morphed here"
        );
        this.gap(temp, phino);
        new Morphing(
            phino, new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the protocol must record the firing of the atom the body reached, but it doesnt",
            MorphingTest.text(temp.resolve("2-protocols/gap.xml")),
            Matchers.stringContainsInOrder("<dataize at=\"Φ.l🌵.e", "L_number_plus")
        );
    }

    @Test
    void writesTheMinutesThePinnedPhinoFolds(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino("phino", "0.0.183");
        Assumptions.assumeTrue(
            MorphingTest.pinned(phino),
            "the pinned phino is not on this machine, so the world cannot be morphed here"
        );
        this.gap(temp, phino);
        new Morphing(
            phino, new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), true
        ).exec(temp);
        MatcherAssert.assertThat(
            "the minutes must record the firing of the atom the body reached, but they dont",
            MorphingTest.text(
                MorphingTest.minutes(temp).resolve("gap.txt")
            ),
            Matchers.stringContainsInOrder("𝔻(Φ.l🌵.e", "𝔼(L_number_plus)")
        );
    }

    @Test
    void stopsAtTheThrowWithTheWholeMessageThePinnedPhinoKeeps(@Mktmp final Path temp)
        throws IOException {
        final Phino phino = new Phino("phino", "0.0.183");
        Assumptions.assumeTrue(
            MorphingTest.pinned(phino),
            "the pinned phino is not on this machine, so the world cannot be morphed here"
        );
        final String message = String.join(
            " ", "the bytes are no number here,", "and a message this long must stay whole"
        );
        new Pruning(
            Collections.singletonList(
                Files.write(
                    Files.createDirectories(temp.resolve("sources")).resolve("broken.xmir"),
                    new Dealphaed(
                        new FixtureSyntax(String.format("[] > broken%n  T \"%s\" > @%n", message))
                            .parsed().toString(),
                        new MapOf<>(new MapEntry<>("Φ.broken.φ.α0", "x"))
                    ).value().getBytes(StandardCharsets.UTF_8)
                )
            )
        ).exec(temp);
        MorphingTest.xmir(temp, "number", "<o name=\"φ\" base=\"∅\" loc=\"Φ.number.φ\"/>");
        MorphingTest.xmir(temp, "string", "<o name=\"φ\" base=\"∅\" loc=\"Φ.string.φ\"/>");
        MorphingTest.xmir(temp, "bytes", "<o name=\"φ\" base=\"∅\" loc=\"Φ.bytes.φ\"/>");
        new Planting(
            new Inferred(
                temp.resolve("engine"),
                new MapOf<String, String>(
                    new MapEntry<>(
                        "broken.eo", String.format("[] > broken%n  T \"%s\" > @%n", message)
                    )
                )
            ).value()
        ).exec(temp);
        new Merging(phino).exec(temp);
        new Morphing(
            phino, new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the protocol must stop at the throw with its whole message, but it doesnt",
            MorphingTest.text(temp.resolve("2-protocols/broken.xml")),
            Matchers.stringContainsInOrder(
                String.format(
                    "<datum attr=\"φ\">%s</datum>",
                    message.chars().mapToObj(code -> String.format("%02X", code))
                        .collect(Collectors.joining("-"))
                ),
                "<unanswered λ=\"L_throw\""
            )
        );
    }

    @Test
    void answersTheAtomOfBytesThePinnedPhinoReaches(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino("phino", "0.0.183");
        Assumptions.assumeTrue(
            MorphingTest.pinned(phino),
            "the pinned phino is not on this machine, so the world cannot be morphed here"
        );
        Files.write(
            Files.createDirectories(temp.resolve("1-planting")).resolve("len.xmir"),
            new FixtureSyntax(String.format("[a] > len%n  a.size > @%n")).parsed()
                .toString().getBytes(StandardCharsets.UTF_8)
        );
        MorphingTest.xmir(
            temp,
            "bytes",
            "<o name=\"φ\" base=\"∅\" loc=\"Φ.bytes.φ\"/>",
            "<o name=\"size\" loc=\"Φ.bytes.size\">",
            "<o name=\"λ\" loc=\"Φ.bytes.size.λ\"/>",
            "</o>"
        );
        MorphingTest.xmir(
            temp, "number", "<o name=\"φ\" base=\"∅\" loc=\"Φ.number.φ\"/>"
        );
        new Planting(
            new Inferred(
                temp.resolve("engine"),
                new MapOf<String, String>(
                    new MapEntry<>("len.eo", String.format("[a] > len%n  a.size > @%n")),
                    new MapEntry<>("app.eo", String.format("[] > app%n  len 0A-1B > used%n"))
                )
            ).value()
        ).exec(temp);
        new Merging(phino).exec(temp);
        new Morphing(
            phino, new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must fire the atom of bytes the body reached, but it left it standing",
            MorphingTest.text(temp.resolve("2-protocols/len.xml")),
            Matchers.containsString("<evaluate λ=\"L_bytes_size\"")
        );
    }

    @Test
    void firesTheRowOfAFormationThePinnedPhinoReaches(@Mktmp final Path temp)
        throws IOException {
        final Phino phino = new Phino("phino", "0.0.183");
        Assumptions.assumeTrue(
            MorphingTest.pinned(phino),
            "the pinned phino is not on this machine, so the world cannot be morphed here"
        );
        final Path sources = Files.createDirectories(temp.resolve("1-planting"));
        Files.write(
            sources.resolve("twice.xmir"),
            new Dealphaed(
                new FixtureSyntax(String.format("+package number%n%n[^] > twice%n  ^.plus ^ > @%n"))
                    .parsed().toString(),
                new MapOf<>(new MapEntry<>("Φ.number.twice.φ.α0", "v🌵b"))
            ).value().getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            sources.resolve("both.xmir"),
            new Dealphaed(
                new FixtureSyntax(
                    String.format("+package number%n%n[^ b] > both%n  ^.twice.plus b.twice > @%n")
                ).parsed().toString(),
                new MapOf<>(new MapEntry<>("Φ.number.both.φ.α0", "v🌵b"))
            ).value().getBytes(StandardCharsets.UTF_8)
        );
        MorphingTest.library(temp);
        new Planting(
            new Inferred(
                temp.resolve("engine"),
                new MapOf<String, String>(
                    new MapEntry<>(
                        "twice.eo",
                        String.format("+package number%n%n[^] > twice%n  ^.plus ^ > @%n")
                    ),
                    new MapEntry<>(
                        "both.eo",
                        String.format(
                            "+package number%n%n[^ b] > both%n  ^.twice.plus b.twice > @%n"
                        )
                    ),
                    new MapEntry<>("number.eo", MorphingTest.number()),
                    new MapEntry<>("app.eo", String.format("[] > app%n  5.both 6 > used%n"))
                )
            ).value()
        ).exec(temp);
        new Merging(phino).exec(temp);
        new Morphing(
            phino, new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        ).exec(temp);
        MatcherAssert.assertThat(
            "the run must fire the stub of the formation the body reached instead of folding its body, but it didnt",
            MorphingTest.text(temp.resolve("2-protocols/number/both.xml")),
            Matchers.containsString("<evaluate λ=\"L_number_twice\"")
        );
    }

    private static boolean pinned(final Phino phino) {
        boolean found;
        try {
            found = phino.version().equals(phino.pin());
        } catch (final IOException ex) {
            found = false;
        }
        return found;
    }

    private static String text(final Path file) throws IOException {
        return new String(Files.readAllBytes(file), StandardCharsets.UTF_8);
    }

    private static Path merged(final Path temp, final int... entries) throws IOException {
        final Path home = Files.createDirectories(temp);
        Files.createDirectories(home.resolve("1-planting"));
        Files.write(home.resolve("world.phi"), "⟦ ⟧".getBytes(StandardCharsets.UTF_8));
        Files.write(home.resolve("atoms.yaml"), "# none".getBytes(StandardCharsets.UTF_8));
        Files.write(
            home.resolve("entries.tsv"),
            Arrays.stream(entries)
                .mapToObj(entry -> String.format("%d\tΦ.e%d%n", entry, entry))
                .collect(Collectors.joining())
                .getBytes(StandardCharsets.UTF_8)
        );
        Files.write(
            home.resolve("entries.xmir"),
            Arrays.stream(entries)
                .mapToObj(n -> String.format("<o name='e%d'><o base='Φ.e%d'/></o>", n, n))
                .collect(Collectors.joining("", "<object><o>", "</o></object>"))
                .getBytes(StandardCharsets.UTF_8)
        );
        return home;
    }

    private static void typed(final Path temp, final int entry) throws IOException {
        MorphingTest.merged(temp, entry);
        Files.write(
            temp.resolve("entries.tsv"),
            String.format("%d\tΦ.e%d\tΦ.number%n", entry, entry)
                .getBytes(StandardCharsets.UTF_8)
        );
    }

    private void gap(final Path temp, final Phino phino) throws IOException {
        Files.write(
            Files.createDirectories(temp.resolve("1-planting")).resolve("gap.xmir"),
            new Dealphaed(
                new FixtureSyntax(String.format("[a b] > gap%n  a.plus b > @%n")).parsed()
                    .toString(),
                new MapOf<>(new MapEntry<>("Φ.gap.φ.α0", "v🌵b"))
            ).value().getBytes(StandardCharsets.UTF_8)
        );
        MorphingTest.library(temp);
        new Planting(
            new Inferred(
                temp.resolve("engine"),
                new MapOf<String, String>(
                    new MapEntry<>("gap.eo", String.format("[a b] > gap%n  a.plus b > @%n")),
                    new MapEntry<>("number.eo", MorphingTest.number()),
                    new MapEntry<>("app.eo", String.format("[] > app%n  gap 2 3 > used%n"))
                )
            ).value()
        ).exec(temp);
        new Merging(phino).exec(temp);
    }

    private static String number() {
        return String.format(
            "[@] > number%n  [] > plus /Q.number%n    ? > ^%n    ? > b /Q.number%n"
        );
    }

    private static void library(final Path temp) throws IOException {
        MorphingTest.xmir(
            temp,
            "number",
            "<o name=\"φ\" base=\"∅\" loc=\"Φ.number.φ\"/>",
            "<o name=\"plus\" loc=\"Φ.number.plus\">",
            "<o name=\"v🌵b\" base=\"∅\" loc=\"Φ.number.plus.v🌵b\"/>",
            "<o name=\"λ\" loc=\"Φ.number.plus.λ\"/>",
            "</o>"
        );
        MorphingTest.xmir(temp, "bytes", "<o name=\"φ\" base=\"∅\" loc=\"Φ.bytes.φ\"/>");
    }

    private static Path xmir(final Path temp, final String name, final String... body)
        throws IOException {
        return Files.write(
            Files.createDirectories(temp.resolve("1-planting"))
                .resolve(String.format("%s.xmir", name)),
            String.format(
                "<object><o name=\"%s\" loc=\"Φ.%s\">%s</o></object>",
                name, name, String.join("", body)
            ).getBytes(StandardCharsets.UTF_8)
        );
    }

    private static Phino counting(final Path temp) throws IOException {
        return MorphingTest.phino(
            temp,
            String.join(
                " ",
                "echo run >> \"${0%/*}/runs.txt\";",
                "for a; do case $a in --protocol=*) p=${a#--protocol=};;",
                "--minutes=*) m=${a#--minutes=};; esac; done;",
                "if [ -n \"$p\" ]; then echo \"$@\" > \"$p\"; fi;",
                "if [ -n \"$m\" ]; then echo \"$@\" > \"$m\"; fi"
            )
        );
    }

    private static Phino recording(final Path temp) throws IOException {
        return MorphingTest.phino(
            temp,
            String.join(
                " ",
                "for a; do case $a in --protocol=*) p=${a#--protocol=};;",
                "--minutes=*) m=${a#--minutes=};; esac; done;",
                "if [ -n \"$p\" ]; then echo \"$@\" > \"$p\"; fi;",
                "if [ -n \"$m\" ]; then echo \"$@\" > \"$m\"; fi"
            )
        );
    }

    private static Phino phino(final Path temp, final String body) throws IOException {
        final Path binary = Files.write(
            temp.resolve("phino"), new ListOf<>("#!/bin/sh", body)
        );
        Files.setPosixFilePermissions(binary, PosixFilePermissions.fromString("rwxr-xr-x"));
        return new Phino(binary.toString(), "2.6.4");
    }

    private static Path minutes(final Path temp) throws IOException {
        return new Seqdir(temp, 1).dirs().find("minutes").orElseThrow();
    }
}
