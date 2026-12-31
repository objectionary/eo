/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.attribute.PosixFilePermissions;
import java.time.Duration;
import java.util.concurrent.atomic.AtomicInteger;
import org.cactoos.list.ListOf;
import org.eolang.cache.GcShared;
import org.eolang.cache.GlobalCache;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Tests of the class {@link Phino}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class PhinoTest {

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void readsTheVersionABinaryPrints(@Mktmp final Path temp) throws IOException {
        final Path binary = temp.resolve("phino");
        Files.write(
            binary, new ListOf<>("#!/bin/sh", "echo 0.4.2")
        );
        Files.setPosixFilePermissions(
            binary, PosixFilePermissions.fromString("rwxr-xr-x")
        );
        MatcherAssert.assertThat(
            "the version must be what the binary printed, but it isnt",
            new Phino(binary.toString(), "0.4.2").version(),
            Matchers.equalTo("0.4.2")
        );
    }

    @Test
    void namesTheBinaryThatCannotRun(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must name the binary that is absent, but it doesnt",
            Assertions.assertThrows(
                IOException.class,
                () -> new Phino(temp.resolve("absent").toString(), "6.0.3").version(),
                "a binary that is not there cannot report a version"
            ).getMessage(),
            Matchers.containsString("absent")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheBudgetInSeconds(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 4,
            temp.resolve("4.xml"), 32, 2, 0, Duration.ofSeconds(7L)
        );
        MatcherAssert.assertThat(
            "phino must be told the budget in seconds, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--max-seconds=7")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheLimitOfMemoryItWasGiven(@Mktmp final Path temp) throws IOException {
        new Phino(
            PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27", "3G"
        ).dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 5,
            temp.resolve("5.xml"), 32, 2, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must be told the limit of memory it was given, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--max-memory=3G")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoNoLimitOfMemoryWhenTheLimitIsZero(@Mktmp final Path temp) throws IOException {
        new Phino(
            PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27", "0"
        ).dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 6,
            temp.resolve("6.xml"), 32, 2, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must not be told any limit of memory when it is zero, but it is",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.not(Matchers.containsString("--max-memory"))
        );
    }

    @Test
    void keepsTheRunsOfAnotherLimitOfMemoryApartInTheCache(@Mktmp final Path temp)
        throws IOException {
        final GlobalCache cache = new GcShared(temp.resolve("cache"), "0.3.5");
        final Path world = Files.write(
            temp.resolve("world.phi"), "⟦ φ ↦ ⟦⟧ ⟧".getBytes(StandardCharsets.UTF_8)
        );
        final AtomicInteger runs = new AtomicInteger();
        for (final String limit : new ListOf<>("1G", "7G")) {
            final Path target = Files.createDirectories(temp.resolve(limit)).resolve("e4.xml");
            new Phino("phino", "2.6.4", limit).narrowed(cache).kept(
                Paths.get("e4.xml"),
                () -> "c0ffee",
                (src, tgt) -> false,
                (src, tgt) -> {
                    runs.incrementAndGet();
                    return Files.write(tgt, "<protocol/>".getBytes(StandardCharsets.UTF_8));
                }
            ).apply(world, target);
        }
        MatcherAssert.assertThat(
            "a run with another limit of memory must not take its protocol from the cache, but it does",
            runs.get(),
            Matchers.equalTo(2)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheLoopsItWasGiven(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 8,
            temp.resolve("8.xml"), 32, 6, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must be told how often it may enter a formation again, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--max-loops=6")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void pinsTheDataizationToTheVersionItWasGiven(@Mktmp final Path temp) throws IOException {
        new Phino(
            PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "3.1.7"
        ).dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 2,
            temp.resolve("2.xml"), 32, 2, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must be pinned to the version it was given before its command, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.startsWith("--pin=3.1.7 dataize ")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void letsPhinoCheatWhileDataizing(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "4.2.9").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 5,
            temp.resolve("5.xml"), 32, 3, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must be let to take the shortcuts of --cheat while dataizing, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString(" --cheat ")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void tellsPhinoToCutLoopsWhileDataizing(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "2.8.14").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 3,
            temp.resolve("3.xml"), 32, 4, 0, Duration.ofSeconds(6L)
        );
        MatcherAssert.assertThat(
            "phino must get --acyclic with no value while dataizing, but it doesnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString(" --acyclic ")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void pinsTheMergingToTheVersionItWasGiven(@Mktmp final Path temp) throws IOException {
        new Phino(
            PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "0.8.12"
        ).merge(new ListOf<>(temp.resolve("a.xmir")), temp.resolve("world.phi"));
        MatcherAssert.assertThat(
            "the merging must be pinned to the version phino was given, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.startsWith("--pin=0.8.12 merge ")
        );
    }

    @Test
    void takesThePinItWasGiven() {
        MatcherAssert.assertThat(
            "the pin must be the version phino was given, but it isnt",
            new Phino("phino", "5.0.31").pin(),
            Matchers.equalTo("5.0.31")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheFileForTheMinutesBesideTheProtocol(@Mktmp final Path temp)
        throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 7,
            temp.resolve("7.xml"), temp.resolve("7.txt"), 16, 2, 0, Duration.ofSeconds(5L)
        );
        MatcherAssert.assertThat(
            "phino must be told where to write the minutes in the same run, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--minutes=".concat(temp.resolve("7.txt").toString()))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void roundsABudgetShorterThanASecondUpToOne(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 9,
            temp.resolve("9.xml"), 16, 2, 0, Duration.ofMillis(300L)
        );
        MatcherAssert.assertThat(
            "a budget under a second must reach phino as one second, but it doesnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--max-seconds=1")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void letsPhinoWorkPastItsBudget(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino(PhinoTest.binary(temp, "sleep 2"), "1.9.27");
        Assertions.assertDoesNotThrow(
            () -> phino.dataize(
                temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 5,
                temp.resolve("5.xml"), 32, 2, 0, Duration.ofMillis(500L)
            ),
            "phino must stop by itself, and never be killed from Java"
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsADataizationThatRanOutOfItsBudget(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino(
            PhinoTest.binary(
                temp,
                "for a; do case $a in --protocol=*) p=${a#--protocol=};; esac; done;",
                "echo '<protocol><dataize><timeout limit=\"2\"/></dataize><msec>2000</msec></protocol>' > \"$p\""
            ),
            "3.3.15"
        );
        MatcherAssert.assertThat(
            "the failure must name the budget the run ran out of, but it doesnt",
            Assertions.assertThrows(
                KilledException.class,
                () -> phino.dataize(
                    temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 3,
                    temp.resolve("3.xml"), 32, 2, 0, Duration.ofSeconds(2L)
                ),
                "a run that phino stopped on time must be reported as one"
            ).getMessage(),
            Matchers.containsString("2s")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheLimitOfFirings(@Mktmp final Path temp) throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 8,
            temp.resolve("8.xml"), 32, 2, 417, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must be told how many atoms it may fire, but it isnt",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.containsString("--max-firings=417")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoNoLimitOfFiringsWhenTheLimitIsZero(@Mktmp final Path temp)
        throws IOException {
        new Phino(PhinoTest.binary(temp, "echo \"$@\" > \"${0%/*}/args.txt\""), "1.9.27").dataize(
            temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 9,
            temp.resolve("9.xml"), 32, 2, 0, Duration.ofSeconds(3L)
        );
        MatcherAssert.assertThat(
            "phino must not be told any limit of firings when it is zero, but it is",
            new String(Files.readAllBytes(temp.resolve("args.txt")), StandardCharsets.UTF_8),
            Matchers.not(Matchers.containsString("--max-firings"))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsADataizationThatSpentItsFirings(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino(
            PhinoTest.binary(
                temp,
                "for a; do case $a in --protocol=*) p=${a#--protocol=};; esac; done;",
                "echo '<protocol><dataize><spent limit=\"83\"/></dataize></protocol>' > \"$p\""
            ),
            "1.9.27"
        );
        Assertions.assertThrows(
            SpentException.class,
            () -> phino.dataize(
                temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 3,
                temp.resolve("3.xml"), 32, 2, 83, Duration.ofSeconds(6L)
            ),
            "a run that fired as many atoms as it may must be reported, but it isnt"
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void failsADataizationThatBreaksWithinItsBudget(@Mktmp final Path temp) throws IOException {
        final Phino phino = new Phino(PhinoTest.binary(temp, "echo broken >&2; exit 3"), "1.9.27");
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> phino.dataize(
                temp.resolve("world.phi"), temp.resolve("atoms.yaml"), 6,
                temp.resolve("6.xml"), 32, 2, 0, Duration.ofSeconds(4L)
            ),
            "a run that broke without a timeout must not be taken for one that ran out of time"
        );
    }

    private static String binary(final Path temp, final String... lines) throws IOException {
        final Path made = Files.write(
            temp.resolve("phino"),
            String.format("#!/bin/sh%n%s%n", String.join(" ", lines))
                .getBytes(StandardCharsets.UTF_8)
        );
        Files.setPosixFilePermissions(made, PosixFilePermissions.fromString("rwxr-xr-x"));
        return made.toString();
    }
}
