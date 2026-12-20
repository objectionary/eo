/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.list.ListOf;
import org.cactoos.map.MapEntry;
import org.cactoos.map.MapOf;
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
 * Tests of the class {@link Lowering}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class LoweringTest {

    @Test
    void keepsIndependentDispatchesAndSharesReadsOfOneBinding(@Mktmp final Path temp)
        throws IOException {
        final String body = String.join(
            System.lineSeparator(), "[] > %s", "  2.plus 3 > x", "  x.neg > first",
            "  x.neg > second", "  first.plus %s > @", ""
        );
        final Map<String, String> programs = new MapOf<>(
            new MapEntry<>("probe.eo", String.format(body, "probe", "second")),
            new MapEntry<>("control.eo", String.format(body, "control", "first")),
            new MapEntry<>(
                "holder.eo", String.join(
                    System.lineSeparator(), "[] > holder", "  2.plus 3 > result",
                    "  [^owner] > child", "    owner.result.plus owner.result > @",
                    "  child > @", ""
                )
            ),
            new MapEntry<>(
                "number.eo", String.join(
                    System.lineSeparator(), "[@] > number", "  [] > plus /Q.number", "    ? > ^",
                    "    ? > b /Q.number", "  [] > times /Q.number", "    ? > ^",
                    "    ? > b /Q.number", ""
                )
            ),
            new MapEntry<>(
                "neg.eo", String.format("+package number%n%n[^num] > neg%n  num.times -1 > @%n")
            ),
            new MapEntry<>("bytes.eo", String.format("[@] > bytes%n"))
        );
        final Map<String, String> names = new MapOf<>(
            new MapEntry<>("Φ.probe.x.α0", "v🌵b"),
            new MapEntry<>("Φ.probe.φ.α0", "v🌵b"),
            new MapEntry<>("Φ.control.x.α0", "v🌵b"),
            new MapEntry<>("Φ.control.φ.α0", "v🌵b"),
            new MapEntry<>("Φ.holder.result.α0", "v🌵b"),
            new MapEntry<>("Φ.holder.child.φ.α0", "v🌵b"),
            new MapEntry<>("Φ.number.neg.φ.α0", "v🌵b")
        );
        final Collection<Path> sources = new ArrayList<>(programs.size());
        for (final Map.Entry<String, String> program : programs.entrySet()) {
            sources.add(
                Files.writeString(
                    temp.resolve(program.getKey().replace(".eo", ".xmir")),
                    new Dealphaed(new FixtureSyntax(program.getValue()).parsed().toString(), names)
                        .value()
                )
            );
        }
        final Path home = temp.resolve("lowering");
        final Lowering lowering = new Lowering(
            sources, new Inferred(temp.resolve("engine"), programs).value(), home,
            "phino", "0.0.180", new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        );
        Assumptions.assumeTrue(
            lowering.available() && "0.0.180".equals(new Phino("phino", "0.0.180").version()),
            "the pinned phino is not available"
        );
        lowering.exec();
        final Path atoms = home.resolve("3-atoms/org/eolang");
        final String control = Files.readString(atoms.resolve("EOcontrol$EOφ.java"));
        MatcherAssert.assertThat(
            "independent dispatches must stay separate and repeated reads must share a computation",
            new ListOf<>(
                Files.exists(atoms.resolve("EOprobe$EOφ.java")),
                Files.readAllLines(home.resolve("patched.tsv")).contains("probe.xmir"),
                Files.exists(atoms.resolve("EOholder$EOchild$EOφ.java")),
                control.lines()
                    .filter(line -> line.contains("final double ") && line.contains(" + "))
                    .count(),
                control.lines()
                    .filter(line -> line.contains("final double ") && line.contains(" * "))
                    .count()
            ),
            Matchers.is(new ListOf<>(false, false, true, 2L, 1L))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void makesTheHomeItWasGiven(@Mktmp final Path temp) throws IOException {
        final Path home = temp.resolve("home");
        new Lowering(
            new ListOf<>(), LoweringTest.tables(temp), home, LoweringTest.binary(temp),
            "7.2.19", new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMinutes(1L), false
        ).exec();
        MatcherAssert.assertThat(
            "the lowering must make the home it was given, but it didnt",
            home.toFile(),
            FileMatchers.anExistingDirectory()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void makesTheDirectoryOfTheProtocolsInsideItsHome(@Mktmp final Path temp)
        throws IOException {
        final Path home = temp.resolve("home");
        new Lowering(
            new ListOf<>(), LoweringTest.tables(temp), home, LoweringTest.binary(temp),
            "7.2.19", new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMinutes(1L), false
        ).exec();
        MatcherAssert.assertThat(
            "the lowering must make the directory of the protocols inside its home, but it didnt",
            home.resolve("2-protocols").toFile(),
            FileMatchers.anExistingDirectory()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void makesTheDirectoryOfThePrunedSourcesInsideItsHome(@Mktmp final Path temp)
        throws IOException {
        final Path home = temp.resolve("home");
        new Lowering(
            new ListOf<>(), LoweringTest.tables(temp), home, LoweringTest.binary(temp),
            "7.2.19", new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMinutes(1L), false
        ).exec();
        MatcherAssert.assertThat(
            "the lowering must make the directory of the pruned sources inside its home, but it didnt",
            home.resolve("1-planting").toFile(),
            FileMatchers.anExistingDirectory()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void runsAnEmptyWorldWhenThereIsNothingToLower(@Mktmp final Path temp)
        throws IOException {
        final Path home = temp.resolve("home");
        new Lowering(
            new ListOf<>(), LoweringTest.tables(temp), home, LoweringTest.binary(temp),
            "7.2.19", new GlobalCache.GcFresh(),
            new Scope(".*", "(?!)"), 16, 2,
            Duration.ofMinutes(1L), false
        ).exec();
        try (Stream<Path> made = Files.list(home)) {
            MatcherAssert.assertThat(
                "a build with nothing in it must be planted as an empty world, but it wasnt",
                made.map(Path::getFileName).map(Path::toString).collect(Collectors.toList()),
                Matchers.containsInAnyOrder(
                    "entries.xmir", "voids.tsv", "entries.tsv", "stubs.tsv",
                    "world.phi", "atoms.yaml", "rendered.tsv", "patched.tsv",
                    "1-planting", "2-protocols", "3-atoms", "4-patched", ".seqdir.lock"
                )
            );
        }
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void checksTheBinaryAgainstThePinItWasGiven(@Mktmp final Path temp) throws IOException {
        final Path binary = temp.resolve("phino");
        Files.write(binary, new ListOf<>("#!/bin/sh", "echo 0.0.1"));
        Files.setPosixFilePermissions(binary, PosixFilePermissions.fromString("rwxr-xr-x"));
        MatcherAssert.assertThat(
            "the failure must name the version the lowering was pinned to, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Lowering(
                    new ListOf<>(),
                    temp.resolve("tables"),
                    temp.resolve("home"),
                    binary.toString(),
                    "4.5.61", new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2,
                    Duration.ofMinutes(1L), false
                ).exec(),
                "a binary of another version than the pin given must fail the lowering"
            ).getMessage(),
            Matchers.stringContainsInOrder("0.0.1", "4.5.61")
        );
    }

    @Test
    void failsNamingTheBinaryThatCannotRun(@Mktmp final Path temp) {
        final Path binary = temp.resolve("absent");
        MatcherAssert.assertThat(
            "the failure must name the binary that is absent, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new Lowering(
                    new ListOf<>(),
                    temp.resolve("tables"),
                    temp.resolve("home"),
                    binary.toString(),
                    "7.2.19", new GlobalCache.GcFresh(),
                    new Scope(".*", "(?!)"), 16, 2,
                    Duration.ofMinutes(1L), false
                ).exec(),
                "a binary that is not there must fail the lowering"
            ).getMessage(),
            Matchers.containsString(binary.toString())
        );
    }

    @Test
    void saysPhinoIsNotAvailableWhenTheBinaryIsMissing(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "a binary that is not there must be reported as not available, but it isnt",
            new Lowering(
                new ListOf<>(),
                temp.resolve("tables"),
                temp.resolve("home"),
                temp.resolve("absent").toString(),
                "7.2.19", new GlobalCache.GcFresh(),
                new Scope(".*", "(?!)"), 16, 2,
                Duration.ofMinutes(1L), false
            ).available(),
            Matchers.is(false)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void saysPhinoIsAvailableWhenTheBinaryRuns(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a binary that runs must be reported as available, but it isnt",
            new Lowering(
                new ListOf<>(),
                temp.resolve("tables"),
                temp.resolve("home"),
                LoweringTest.binary(temp),
                "7.2.19", new GlobalCache.GcFresh(),
                new Scope(".*", "(?!)"), 16, 2,
                Duration.ofMinutes(1L), false
            ).available(),
            Matchers.is(true)
        );
    }

    private static String binary(final Path temp) throws IOException {
        final Path made = temp.resolve("phino");
        Files.write(
            made,
            new ListOf<>(
                "#!/bin/sh",
                "case $1 in --pin=*) shift;; esac",
                "case $1 in",
                "--version) echo 7.2.19;;",
                "merge) while [ $# -gt 0 ]; do [ \"$1\" = --target ] && : > \"$2\"; shift; done;;",
                "morph) for a; do case $a in --protocol=*) : > \"${a#--protocol=}\";; esac; done;;",
                "esac"
            )
        );
        Files.setPosixFilePermissions(made, PosixFilePermissions.fromString("rwxr-xr-x"));
        return made.toString();
    }

    private static Path tables(final Path temp) throws IOException {
        return new Inferred(temp.resolve("engine"), new MapOf<String, String>()).value();
    }
}
