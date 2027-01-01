/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.xml.XMLDocument;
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
    void redirectsOnlyCallsWithAProvenOwnerInput(@Mktmp final Path temp) throws IOException {
        final Path home = this.lower(
            temp,
            new MapOf<>(
                new MapEntry<>(
                    "box.eo", String.format("[val] > box%n  val > @%n  [^b] > inc%n    b.val.plus 1 > @%n")
                ),
                new MapEntry<>(
                    "five.eo", String.format("[] > five%n  5 > @%n  [^ b] > plus%n    100 > @%n")
                ),
                new MapEntry<>(
                    "app.eo", String.join(
                        System.lineSeparator(), "[] > app", "  box 7 > first",
                        "  box five > second",
                        "  choose 8 > left", "  choose five > right", "  [y] > choose",
                        "    box y > result", ""
                    )
                ),
                new MapEntry<>(
                    "number.eo", String.join(
                        System.lineSeparator(), "[@] > number", "  [] > plus /Q.number",
                        "    ? > ^", "    ? > b /Q.number", ""
                    )
                ),
                new MapEntry<>("bytes.eo", String.format("[@] > bytes%n"))
            ),
            new MapOf<>(
                new MapEntry<>("Φ.app.first.α0", "v🌵val"),
                new MapEntry<>("Φ.app.second.α0", "v🌵val"),
                new MapEntry<>("Φ.app.choose.result.α0", "v🌵val"),
                new MapEntry<>("Φ.app.left.α0", "v🌵y"),
                new MapEntry<>("Φ.app.right.α0", "v🌵y"),
                new MapEntry<>("Φ.box.inc.φ.α0", "v🌵b")
            )
        );
        MatcherAssert.assertThat(
            "the specialized method lost its parent or bypassed an override",
            new ListOf<>(
                String.join(
                    " ", new XMLDocument(home.resolve("4-patched/app.xmir"))
                        .xpath("//o[starts-with(@base,'Φ.box')]/@base")
                ),
                Files.readString(
                    home.resolve("3-atoms/org/eolang/EObox$EOs$u01F3351$EOinc$EOφ.java")
                )
            ),
            Matchers.contains(
                Matchers.equalTo("Φ.box.s🌵1 Φ.box Φ.box"),
                Matchers.containsString("take(\"ρ\").take(\"v🌵val\")")
            )
        );
    }

    @Test
    void keepsTheReceiverWhenSpecializingAMethod(@Mktmp final Path temp) throws IOException {
        final Path home = this.lower(
            temp,
            new MapOf<>(
                new MapEntry<>(
                    "number.eo", String.join(
                        System.lineSeparator(), "[@] > number", "  [] > plus /Q.number",
                        "    ? > ^", "    ? > b /Q.number", "  [^num x] > sum",
                        "    x.plus num > @", ""
                    )
                ),
                new MapEntry<>(
                    "five.eo", String.join(
                        System.lineSeparator(), "[] > five", "  5 > @", "  [^ b] > plus",
                        "    100 > @", "  [^ x] > sum", "    71 > @", ""
                    )
                ),
                new MapEntry<>(
                    "app.eo", String.join(
                        System.lineSeparator(), "[] > app", "  7.sum 3 > first",
                        "  9 > nine", "  nine.sum five > second", "  five.sum 2 > third",
                        "  choose 8 > left", "  choose five > right", "  [y] > choose",
                        "    y.sum 1 > result", ""
                    )
                ),
                new MapEntry<>("bytes.eo", String.format("[@] > bytes%n"))
            ),
            new MapOf<>(
                new MapEntry<>("Φ.number.sum.φ.α0", "v🌵b"),
                new MapEntry<>("Φ.app.first.α0", "v🌵x"),
                new MapEntry<>("Φ.app.second.α0", "v🌵x"),
                new MapEntry<>("Φ.app.third.α0", "v🌵x"),
                new MapEntry<>("Φ.app.left.α0", "v🌵y"),
                new MapEntry<>("Φ.app.right.α0", "v🌵y"),
                new MapEntry<>("Φ.app.choose.result.α0", "v🌵x")
            )
        );
        final XMLDocument app = new XMLDocument(home.resolve("4-patched/app.xmir"));
        final Path atoms = home.resolve("3-atoms/org/eolang");
        MatcherAssert.assertThat(
            "the specialized dispatch lost its receiver or bypassed an override",
            new ListOf<>(
                String.join(" ", app.xpath("//o[contains(@base, 'sum')]/@base")),
                Files.readString(atoms.resolve("EOnumber$EOs$u01F335sum_1$EOφ.java")),
                Files.readString(atoms.resolve("EOnumber$EOs$u01F335sum_2$EOφ.java"))
            ),
            Matchers.contains(
                Matchers.equalTo(".s🌵sum-1 ξ.nine.s🌵sum-2 Φ.five.sum ξ.v🌵y.sum"),
                Matchers.containsString("this.take(\"ρ\").take(\"ρ\")"),
                Matchers.containsString("100.0d")
            )
        );
    }

    @Test
    void specializesEachKnownReceiverThroughTheForwardingCall(@Mktmp final Path temp)
        throws IOException {
        final Path home = this.lower(
            temp,
            new MapOf<>(
                new MapEntry<>("foo.eo", String.format("[x] > foo%n  x.plus 1 > @%n")),
                new MapEntry<>("forward.eo", String.format("[y] > forward%n  foo y > @%n")),
                new MapEntry<>(
                    "five.eo", String.format("[] > five%n  5 > @%n  [^ b] > plus%n    100 > @%n")
                ),
                new MapEntry<>(
                    "app.eo", String.join(
                        System.lineSeparator(), "[] > app", "  forward 5 > first",
                        "  forward five > second", ""
                    )
                ),
                new MapEntry<>(
                    "number.eo", String.join(
                        System.lineSeparator(), "[@] > number", "  [] > plus /Q.number",
                        "    ? > ^", "    ? > b /Q.number", ""
                    )
                ),
                new MapEntry<>("bytes.eo", String.format("[@] > bytes%n"))
            ),
            new MapOf<>(
                new MapEntry<>("Φ.app.first.α0", "v🌵y"),
                new MapEntry<>("Φ.app.second.α0", "v🌵y"),
                new MapEntry<>("Φ.forward.φ.α0", "v🌵x"),
                new MapEntry<>("Φ.foo.φ.α0", "v🌵b")
            )
        );
        final Path atoms = home.resolve("3-atoms/org/eolang");
        MatcherAssert.assertThat(
            "the calls did not reach distinct additions and overrides",
            new ListOf<>(
                String.join(
                    " ", new XMLDocument(home.resolve("4-patched/app.xmir")).xpath("/object/o/o/@base")
                ),
                Files.readString(atoms.resolve("EOfoo$EOs$u01F3351$EOφ.java")),
                Files.readString(atoms.resolve("EOfoo$EOs$u01F3352$EOφ.java"))
            ),
            Matchers.contains(
                Matchers.equalTo("Φ.forward.s🌵1 Φ.forward.s🌵2"),
                Matchers.containsString(" + 1.0d"),
                Matchers.containsString("100.0d")
            )
        );
    }

    @Test
    void keepsIndependentDispatchesAndSharesReadsOfOneBinding(@Mktmp final Path temp)
        throws IOException {
        final String body = String.join(
            System.lineSeparator(), "[] > %s", "  2.plus 3 > x", "  x.neg > first",
            "  x.neg > second", "  first.plus %s > @", ""
        );
        final Path home = this.lower(
            temp,
            new MapOf<>(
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
                        System.lineSeparator(), "[@] > number", "  [] > plus /Q.number",
                        "    ? > ^",
                        "    ? > b /Q.number", "  [] > times /Q.number", "    ? > ^",
                        "    ? > b /Q.number", ""
                    )
                ),
                new MapEntry<>(
                    "neg.eo", String.format("+package number%n%n[^num] > neg%n  num.times -1 > @%n")
                ),
                new MapEntry<>("bytes.eo", String.format("[@] > bytes%n"))
            ),
            new MapOf<>(
                new MapEntry<>("Φ.probe.x.α0", "v🌵b"),
                new MapEntry<>("Φ.probe.φ.α0", "v🌵b"),
                new MapEntry<>("Φ.control.x.α0", "v🌵b"),
                new MapEntry<>("Φ.control.φ.α0", "v🌵b"),
                new MapEntry<>("Φ.holder.result.α0", "v🌵b"),
                new MapEntry<>("Φ.holder.child.φ.α0", "v🌵b"),
                new MapEntry<>("Φ.number.neg.φ.α0", "v🌵b")
            )
        );
        final Path atoms = home.resolve("3-atoms/org/eolang");
        final String control = Files.readString(atoms.resolve("EOcontrol$EOφ.java"));
        MatcherAssert.assertThat(
            "independent dispatches must stay separate and repeated reads must share a computation",
            new ListOf<>(
                Files.exists(atoms.resolve("EOprobe$EOφ.java")),
                Files.readAllLines(home.resolve("patched.tsv")).contains("probe.xmir"),
                Files.exists(atoms.resolve("EOholder$EOchild$EOφ.java")),
                control.lines()
                    .filter(line -> line.contains("2.0d + 3.0d"))
                    .count(),
                control.lines()
                    .filter(line -> line.contains("final double ") && line.contains(" = -"))
                    .count()
            ),
            Matchers.is(new ListOf<>(false, false, true, 1L, 1L))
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
                    "world.phi", "atoms.yaml", "versions.xml", "rendered.tsv", "patched.tsv",
                    "summary.xml", "1-planting", "2-protocols", "3-atoms", "4-patched", ".seqdir.lock"
                )
            );
        }
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void reportsAtomsTimeoutsAndSkippedFormations(@Mktmp final Path temp) throws IOException {
        final Map<String, String> programs = new MapOf<>(
            new MapEntry<>("quick.eo", String.format("[] > quick%n  42 > @%n")),
            new MapEntry<>("slow.eo", String.format("[] > slow%n  7 > @%n")),
            new MapEntry<>("empty.eo", String.format("[] > empty%n")),
            new MapEntry<>("stuck.eo", String.format("[] > stuck%n  8 > @%n")),
            new MapEntry<>("outside.eo", String.format("[] > outside%n  11 > @%n")),
            new MapEntry<>(
                "opaque.eo", String.format("[sample] > opaque%n  sample.metrics.load.plus 17 > @%n")
            )
        );
        final Path home = temp.resolve("home");
        final Collection<Path> sources = new ArrayList<>(programs.size());
        for (final Map.Entry<String, String> program : programs.entrySet()) {
            sources.add(
                Files.writeString(
                    temp.resolve(program.getKey().replace(".eo", ".xmir")),
                    new FixtureSyntax(program.getValue()).parsed().toString()
                )
            );
        }
        new Lowering(
            sources, new Inferred(temp.resolve("engine"), programs).value(),
            home, LoweringTest.binary(
                temp,
                """
                for a; do case $a in --protocol=*) file="${a#--protocol=}";; esac; done
                case $file in
                *slow*) echo '<protocol><timeout limit="13" at="Φ.slow"/></protocol>';;
                *stuck*) echo '<protocol><dataize><opaque symbol="𝜎7"/></dataize></protocol>';;
                *)
                    echo '<protocol><dataize>'
                    echo '<dataized>40-45-00-00-00-00-00-00</dataized></dataize></protocol>';;
                esac > "$file"
                """
            ),
            "7.2.19", new GlobalCache.GcFresh(), new Scope(".*", "Φ\\.outside"), 19, 3,
            Duration.ofSeconds(13L), false
        ).exec();
        final XMLDocument summary = new XMLDocument(home.resolve("summary.xml"));
        MatcherAssert.assertThat(
            String.format(
                "the lowering report must describe every outcome, but it doesnt:%n%s", summary
            ),
            summary.xpath(
                """
                count(/summary[@phino='7.2.19'][@budget='13'][@msec>=0]
                    [entries[@total='4'][@atoms='1'][@taints='3']]
                    [skipped[@bodiless='1'][@opaque='1']]
                    [entry[@number][@loc='Φ.quick'][@status='atom'][@msec>=0]]
                    [entry[@number][@loc='Φ.slow'][@status='taint'][@reason='timeout']
                        [@msec>=0][contains(.,'ran out')]]
                    [entry[@loc='Φ.stuck'][@status='taint'][@reason='stuck']]
                    [entry[@loc='Φ.outside'][@status='taint'][@reason='out-of-scope'][@msec=0]]
                    [formation[@loc='Φ.opaque'][@status='skipped'][@reason='opaque']]
                    [formation[@loc='Φ.empty'][@status='skipped'][@reason='bodiless']])
                """
            ),
            Matchers.contains("1")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void removesStaleReportsOnFailure(@Mktmp final Path temp) throws IOException {
        final Path home = Files.createDirectory(temp.resolve("home"));
        Files.writeString(home.resolve("summary.xml"), "<summary/>");
        MatcherAssert.assertThat(
            "a failed lowering must remove the stale summary, but it didnt",
            new ListOf<>(
                Assertions.assertThrows(
                    IllegalStateException.class,
                    () -> new Lowering(
                        new ListOf<>(), LoweringTest.tables(temp), home, LoweringTest.binary(temp),
                        "7.2.20", new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 17, 3,
                        Duration.ofSeconds(11L), false
                    ).exec(),
                    "a mismatched phino version must fail the lowering"
                ).getMessage().contains("7.2.20"),
                Files.exists(home.resolve("summary.xml"))
            ),
            Matchers.contains(true, false)
        );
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

    private Path lower(
        final Path temp, final Map<String, String> programs, final Map<String, String> names
    ) throws IOException {
        final Path home = temp.resolve("lowering");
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
        final Lowering lowering = new Lowering(
            sources, new Inferred(temp.resolve("engine"), programs).value(), home,
            "phino", "0.0.188", new GlobalCache.GcFresh(), new Scope(".*", "(?!)"), 32, 2,
            Duration.ofMinutes(1L), false
        );
        Assumptions.assumeTrue(
            lowering.available() && "0.0.188".equals(new Phino("phino", "0.0.188").version()),
            "the pinned phino is not available"
        );
        lowering.exec();
        return home;
    }

    private static String binary(final Path temp) throws IOException {
        return LoweringTest.binary(temp, ":");
    }

    private static String binary(final Path temp, final String morph) throws IOException {
        final Path made = temp.resolve("phino");
        Files.write(
            made,
            new ListOf<>(
                "#!/bin/sh",
                "case $1 in --pin=*) shift;; esac",
                "case $1 in",
                "--version) echo 7.2.19;;",
                "merge) while [ $# -gt 0 ]; do [ \"$1\" = --target ] && : > \"$2\"; shift; done;;",
                "dataize)",
                morph,
                ";;",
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
