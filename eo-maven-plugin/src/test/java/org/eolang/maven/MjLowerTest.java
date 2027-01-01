/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.jcabi.xml.XMLDocument;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import io.github.sekator778.seqdir.Seqdir;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.SecureRandom;
import java.util.ArrayList;
import java.util.Collection;
import java.util.stream.Stream;
import org.apache.maven.plugin.testing.stubs.MavenProjectStub;
import org.cactoos.list.ListOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.hamcrest.io.FileMatchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link MjLower}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class MjLowerTest {

    @Test
    void repointsOnlyThePatchedPackage(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = new FakeMaven(temp);
        for (final String pkg : new ListOf<>("foo", "bar")) {
            maven.withProgram(
                String.format("+package %s%n%n[] > app%n  42 > @%n", pkg),
                String.format("%s.app", pkg), String.format("%s/app.eo", pkg)
            );
        }
        maven.execute(MjParse.class);
        final Path patched = new Seqdir(temp, 1).dirs().once("patched");
        Files.writeString(temp.resolve("patched.tsv"), "foo/app.xmir\n");
        try (TjsForeign tojos = maven.foreignTojos()) {
            final Path original = tojos.find("bar.app").xmir();
            for (final String pkg : new ListOf<>("foo", "bar")) {
                Files.copy(
                    tojos.find(String.format("%s.app", pkg)).xmir(),
                    Files.createDirectories(patched.resolve(pkg)).resolve("app.xmir")
                );
            }
            MjLower.repoint(tojos, temp);
            MatcherAssert.assertThat(
                "the fresh copy must be selected", tojos.find("foo.app").xmir(),
                Matchers.equalTo(patched.resolve("foo/app.xmir"))
            );
            MatcherAssert.assertThat(
                "the stale copy must be ignored", tojos.find("bar.app").xmir(),
                Matchers.equalTo(original)
            );
        }
    }

    @Test
    void doesNothingWhenDisabled(@Mktmp final Path temp) throws IOException {
        new FakeMaven(temp)
            .with("bypass", true)
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "a disabled goal must leave no folder behind, but it made one",
            temp.resolve("target").toFile(),
            Matchers.not(FileMatchers.anExistingDirectory())
        );
    }

    @Test
    void failsWhenTheBinaryIsMissing(@Mktmp final Path temp) {
        MatcherAssert.assertThat(
            "the failure must name the version the lowering is pinned to, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp)
                    .with("bypass", false)
                    .with("optional", false)
                    .with("binary", temp.resolve("absent").toString())
                    .execute(MjLower.class),
                "a binary that is not there must fail the build"
            ).getCause().getCause().getMessage(),
            Matchers.containsString("0.0.184")
        );
    }

    @Test
    void skipsWhenTheBinaryIsMissingAndThatIsAllowed(@Mktmp final Path temp)
        throws IOException {
        new FakeMaven(temp)
            .with("bypass", false)
            .with("optional", true)
            .with("binary", temp.resolve("absent").toString())
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "a goal with no phino to run must skip and write nothing, but it wrote something",
            new Seqdir(temp.resolve("target"), 2).dirs().once("lowering").toFile().list(),
            Matchers.emptyArray()
        );
    }

    @Test
    void skipsMandatoryAtomsWhenTheMissingBinaryIsAllowed(@Mktmp final Path temp) {
        Assertions.assertDoesNotThrow(
            () -> new FakeMaven(temp)
                .with("bypass", false)
                .with("optional", true)
                .with("mandatory", new ListOf<>("gap"))
                .with("binary", temp.resolve("absent").toString())
                .execute(MjLower.class),
            "the goal didnt skip a mandatory atom without phino"
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void withholdsTheSummaryWhenMandatoryAtomsAreMissing(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "the goal must report the missing atoms and withhold the summary, but it didnt",
            new ListOf<>(
                Assertions.assertThrows(
                    IllegalStateException.class,
                    () -> MjLowerTest.inferred(temp)
                        .with("bypass", false)
                        .with("mandatory", new ListOf<>("first", "gap", "last"))
                        .with("binary", MjLowerTest.binary(temp, 0, MjLowerTest.rooted()))
                        .execute(MjLower.class),
                    "the goal didnt reject missing mandatory atoms"
                ).getCause().getCause().getMessage().endsWith("first, last"),
                Files.exists(
                    new Seqdir(temp.resolve("target"), 2).dirs().once("lowering")
                        .resolve("summary.xml")
                )
            ),
            Matchers.contains(true, false)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void publishesTheSummaryOnSuccess(@Mktmp final Path temp)
        throws IOException {
        final Path home = new Seqdir(temp.resolve("target"), 2).dirs().once("lowering");
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must publish a summary on success, but it didnt",
            Files.exists(home.resolve("summary.xml")),
            Matchers.is(true)
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void addsTheAtomsItRenderedToTheSourcesMavenCompiles(@Mktmp final Path temp)
        throws IOException {
        final MavenProjectStub project = new MavenProjectStub();
        project.setCompileSourceRoots(new ArrayList<>(0));
        MjLowerTest.inferred(temp)
            .with("project", project)
            .with("bypass", false)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand its atoms to javac as a source root, but it didnt",
            project.getCompileSourceRoots(),
            Matchers.hasItem(
                new Seqdir(temp.resolve("target"), 2).dirs().once("lowering")
                    .resolve("3-atoms")
                    .toAbsolutePath()
                    .toString()
            )
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsJavacTheAtomsUnderTheNumberAnEarlierBuildGaveThem(@Mktmp final Path temp)
        throws IOException {
        final Path atoms = Files.createDirectories(
            new Seqdir(temp.resolve("target"), 2).dirs().once("lowering").resolve("5-atoms")
        );
        final MavenProjectStub project = new MavenProjectStub();
        project.setCompileSourceRoots(new ArrayList<>(0));
        MjLowerTest.inferred(temp)
            .with("project", project)
            .with("bypass", false)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand javac the atoms where the lowering keeps them, but it didnt",
            project.getCompileSourceRoots(),
            Matchers.hasItem(atoms.toAbsolutePath().toString())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void pointsTheTranspilerAtTheSourceItPatched(@Mktmp final Path temp) throws IOException {
        final Path home = new Seqdir(temp.resolve("target"), 2).dirs().once("lowering");
        Files.createDirectories(home.resolve("9-patched"));
        MatcherAssert.assertThat(
            "the goal must hand the transpiler the source with the atom in it, but it didnt",
            MjLowerTest.inferred(temp)
                .with("bypass", false)
                .with("binary", MjLowerTest.binary(temp, 0, MjLowerTest.rooted()))
                    .execute(MjLower.class)
                .foreignTojos()
                .find("foo.x.main")
                .xmir(),
            Matchers.equalTo(
                home.resolve("9-patched/main.xmir").toAbsolutePath()
            )
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void ignoresTheCopyAnEarlierBuildPatched(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = MjLowerTest.inferred(temp);
        Files.write(
            Files.createDirectories(
                new Seqdir(temp.resolve("target"), 2).dirs().once("lowering").resolve("4-patched")
            ).resolve("main.xmir"),
            "<object/>".getBytes(StandardCharsets.UTF_8)
        );
        MatcherAssert.assertThat(
            "the goal must not hand the transpiler a copy it did not patch now, but it did",
            maven
                .with("bypass", false)
                .with("binary", MjLowerTest.binary(temp))
                    .execute(MjLower.class)
                .foreignTojos()
                .find("foo.x.main")
                .xmir(),
            Matchers.not(
                Matchers.equalTo(
                    new Seqdir(temp.resolve("target"), 2).dirs().once("lowering")
                        .resolve("4-patched/main.xmir")
                        .toAbsolutePath()
                )
            )
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void keepsTheProtocolOfARunOutOfTheBudgetItWasGiven(@Mktmp final Path temp)
        throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("budget", 1)
            .with("binary", MjLowerTest.binary(temp, 0, MjLowerTest.expired()))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "a run out of its budget must keep its protocol for study, but it doesnt",
            new Seqdir(temp.resolve("target"), 2).dirs().once("lowering")
                .resolve("2-protocols/gap.xml")
                .toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void savesTheMinutesOfEveryEntryWhenAsked(@Mktmp final Path temp) throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("minutes", true)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must save the minutes of an entry when asked, but it didnt",
            new Seqdir(
                new Seqdir(temp.resolve("target"), 2).dirs().find("lowering").orElseThrow(), 1
            ).dirs().find("minutes").orElseThrow()
                .resolve("gap.txt")
                .toFile(),
            FileMatchers.anExistingFile()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsTheTerseLayoutToTheAtomsItRenders(@Mktmp final Path temp) throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("terse", true)
            .with("binary", MjLowerTest.binary(temp, 0, MjLowerTest.rooted()))
            .execute(MjLower.class);
        final Collection<Path> made = new ArrayList<>(0);
        try (Stream<Path> all = Files.walk(MjLowerTest.atoms(temp))) {
            all.filter(path -> path.toString().endsWith(".java")).forEach(made::add);
        }
        final Collection<String> wide = new ArrayList<>(0);
        for (final Path atom : made) {
            if (Files.readString(atom, StandardCharsets.UTF_8).contains("/*")) {
                wide.add(String.format("%s carries comments", atom));
            }
            if (Files.readAllLines(atom, StandardCharsets.UTF_8).stream()
                .anyMatch(line -> line.startsWith("        "))) {
                wide.add(String.format("%s carries a line indented by eight spaces", atom));
            }
        }
        if (made.isEmpty()) {
            wide.add("no atom was rendered at all");
        }
        MatcherAssert.assertThat(
            "atoms of a terse run must carry neither comments nor wide lines, but some do",
            wide,
            Matchers.empty()
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsNoEntryTheFilterOfTheIncludedDoesntMatch(@Mktmp final Path temp)
        throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("only", "Φ\\.gapped")
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must not morph an entry that its filter doesnt include, but it did",
            temp.resolve("dataize.txt").toFile(),
            Matchers.not(FileMatchers.anExistingFile())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void morphsNoEntryTheFilterOfTheExcludedMatches(@Mktmp final Path temp)
        throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("never", ".*gap")
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must not morph an entry that its filter excludes, but it did",
            temp.resolve("dataize.txt").toFile(),
            Matchers.not(FileMatchers.anExistingFile())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheNumberOfStepsItWasGiven(@Mktmp final Path temp) throws IOException {
        final int steps = new SecureRandom().nextInt(1000) + 1;
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("steps", steps)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand phino the number of steps it was given, but it didnt",
            Files.readString(temp.resolve("dataize.txt"), StandardCharsets.UTF_8),
            Matchers.containsString(String.format("--max-steps=%d", steps))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void pinsPhinoToTheVersionItWasGiven(@Mktmp final Path temp) throws IOException {
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("pin", "0.7.33")
            .with("binary", MjLowerTest.binary(temp, "0.7.33"))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must pin phino to the version it was given, but it didnt",
            Files.readString(temp.resolve("dataize.txt"), StandardCharsets.UTF_8),
            Matchers.startsWith("--pin=0.7.33 dataize ")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheLimitOfMemoryItWasGiven(@Mktmp final Path temp) throws IOException {
        final String memory = String.format("%dM", new SecureRandom().nextInt(900) + 100);
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("memory", memory)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand phino the limit of memory it was given, but it didnt",
            Files.readString(temp.resolve("dataize.txt"), StandardCharsets.UTF_8),
            Matchers.containsString(String.format("--max-memory=%s", memory))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheNumberOfLoopsItWasGiven(@Mktmp final Path temp) throws IOException {
        final int loops = new SecureRandom().nextInt(50) + 1;
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("loops", loops)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand phino the number of loops it was given, but it didnt",
            Files.readString(temp.resolve("dataize.txt"), StandardCharsets.UTF_8),
            Matchers.containsString(String.format("--max-loops=%d", loops))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void handsPhinoTheNumberOfFiringsItWasGiven(@Mktmp final Path temp) throws IOException {
        final int firings = new SecureRandom().nextInt(50) + 1;
        new FakeMaven(temp)
            .withProgram(String.format("[] > exact%n  71 > @%n"))
            .withProgram(String.format("[@] > bytes%n"))
            .withProgram(MjLowerTest.number())
            .execute(MjParse.class)
            .execute(MjInfer.class)
            .with("bypass", false)
            .with("loops", 2)
            .with("firings", firings)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must hand phino the number of firings it was given, but it didnt",
            Files.readString(temp.resolve("dataize.txt"), StandardCharsets.UTF_8),
            Matchers.containsString(String.format("--max-firings=%d", firings))
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void plantsTheEntriesOfTheProgramItCompiled(@Mktmp final Path temp) throws IOException {
        final Path home = new Seqdir(temp.resolve("target"), 2).dirs().once("lowering");
        MjLowerTest.inferred(temp)
            .with("bypass", false)
            .with("binary", MjLowerTest.binary(temp))
            .execute(MjLower.class);
        MatcherAssert.assertThat(
            "the goal must plant the formations of the program it compiled, but it didnt",
            new XMLDocument(home.resolve("entries.xmir")).xpath("//o[@name='e1']//o/@base"),
            Matchers.hasItem("Φ.gap")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void namesTheTablesItCannotFind(@Mktmp final Path temp) throws IOException {
        final Path absent = temp.resolve("nowhere");
        MatcherAssert.assertThat(
            "the failure must name the directory the tables are missing from, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp)
                    .with("bypass", false)
                    .with("binary", MjLowerTest.binary(temp))
                    .with("tables", absent.toFile())
                    .execute(MjLower.class),
                "tables that are not there must fail the build"
            ).getCause().getCause().getMessage(),
            Matchers.containsString(absent.toString())
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void failsWhenTheBinaryReportsAnotherVersion(@Mktmp final Path temp) throws IOException {
        final Path binary = temp.resolve("phino");
        Files.write(
            binary, new ListOf<>("#!/bin/sh", "echo 0.0.1")
        );
        Files.setPosixFilePermissions(
            binary, PosixFilePermissions.fromString("rwxr-xr-x")
        );
        MatcherAssert.assertThat(
            "the failure must name both the version found and the one pinned, but it doesnt",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> new FakeMaven(temp)
                    .with("bypass", false)
                    .with("binary", binary.toString())
                    .execute(MjLower.class),
                "a binary of another version must fail the build"
            ).getCause().getCause().getMessage(),
            Matchers.stringContainsInOrder("0.0.1", "0.0.184")
        );
    }

    // The directory where the lowering keeps the atoms it rendered.
    private static Path atoms(final Path temp) throws IOException {
        return new Seqdir(
            new Seqdir(temp.resolve("target"), 2).dirs().find("lowering").orElseThrow(), 1
        ).dirs().find("atoms").orElseThrow();
    }

    private static String binary(final Path temp) throws IOException {
        return MjLowerTest.binary(
            temp, 0, "<protocol><dataize/><msec>7</msec><firings>0</firings><fps>0</fps></protocol>"
        );
    }

    private static String binary(final Path temp, final String version) throws IOException {
        return MjLowerTest.binary(
            temp, 0,
            "<protocol><dataize/><msec>7</msec><firings>0</firings><fps>0</fps></protocol>",
            version
        );
    }

    private static String binary(final Path temp, final int code, final String protocol)
        throws IOException {
        return MjLowerTest.binary(temp, code, protocol, "0.0.184");
    }

    private static String binary(
        final Path temp, final int code, final String protocol, final String version
    ) throws IOException {
        final Path made = temp.resolve("phino");
        Files.write(
            made,
            new ListOf<>(
                "#!/bin/sh",
                "p=; case $1 in --pin=*) p=$1; shift;; esac",
                "case $1 in",
                String.format("--version) echo %s;;", version),
                "merge) while [ $# -gt 0 ]; do [ \"$1\" = --target ] && : > \"$2\"; shift; done;;",
                String.format(
                    String.join(
                        " ",
                        "dataize) echo \"$p $@\" >> '%1$s'; for a; do case $a in",
                        "--protocol=*) cp '%2$s' \"${a#--protocol=}\";;",
                        "--minutes=*) cp '%2$s' \"${a#--minutes=}\";;",
                        "esac; done; exit %3$d;;"
                    ),
                    temp.resolve("dataize.txt"),
                    Files.write(
                        temp.resolve("protocol.xml"), protocol.getBytes(StandardCharsets.UTF_8)
                    ),
                    code
                ),
                "esac"
            )
        );
        Files.setPosixFilePermissions(made, PosixFilePermissions.fromString("rwxr-xr-x"));
        return made.toString();
    }

    private static String expired() {
        return "<protocol><dataize><timeout limit=\"1\"/></dataize><msec>1000</msec></protocol>";
    }

    private static String rooted() {
        return String.join(
            "",
            "<protocol><dataize at='Φ.l🌵.e1'><evaluate λ='L_number_times'>",
            "<bind meta='𝛿1·2'>40-00-00-00-00-00-00-00</bind>",
            "<bind meta='𝛿2·2'>40-08-00-00-00-00-00-00</bind>",
            "<minted symbol='𝜎9'>40-00-00-00-00-00-00-00 40-08-00-00-00-00-00-00</minted>",
            "</evaluate>",
            "<manufactured meta='𝛿·0·1'>𝜎9</manufactured></dataize>",
            "<msec>13</msec><firings>1</firings><fps>153</fps></protocol>"
        );
    }

    private static FakeMaven inferred(final Path temp) throws IOException {
        return new FakeMaven(temp)
            .withProgram(String.format("[a b] > gap%n  a.plus b > @%n"))
            .withProgram(String.format("[] > app%n  gap 2 5 > used%n"))
            .withProgram(String.format("[@] > bytes%n"))
            .withProgram(MjLowerTest.number())
            .execute(MjParse.class)
            .execute(MjInfer.class);
    }

    private static String number() {
        return String.format(
            "[@] > number%n  [] > plus /Q.number%n    ? > ^%n    ? > b /Q.number%n"
        );
    }
}
