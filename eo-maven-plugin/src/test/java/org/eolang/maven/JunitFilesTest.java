/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.cactoos.text.TextOf;
import org.eolang.cache.Saved;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link JunitFiles}.
 *
 * @since 0.77
 */
@ExtendWith(MktmpResolver.class)
final class JunitFilesTest {

    @Test
    void savesClassesThatOnlyTestsNeed(@Mktmp final Path temp) throws IOException {
        new JunitFiles(temp).save(JunitFilesTest.barn(temp));
        MatcherAssert.assertThat(
            "the classes of tests are not exactly the ones that were saved",
            JunitFilesTest.saved(temp),
            Matchers.contains("EObarn$pαcan_open.java", "TestEObarn.java")
        );
    }

    @Test
    void leavesClassAloneWhenNothingChanged(@Mktmp final Path temp) throws IOException {
        final Path xmir = JunitFilesTest.barn(temp);
        new JunitFiles(temp).save(xmir);
        final Path test = temp.resolve("org/eolang/TestEObarn.java");
        Assumptions.assumeTrue(
            test.toFile().setLastModified(0L),
            "The filesystem refused to change the time of the file, cannot tell if it was rewritten"
        );
        new JunitFiles(temp).save(xmir);
        MatcherAssert.assertThat(
            "the test is the same as before, but it was rewritten, so javac has to compile it again",
            test.toFile().lastModified(),
            Matchers.equalTo(0L)
        );
    }

    @Test
    void givesAnotherNameWhenPersonHasThisOne(@Mktmp final Path temp) throws IOException {
        JunitFilesTest.besideHandwritten(temp);
        MatcherAssert.assertThat(
            "two classes with one name cannot be compiled, and one of them a person wrote",
            new TextOf(
                temp.resolve("generated/org/eolang/TestAtomEObarn.java")
            ).toString(),
            Matchers.equalTo("final class TestAtomEObarn { TestAtomEObarn() {} }")
        );
    }

    @Test
    void writesNothingUnderNameThatPersonHas(@Mktmp final Path temp) throws IOException {
        JunitFilesTest.besideHandwritten(temp);
        MatcherAssert.assertThat(
            "a person wrote a class with this name, and there must not be another one",
            JunitFilesTest.saved(temp.resolve("generated")),
            Matchers.not(Matchers.hasItem("TestEObarn.java"))
        );
    }

    @Test
    void takesItsOwnFilesForNobodyElse(@Mktmp final Path temp) throws IOException {
        final Path xmir = JunitFilesTest.barn(temp);
        new JunitFiles(temp, temp.resolve("../").resolve(temp.getFileName())).save(xmir);
        new JunitFiles(temp, temp.resolve("../").resolve(temp.getFileName())).save(xmir);
        MatcherAssert.assertThat(
            "a file of the previous build is not written by a person, so the name must be the same",
            JunitFilesTest.saved(temp),
            Matchers.hasItem("TestEObarn.java")
        );
    }

    @Test
    void refusesTwoObjectsWithOneClass(@Mktmp final Path temp) throws IOException {
        final JunitFiles files = new JunitFiles(temp);
        files.save(JunitFilesTest.barn(temp));
        MatcherAssert.assertThat(
            "the tests of one of two objects would disappear, but nobody says which class it is",
            Assertions.assertThrows(
                IllegalStateException.class,
                () -> files.save(JunitFilesTest.barn(temp)),
                "two objects have one class for their tests, and nobody refused it"
            ).getMessage(),
            Matchers.containsString("TestEObarn")
        );
    }

    @Test
    void deletesWhatThisBuildDidntSave(@Mktmp final Path temp) throws IOException {
        for (final String name : List.of("TestEOgone", "TestAtomEOgone", "EOgone$pαcan_be")) {
            new Saved("old", temp.resolve(String.format("org/eolang/%s.java", name))).value();
        }
        final JunitFiles files = new JunitFiles(temp);
        files.save(JunitFilesTest.barn(temp));
        files.removeStale();
        MatcherAssert.assertThat(
            "the tests of an object that is gone must not stay, and the others must",
            JunitFilesTest.saved(temp),
            Matchers.contains("EObarn$pαcan_open.java", "TestEObarn.java")
        );
    }

    @Test
    void leavesFilesOfOthersAlone(@Mktmp final Path temp) throws IOException {
        for (final String name : List.of(
            "org/eolang/TestBarn.java", "org/eolang/Barn.java", "org/eolang/EObarn.txt",
            "org/eolang/inner/TestEObarn.java", "com/TestEObarn.java"
        )) {
            new Saved("mine", temp.resolve(name)).value();
        }
        new JunitFiles(temp).removeStale();
        MatcherAssert.assertThat(
            "a file that somebody else put there was deleted",
            JunitFilesTest.saved(temp),
            Matchers.contains(
                "Barn.java", "EObarn.txt", "TestBarn.java", "TestEObarn.java", "TestEObarn.java"
            )
        );
    }

    @Test
    void deletesNothingWhenThereIsNoDirectory(@Mktmp final Path temp) throws IOException {
        final Path home = temp.resolve("absent");
        new JunitFiles(home).removeStale();
        MatcherAssert.assertThat(
            "there were no tests at all, but a directory for them appeared",
            Files.exists(home),
            Matchers.equalTo(false)
        );
    }

    private static void besideHandwritten(final Path temp) throws IOException {
        final Path person = temp.resolve("src/test/java");
        new Saved("mine", person.resolve("org/eolang/TestEObarn.java")).value();
        new JunitFiles(temp.resolve("generated"), person).save(JunitFilesTest.barn(temp));
    }

    private static Path barn(final Path temp) throws IOException {
        return new Saved(
            String.join(
                "",
                "<object>",
                "<class java-name='org.eolang.TestEObarn' for='tests'>",
                "<java>final class TestEObarn { TestEObarn() {} }</java></class>",
                "<class java-name='org.eolang.EObarn' for='program'>",
                "<java>final class EObarn {}</java></class>",
                "<class java-name='org.eolang.EObarn$pαcan_open' for='tests'>",
                "<java>final class EObarn$pαcan_open {}</java></class>",
                "</object>"
            ),
            temp.resolve("barn.xmir")
        ).value();
    }

    private static List<String> saved(final Path home) throws IOException {
        try (Stream<Path> walk = Files.walk(home)) {
            return walk.filter(Files::isRegularFile)
                .map(path -> path.getFileName().toString())
                .filter(name -> !name.endsWith(".xmir"))
                .sorted()
                .collect(Collectors.toList());
        }
    }
}
