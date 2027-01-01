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
import org.eolang.cache.Saved;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Transpiling}, when every object becomes a class of its own.
 *
 * @since 0.77
 */
@ExtendWith(MktmpResolver.class)
final class TranspilingTest {

    @Test
    void makesClassesOfObjectsAndOfWhatIsAroundThem(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "Q, the directories without an object and the objects are not all the classes there are",
            TranspilingTest.generated(
                TranspilingTest.transpiled(TranspilingTest.zoo(new FakeMaven(temp)))
            ),
            Matchers.contains(
                "EOdoor.java", "EOzoo$EObig_cats$EOlion.java", "EOzoo$EObig_cats.java",
                "EOzoo.java", "Q.java"
            )
        );
    }

    @Test
    void makesNoQUnlessAsked(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the old runtime knows nothing about Q, but it was written",
            TranspilingTest.generated(
                TranspilingTest.zoo(new FakeMaven(temp))
                    .execute(MjParse.class)
                    .execute(MjTranspile.class)
            ),
            Matchers.not(Matchers.hasItem("Q.java"))
        );
    }

    @Test
    void keepsAllClassesInSecondRun(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = TranspilingTest.transpiled(
            TranspilingTest.zoo(new FakeMaven(temp))
        );
        final List<String> before = TranspilingTest.generated(maven);
        MatcherAssert.assertThat(
            "the second run lost a class that the first one made",
            TranspilingTest.generated(TranspilingTest.transpiled(maven)),
            Matchers.equalTo(before)
        );
    }

    @Test
    void leavesQAloneWhenNothingChanged(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = TranspilingTest.transpiled(
            TranspilingTest.zoo(new FakeMaven(temp))
        );
        final Path root = maven.generatedPath().resolve("org/eolang/Q.java");
        Assumptions.assumeTrue(
            root.toFile().setLastModified(0L),
            "The filesystem refused to change the time of the file, cannot tell if it was rewritten"
        );
        TranspilingTest.transpiled(maven);
        MatcherAssert.assertThat(
            "Q was rewritten though its objects are the same, so javac has to compile all again",
            root.toFile().lastModified(),
            Matchers.equalTo(0L)
        );
    }

    @Test
    void forgetsObjectThatIsGone(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = TranspilingTest.withoutLion(temp);
        MatcherAssert.assertThat(
            "the class of an object that is gone, or of its directory, was not deleted",
            TranspilingTest.generated(maven),
            Matchers.contains("EOdoor.java", "Q.java")
        );
    }

    @Test
    void forgetsObjectThatIsGoneInsideQ(@Mktmp final Path temp) throws IOException {
        final FakeMaven maven = TranspilingTest.withoutLion(temp);
        MatcherAssert.assertThat(
            "Q still knows an object that is gone",
            TranspilingTest.java(maven, "Q"),
            Matchers.not(Matchers.containsString("\"zoo\""))
        );
    }

    @Test
    void makesSameQInAnyOrderOfFiles(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "Q depends on the order of files, while threads take them in any order",
            TranspilingTest.java(
                TranspilingTest.transpiled(
                    TranspilingTest.zoo(
                        new FakeMaven(temp.resolve("first"))
                            .withProgram("door > exit", "exit", "exit.eo")
                    )
                ),
                "Q"
            ),
            Matchers.equalTo(
                TranspilingTest.java(
                    TranspilingTest.transpiled(
                        TranspilingTest.zoo(new FakeMaven(temp.resolve("second")))
                            .withProgram("door > exit", "exit", "exit.eo")
                    ),
                    "Q"
                )
            )
        );
    }

    @Test
    void givesNamesOfTheirOwnToClassesOfDifferentFiles(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "objects without names from two files must not share a class",
            TranspilingTest.generated(
                TranspilingTest.transpiled(
                    new FakeMaven(temp)
                        .withProgram(
                            String.format("door > front%n  [x]%n    x > @"), "front", "front.eo"
                        )
                        .withProgram(
                            String.format("door > rear%n  [y]%n    y > @"), "rear", "rear.eo"
                        )
                )
            ),
            Matchers.contains("EOfront$arg0.java", "EOrear$arg0.java", "Q.java")
        );
    }

    @Test
    void putsObjectIntoClassOfObjectWithNameOfItsDirectory(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "an object from the directory of another object is not a part of it",
            TranspilingTest.java(
                TranspilingTest.transpiled(
                    new FakeMaven(temp)
                        .withProgram("[] > house", "house", "house.eo")
                        .withProgram(
                            String.format("+package house%n%n[^] > roof"),
                            "house.roof", "house/roof.eo"
                        )
                ),
                "EOhouse"
            ),
            Matchers.containsString("case \"roof\" -> new EOhouse$EOroof(this);")
        );
    }

    @Test
    void writesAllOfAtomButItsBody(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the class of an atom must be there, and its body must be left to a person",
            TranspilingTest.generated(TranspilingTest.transpiled(TranspilingTest.atom(temp))),
            Matchers.contains("EOtick.java", "Q.java")
        );
    }

    @Test
    void callsBodyOfAtom(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the class of an atom does not call the body that a person wrote",
            TranspilingTest.java(
                TranspilingTest.transpiled(TranspilingTest.atom(temp)), "EOtick"
            ),
            Matchers.containsString("Executed.phi(this, EOtickλ::lambda)")
        );
    }

    @Test
    void leavesBodyOfAtomAlone(@Mktmp final Path temp) throws IOException {
        final Path body = temp.resolve("src/main/java/org/eolang/EOtickλ.java");
        new Saved("final class EOtickλ {}", body).value();
        TranspilingTest.transpiled(TranspilingTest.transpiled(TranspilingTest.atom(temp)));
        MatcherAssert.assertThat(
            "the body of an atom, which a person wrote, was deleted or changed",
            Files.readString(body),
            Matchers.equalTo("final class EOtickλ {}")
        );
    }

    @Test
    void readsNoTablesOfInference(@Mktmp final Path temp) throws IOException {
        final Path tables = Files.createDirectories(temp.resolve("tables"));
        Files.writeString(tables.resolve("answers.xml"), "<answers><broken></answers>");
        MatcherAssert.assertThat(
            "a table that no sheet needs must not be read, and a broken one must not matter",
            TranspilingTest.generated(
                TranspilingTest.transpiled(
                    TranspilingTest.zoo(new FakeMaven(temp).with("tables", tables.toFile()))
                )
            ),
            Matchers.hasItem("Q.java")
        );
    }

    private static FakeMaven transpiled(final FakeMaven maven) throws IOException {
        return maven.with("apart", true).execute(MjParse.class).execute(MjTranspile.class);
    }

    private static FakeMaven zoo(final FakeMaven maven) throws IOException {
        return maven
            .withProgram(
                String.format("+package zoo.big-cats%n%n[] > lion"),
                "zoo.big-cats.lion", "zoo/big-cats/lion.eo"
            )
            .withProgram("[] > door", "door", "door.eo");
    }

    private static FakeMaven withoutLion(final Path temp) throws IOException {
        final FakeMaven maven = TranspilingTest.transpiled(
            TranspilingTest.zoo(new FakeMaven(temp))
        );
        Files.delete(maven.foreignPath());
        Catalogs.INSTANCE.drop(maven.foreignPath());
        return TranspilingTest.transpiled(maven.withProgram("[] > door", "door", "door.eo"));
    }

    private static FakeMaven atom(final Path temp) throws IOException {
        return new FakeMaven(temp).withProgram("[] > tick /number", "tick", "tick.eo");
    }

    private static String java(final FakeMaven maven, final String name) throws IOException {
        return Files.readString(
            maven.generatedPath().resolve(String.format("org/eolang/%s.java", name))
        );
    }

    private static List<String> generated(final FakeMaven maven) throws IOException {
        try (Stream<Path> walk = Files.walk(maven.generatedPath())) {
            return walk.filter(Files::isRegularFile)
                .map(path -> path.getFileName().toString())
                .sorted()
                .collect(Collectors.toList());
        }
    }
}
