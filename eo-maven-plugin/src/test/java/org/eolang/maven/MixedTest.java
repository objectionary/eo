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
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for {@link Mixed}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class MixedTest {

    @Test
    void namesTheKindsOfAVoidBoundToMoreThanOneObject(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a void bound to three kinds of objects must be named with all of them, but it wasnt",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"231\">",
                        "<set copies=\"228\"><is loc=\"Φ.number\"/></set>",
                        "<set copies=\"2\"><is loc=\"Φ.string.length\"/></set>",
                        "<set copies=\"1\"><terminator/><is loc=\"Φ.bytes\"/></set>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.contains(
                "The void Φ.number.minus.v🌵b is bound to 3 kinds of objects: Φ.bytes, Φ.number, Φ.string.length"
            )
        );
    }

    @Test
    void namesAVoidWhoseOnlySetHoldsTwoObjects(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a void whose one set holds two objects must be named, but it wasnt",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"7\">",
                        "<is loc=\"Φ.i64\"/><is loc=\"Φ.number\"/>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.contains(
                "The void Φ.number.minus.v🌵b is bound to 2 kinds of objects: Φ.i64, Φ.number"
            )
        );
    }

    @Test
    void skipsTheRhoOfAFormation(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the ρ of a formation must not be named, but it was",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.ρ\" copies=\"9\">",
                        "<set copies=\"5\"><is loc=\"Φ.number\"/></set>",
                        "<set copies=\"4\"><is loc=\"Φ.i16\"/></set>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.emptyIterable()
        );
    }

    @Test
    void skipsAVoidOfOneObjectBesideTerminatorsAndUnknowns(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a void of one object beside terminators and unknowns must not be named, but it was",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"13\">",
                        "<set copies=\"6\"><is loc=\"Φ.number\"/></set>",
                        "<set copies=\"4\"><terminator/></set>",
                        "<set copies=\"3\"><unknown kind=\"empty\"/><data/></set>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.emptyIterable()
        );
    }

    @Test
    void skipsWhatTheCopiesOfAVoidReduceTo(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the objects a void reduces to must not count as its kinds, but they did",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"11\">",
                        "<is loc=\"Φ.number.floor\"/>",
                        "<reduced copies=\"11\"><is loc=\"Φ.number\"/></reduced>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.emptyIterable()
        );
    }

    @ParameterizedTest
    @ValueSource(strings = {"Φ.bytes", "Φ.string", "Φ.number", "Φ.tuple"})
    void skipsAVoidWhoseLeastObjectIsDataOrATuple(final String least, @Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            String.format("a void whose least object is %s must not be named, but it was", least),
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"17\">",
                        String.format("<set copies=\"12\"><is loc=\"%s\"/></set>", least),
                        "<set copies=\"5\"><is loc=\"Φ.text.Ж\"/></set>",
                        String.format("<least loc=\"%s\"/>", least),
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.emptyIterable()
        );
    }

    @Test
    void namesAVoidWhoseLeastObjectIsNeitherDataNorATuple(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a void whose least object is neither data nor a tuple must be named, but it wasnt",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"8\">",
                        "<set copies=\"6\"><is loc=\"Φ.map.ctor\"/></set>",
                        "<set copies=\"2\"><is loc=\"Φ.map\"/></set>",
                        "<least loc=\"Φ.map.ctor\"/>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.contains(
                "The void Φ.number.minus.v🌵b is bound to 2 kinds of objects: Φ.map, Φ.map.ctor"
            )
        );
    }

    @Test
    void skipsAVoidBoundOnlyToLocalFormations(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a void bound only to local formations must not be named, but it was",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"9\">",
                        "<set copies=\"4\"><is loc=\"Φ.ярд.φ.α2\"/></set>",
                        "<set copies=\"3\"><is loc=\"Φ.stone.a🌵17-4\"/></set>",
                        "<set copies=\"2\"><is loc=\"Φ.stone.p🌵can-roll.failed\"/></set>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.emptyIterable()
        );
    }

    @Test
    void namesAVoidBoundToALocalFormationAndANamedObject(@Mktmp final Path temp)
        throws IOException {
        MatcherAssert.assertThat(
            "a void bound to a local formation and a named object must be named, but it wasnt",
            new Mixed(
                MixedTest.tables(
                    temp,
                    String.join(
                        "",
                        "<o loc=\"Φ.number.minus.v🌵b\" copies=\"6\">",
                        "<set copies=\"5\"><is loc=\"Φ.stone.a🌵17-4\"/></set>",
                        "<set copies=\"1\"><is loc=\"Φ.input.dead\"/></set>",
                        "</o>"
                    )
                )
            ).lines(),
            Matchers.contains(
                "The void Φ.number.minus.v🌵b is bound to 2 kinds of objects: Φ.input.dead, Φ.stone.a🌵17-4"
            )
        );
    }

    private static Path tables(final Path temp, final String row) throws IOException {
        Files.writeString(
            temp.resolve("facts.xml"),
            String.join(
                "",
                "<facts><objects><type id=\"Φ.number.minus\">",
                "<attr name=\"ρ\" rho=\"Φ.number\" type=\"Φ.number.minus.ρ\" void=\"true\"/>",
                String.format(
                    "<attr%n  name=\"v🌵b\"%n  type=\"Φ.number.minus.v🌵b\"%n  void=\"true\"/>"
                ),
                "<attr name=\"φ\" type=\"Φ.number.minus.φ\"/>",
                "</type></objects></facts>"
            )
        );
        Files.writeString(
            temp.resolve("answers.xml"),
            String.format(
                "<?xml version=\"1.0\" encoding=\"UTF-8\"?><answers>%s%s</answers>",
                "<o loc=\"Φ.number.minus.φ\" copies=\"2\"><is loc=\"Φ.i8\"/><is loc=\"Φ.u8\"/></o>",
                row
            )
        );
        return temp;
    }
}
