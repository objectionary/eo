/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.inference;

import com.jcabi.matchers.XhtmlMatchers;
import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.eolang.parser.EoSyntax;
import org.hamcrest.MatcherAssert;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Decorated}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class DecoratedTest {

    @Test
    void decoratesKindWithItsObject(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the kind must decorate the object made for it, but it doesnt",
            new Decorated(
                Files.writeString(
                    temp.resolve("decoratees.xml"),
                    "<decoratees><o loc='Φ.a🌵inf-3'><kind loc='Φ.rook.step'/></o></decoratees>"
                )
            ).apply(
                new EoSyntax(
                    String.join(System.lineSeparator(), "[] > rook", "  [] > step", "")
                ).parsed()
            ),
            XhtmlMatchers.hasXPath(
                "/object/o[@name='rook']/o[@name='step']/o[@name='φ' and @base='Φ.a🌵inf-3' and @loc='Φ.rook.step.φ']"
            )
        );
    }

    @Test
    void decoratesKindOnlyOnce(@Mktmp final Path temp) throws IOException {
        final Decorated decorated = new Decorated(
            Files.writeString(
                temp.resolve("decoratees.xml"),
                "<decoratees><o loc='Φ.a🌵inf-1'><kind loc='Φ.pawn'/></o></decoratees>"
            )
        );
        MatcherAssert.assertThat(
            "a kind decorated twice must still have one φ, but it doesnt",
            decorated.apply(
                decorated.apply(
                    new EoSyntax(String.join(System.lineSeparator(), "[] > pawn", "")).parsed()
                )
            ),
            XhtmlMatchers.hasXPath("/object/o[@name='pawn' and count(o[@name='φ'])=1]")
        );
    }

    @Test
    void makesObjectWithTerminatedNames(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the object made for the kinds must hold every name they share as T, but it doesnt",
            new Decorated(
                Files.writeString(
                    temp.resolve("decoratees.xml"),
                    String.join(
                        "",
                        "<decoratees><o loc='Φ.a🌵inf-2'>",
                        "<kind loc='Φ.king'/><kind loc='Φ.queen'/>",
                        "<attr name='move'/></o></decoratees>"
                    )
                )
            ).objects().get("Φ.a🌵inf-2"),
            XhtmlMatchers.hasXPath(
                "/object/o[@name='a🌵inf-2' and @loc='Φ.a🌵inf-2']/o[@name='move' and @base='⊥' and @loc='Φ.a🌵inf-2.move']"
            )
        );
    }
}
