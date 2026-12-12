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
import org.cactoos.list.ListOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Ordered}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class OrderedTest {

    @Test
    void putsTheStubsFirstEachAfterTheStubsItFires(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a stub must come after the stub its protocol fires, but it didnt",
            new ListOf<>(
                new Ordered(
                    OrderedTest.stubs(
                        temp,
                        "L_number_cosine\tΦ.number.cosine",
                        "L_number_floor\tΦ.number.floor",
                        "L_number_minus\tΦ.number.minus"
                    ),
                    OrderedTest.fired(
                        temp,
                        "Φ.number.cosine", "<evaluate λ=\"L_number_floor\"/>",
                        "Φ.number.floor", "<evaluate λ=\"L_number_minus\"/><evaluate λ=\"L_fork\"/>",
                        "Φ.number.minus", "<evaluate λ=\"L_number_plus\"/>"
                    ),
                    new ListOf<>(
                        "3\tΦ.app.used", "7\tΦ.number.cosine",
                        "8\tΦ.number.floor", "9\tΦ.number.minus"
                    )
                )
            ),
            Matchers.contains(
                "9\tΦ.number.minus", "8\tΦ.number.floor",
                "7\tΦ.number.cosine", "3\tΦ.app.used"
            )
        );
    }

    @Test
    void keepsEveryStubOfACycle(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "two stubs that fire one another must both come, but some did not",
            new ListOf<>(
                new Ordered(
                    OrderedTest.stubs(temp, "L_bool_or\tΦ.bool.or", "L_bool_and\tΦ.bool.and"),
                    OrderedTest.fired(
                        temp,
                        "Φ.bool.or", "<evaluate λ=\"L_bool_and\"/>",
                        "Φ.bool.and", "<evaluate λ=\"L_bool_or\"/>"
                    ),
                    new ListOf<>("4\tΦ.bool.or", "5\tΦ.bool.and")
                )
            ),
            Matchers.contains("5\tΦ.bool.and", "4\tΦ.bool.or")
        );
    }

    private static Path stubs(final Path temp, final String... stubs) throws IOException {
        final StringBuilder text = new StringBuilder(0);
        for (final String stub : stubs) {
            text.append(String.format("%s\t%s\tρ:number%n", stub, stub.split("\t", -1)[1]));
        }
        Files.write(temp.resolve("stubs.tsv"), text.toString().getBytes(StandardCharsets.UTF_8));
        return temp.resolve("stubs.tsv");
    }

    private static Path fired(final Path temp, final String... pairs) throws IOException {
        final Path protocols = temp.resolve("5-protocols");
        for (int idx = 0; idx < pairs.length; idx += 2) {
            final Path protocol = protocols.resolve(new Locator(pairs[idx]).protocol());
            Files.createDirectories(protocol.getParent());
            Files.write(
                protocol,
                String.format("<protocol><dataize>%s</dataize></protocol>", pairs[idx + 1])
                    .getBytes(StandardCharsets.UTF_8)
            );
        }
        return protocols;
    }
}
