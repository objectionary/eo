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
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import org.cactoos.Scalar;
import org.cactoos.experimental.Threads;
import org.cactoos.iterable.Mapped;
import org.cactoos.list.ListOf;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Tests of the class {@link Uses}.
 *
 * @since 0.64.0
 */
@ExtendWith(MktmpResolver.class)
final class UsesTest {

    @Test
    void readsTheCopiesOfAnEarlierPlanting(@Mktmp final Path temp) throws IOException {
        Files.write(
            temp.resolve("entries.xmir"),
            "<object><o><o name='e3'><o base='Φ.qz'/></o></o></object>"
                .getBytes(StandardCharsets.UTF_8)
        );
        final Path copy = Files.createDirectories(temp.resolve("4-planting")).resolve("qz.xmir");
        Files.write(copy, "<object><o loc='Φ.qz'/></object>".getBytes(StandardCharsets.UTF_8));
        final String before = new Uses(temp).hash(3, "Φ.qz");
        Files.write(
            copy, "<object><o loc='Φ.qz' name='qz'/></object>".getBytes(StandardCharsets.UTF_8)
        );
        MatcherAssert.assertThat(
            "the hash must change when a copy of an earlier planting changes, but it doesnt",
            new Uses(temp).hash(3, "Φ.qz"),
            Matchers.not(Matchers.equalTo(before))
        );
    }

    @Test
    void changesTheHashWhenTheThrowChanges(@Mktmp final Path temp) throws IOException {
        final Path entries = temp.resolve("entries.xmir");
        final String xmir = String.join(
            "",
            "<object><o><o name='throw'><o name='λ'>%s</o></o>",
            "<o name='e7'><o base='Φ.qz'/></o></o></object>"
        );
        Files.write(entries, String.format(xmir, "L_throw").getBytes(StandardCharsets.UTF_8));
        final String before = new Uses(temp).hash(7, "Φ.qz");
        Files.write(entries, String.format(xmir, "L_fail").getBytes(StandardCharsets.UTF_8));
        MatcherAssert.assertThat(
            "the hash must change when the throw of the entries changes, but it doesnt",
            new Uses(temp).hash(7, "Φ.qz"),
            Matchers.not(Matchers.equalTo(before))
        );
    }

    @Test
    void changesTheHashWhenATerminatorOfAVoidAppears(@Mktmp final Path temp) throws IOException {
        final Path entries = temp.resolve("entries.xmir");
        final String xmir = String.join(
            "",
            "<object><o><o name='unset'><o name='%s'/></o>",
            "<o name='e7'><o base='Φ.qz'/></o></o></object>"
        );
        Files.write(entries, String.format(xmir, "v🌵cant").getBytes(StandardCharsets.UTF_8));
        final String before = new Uses(temp).hash(7, "Φ.qz");
        Files.write(entries, String.format(xmir, "v🌵nope").getBytes(StandardCharsets.UTF_8));
        MatcherAssert.assertThat(
            "the hash must change when the terminators of the unset voids change, but it doesnt",
            new Uses(temp).hash(7, "Φ.qz"),
            Matchers.not(Matchers.equalTo(before))
        );
    }

    @Test
    void givesEveryThreadTheHashItGetsAlone(@Mktmp final Path temp) throws IOException {
        final int count = 100;
        final Collection<String> rows = new ArrayList<>(count);
        final Collection<Integer> numbers = new ArrayList<>(count);
        final StringBuilder body = new StringBuilder(0);
        for (int idx = 0; idx < 20; ++idx) {
            body.append(String.format("<o name='k%d' base='Φ.x'><o base='Φ.y'/></o>", idx));
        }
        for (int num = 1; num <= count; ++num) {
            rows.add(String.format("<o name='e%d'><o base='Φ.e%d'/>%s</o>", num, num, body));
            numbers.add(num);
        }
        Files.write(
            temp.resolve("entries.xmir"),
            String.format(
                "<object><o>%s</o></object>",
                String.join("", rows)
            ).getBytes(StandardCharsets.UTF_8)
        );
        final Uses single = new Uses(temp);
        final List<String> alone = new ArrayList<>(count);
        for (final int num : numbers) {
            alone.add(single.hash(num, String.format("Φ.e%d", num)));
        }
        final Uses shared = new Uses(temp);
        for (int round = 0; round < 3; ++round) {
            MatcherAssert.assertThat(
                "every thread must get the hash its entry gets alone, but some didnt",
                new ListOf<>(
                    new Threads<>(
                        32,
                        new Mapped<Scalar<String>>(
                            num -> () -> shared.hash(num, String.format("Φ.e%d", num)),
                            numbers
                        )
                    )
                ),
                Matchers.equalTo(alone)
            );
        }
    }
}
