/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.concurrent.TimeUnit;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.DisabledOnOs;
import org.junit.jupiter.api.condition.OS;
import org.junit.jupiter.api.io.TempDir;

/**
 * Test case for {@link EOposix$EOreaddirλ}.
 *
 * @since 0.77.0
 */
final class EOposixEOreaddirTest {

    @Test
    void refusesHandleNobodyOpened() {
        MatcherAssert.assertThat(
            "posix.readdir did not name the argument that it refuses",
            Assertions.assertThrows(
                ExFailure.class,
                () -> Dataized.bytes(
                    Phi.Φ.take("posix").take("readdir")
                        .with(0, Literal.number(-42))
                        .take("code")
                ),
                "posix.readdir took an unknown handle in 'dirp'"
            ).getMessage(),
            Matchers.startsWith("the 'dirp' attribute must be an open handle, but -42")
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void readsEveryNameOfDirectory(@TempDir final Path temp) throws IOException {
        Files.write(temp.resolve("плюшка"), new byte[0]);
        Files.createDirectory(temp.resolve("щи"));
        MatcherAssert.assertThat(
            "The names are not the ones of both children and of the two dots",
            EOposixEOreaddirTest.names(temp)
                .stream()
                .map(bytes -> new String(bytes, StandardCharsets.UTF_8))
                .toList(),
            Matchers.containsInAnyOrder(".", "..", "плюшка", "щи")
        );
    }

    @Test
    @DisabledOnOs({OS.WINDOWS, OS.MAC})
    void keepsBytesOfNameThatIsNoText(@TempDir final Path temp) throws Exception {
        Assumptions.assumeTrue(
            EOposixEOreaddirTest.touched(temp),
            "A file whose name is not UTF-8 can't be made here"
        );
        MatcherAssert.assertThat(
            "The bytes of the name did not come back as they are",
            EOposixEOreaddirTest.names(temp),
            Matchers.hasItem(new byte[] {(byte) 0xFF, (byte) 0xFE, '.', 't', 'x', 't'})
        );
    }

    @Test
    @DisabledOnOs(OS.WINDOWS)
    void leavesNameEmptyAtTheEnd(@TempDir final Path temp) {
        final Phi handle = EOposixEOreaddirTest.opened(temp);
        Phi entry = EOposixEOreaddirTest.entry(handle);
        while (Dataized.number(entry.take("code")) == 0.0) {
            entry = EOposixEOreaddirTest.entry(handle);
        }
        EOposixEOreaddirTest.close(handle);
        MatcherAssert.assertThat(
            "The name after the last entry is not empty",
            Dataized.bytes(entry.take("name")).length,
            Matchers.equalTo(0)
        );
    }

    private static boolean touched(final Path dir) throws Exception {
        return new ProcessBuilder(
            "/bin/sh", "-c", "touch \"$1/$(printf '\\377\\376').txt\"", "sh", dir.toString()
        ).start().waitFor(1L, TimeUnit.MINUTES);
    }

    private static Collection<byte[]> names(final Path path) {
        final Phi handle = EOposixEOreaddirTest.opened(path);
        final Collection<byte[]> names = new ArrayList<>(4);
        Phi entry = EOposixEOreaddirTest.entry(handle);
        while (Dataized.number(entry.take("code")) == 0.0) {
            names.add(Dataized.bytes(entry.take("name")));
            entry = EOposixEOreaddirTest.entry(handle);
        }
        EOposixEOreaddirTest.close(handle);
        return names;
    }

    private static Phi opened(final Path path) {
        return Literal.number(
            Dataized.number(
                Phi.Φ.take("posix").take("opendir")
                    .with(0, Literal.text(path.toString()))
                    .take("code")
            )
        );
    }

    private static Phi entry(final Phi handle) {
        return Phi.Φ.take("posix").take("readdir").with(0, handle).take("called");
    }

    private static void close(final Phi handle) {
        Dataized.number(Phi.Φ.take("posix").take("closedir").with(0, handle).take("code"));
    }
}
