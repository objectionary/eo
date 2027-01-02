/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import org.eolang.cache.Saved;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;

/**
 * Test case for {@link Tops}.
 *
 * @since 0.77
 */
@ExtendWith(MktmpResolver.class)
final class TopsTest {

    @Test
    void keepsObjectWithItsDirectory(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "an object must come with its directory and with everything inside, data too",
            new Tops(
                Arrays.asList(
                    TopsTest.file(temp, "one", "<o name='löwe' base='Φ.x'><o as='α0'>4A-</o></o>"),
                    TopsTest.file(temp, "two", "<o name='door' gives='EOdoor.ORIGINAL'/>")
                )
            ).xml().xpath(
                "/objects/object[metas/meta[head='package' and tail='one']]/o[@name='löwe' and @base='Φ.x']/o[@as='α0']/text()"
            ),
            Matchers.contains("4A-")
        );
    }

    @Test
    void leavesJavaOut(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "the Java of a file is not needed to make Q, and there may be megabytes of it",
            new Tops(
                Collections.singletonList(
                    TopsTest.file(temp, "one", "<o name='door'/><class><java>final</java></class>")
                )
            ).xml().nodes("//class"),
            Matchers.empty()
        );
    }

    @Test
    void holdsNothingWithoutFiles() throws IOException {
        MatcherAssert.assertThat(
            "a program without files must not have objects",
            new Tops(Collections.emptyList()).xml().nodes("/objects[not(*)]"),
            Matchers.hasSize(1)
        );
    }

    private static Path file(final Path temp, final String directory, final String body)
        throws IOException {
        final Path path = temp.resolve(String.format("%s.xmir", directory));
        new Saved(
            String.format(
                "<object><metas><meta><head>package</head><tail>%s</tail></meta></metas>%s</object>",
                directory, body
            ),
            path
        ).value();
        return path;
    }
}
