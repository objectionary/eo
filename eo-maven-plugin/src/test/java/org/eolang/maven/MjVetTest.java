/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.maven;

import com.yegor256.Mktmp;
import com.yegor256.MktmpResolver;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.apache.log4j.Appender;
import org.apache.log4j.AppenderSkeleton;
import org.apache.log4j.Level;
import org.apache.log4j.Logger;
import org.apache.log4j.spi.LoggingEvent;
import org.apache.maven.plugin.AbstractMojo;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.parallel.Isolated;

/**
 * Test case for {@link MjVet}.
 *
 * @since 0.64.0
 */
@Isolated
@ExtendWith(MktmpResolver.class)
final class MjVetTest {

    @Test
    void warnsOfAVoidBoundToTwoKindsOfObjects(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "a void bound to two kinds of objects must be warned of, but it wasnt",
            MjVetTest.logged(
                new FakeMaven(temp).withProgram(
                    String.join(
                        System.lineSeparator(),
                        "[] > app",
                        "  echo cat > a",
                        "  echo dog > b",
                        "  [x] > echo",
                        "    x > @",
                        "  [] > cat",
                        "  [] > dog",
                        ""
                    )
                ),
                MjParse.class, MjInfer.class, MjVet.class
            ),
            Matchers.hasItem(
                "[WARN] The void Φ.app.echo.v🌵x is bound to 2 kinds of objects: Φ.app.cat, Φ.app.dog"
            )
        );
    }

    @Test
    void warnsOfNothingWithoutTheTablesOfInfer(@Mktmp final Path temp) throws IOException {
        MatcherAssert.assertThat(
            "nothing must be warned of when eo:infer wrote no tables, but something was",
            MjVetTest.logged(new FakeMaven(temp), MjVet.class),
            Matchers.not(Matchers.hasItem(Matchers.startsWith("[WARN]")))
        );
    }

    @SafeVarargs
    private static List<String> logged(
        final FakeMaven maven, final Class<? extends AbstractMojo>... mojos
    ) throws IOException {
        final List<String> messages = new ArrayList<>(0);
        final Appender appender = new AppenderSkeleton() {
            @Override
            protected void append(final LoggingEvent event) {
                messages.add(
                    String.format("[%s] %s", event.getLevel(), event.getRenderedMessage())
                );
            }

            @Override
            public void close() {
                // Nothing to release.
            }

            @Override
            public boolean requiresLayout() {
                return false;
            }
        };
        final Logger logger = Logger.getLogger(MjVet.class);
        final Level level = logger.getLevel();
        final boolean additive = logger.getAdditivity();
        logger.setLevel(Level.ALL);
        logger.setAdditivity(false);
        logger.addAppender(appender);
        try {
            for (final Class<? extends AbstractMojo> mojo : mojos) {
                maven.execute(mojo);
            }
        } finally {
            logger.removeAppender(appender);
            logger.setAdditivity(additive);
            logger.setLevel(level);
        }
        return messages;
    }
}
