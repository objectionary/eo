/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.printer;

import com.jcabi.xml.XML;
import com.yegor256.xsline.StFailure;
import java.io.IOException;
import java.util.ArrayDeque;
import java.util.Queue;
import java.util.function.Consumer;
import org.cactoos.io.InputOf;
import org.eolang.parser.EoSyntax;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link StEoLogged}.
 *
 * @since 0.30
 */
final class StEoLoggedTest {

    @Test
    void hasTheSameUid() {
        final StUnhex origin = new StUnhex();
        MatcherAssert.assertThat(
            "We expect that the uid() calculation will be delegated to the origin",
            new StEoLogged(origin).uid(),
            Matchers.equalTo(origin.uid())
        );
    }

    @Test
    void delegatesWithoutException() throws IOException {
        MatcherAssert.assertThat(
            "We expect that shift will successfully generate output xml",
            new StEoLogged(new StUnhex(), new StEoLoggedTest.FakeLog())
                .apply(1, StEoLoggedTest.example()),
            Matchers.notNullValue()
        );
    }

    @Test
    void throwsExceptionIfFailure() {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new StEoLogged(new StFailure(), new StEoLoggedTest.FakeLog())
                .apply(1, StEoLoggedTest.example()),
            "We expect that shift will throw an exception, but xml didn't"
        );
    }

    private static XML example() throws IOException {
        return new EoSyntax(new InputOf(String.format("[] > bar%n"))).parsed();
    }

    /**
     * Fake log.
     *
     * <p>Used for testing purposes.</p>
     *
     * @since 0.30
     */
    private static final class FakeLog implements Consumer<String> {

        /**
         * Captured messages.
         */
        private final Queue<String> captured;

        /**
         * Ctor.
         */
        private FakeLog() {
            this(new ArrayDeque<>(0));
        }

        /**
         * Ctor.
         *
         * @param captured Captured messages
         */
        private FakeLog(final Queue<String> captured) {
            this.captured = captured;
        }

        @Override
        public void accept(final String message) {
            this.captured.add(message);
        }
    }
}
