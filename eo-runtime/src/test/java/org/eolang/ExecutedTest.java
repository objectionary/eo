/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests for {@link Executed}.
 *
 * @since 0.78.0
 */
final class ExecutedTest {

    @Test
    void givesResultOfBody() {
        final Phi atom = new PhBare("five");
        MatcherAssert.assertThat(
            "The result was not the one of the body",
            Executed.phi(atom, self -> self),
            Matchers.sameInstance(atom)
        );
    }

    @Test
    void turnsFailureIntoTerminator() {
        final String reason = String.format("größe %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The failure of the body did not become a terminator with the same reason",
            ExecutedTest.message(
                Executed.phi(
                    new PhBare("five"),
                    self -> {
                        throw new ExFailure("%s", reason);
                    }
                )
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void remembersReasonOfFailure() {
        final AtomicInteger asked = new AtomicInteger();
        final Phi failed = Executed.phi(
            new PhBare("five"),
            self -> Literal.bytes(
                Dataized.bytes(
                    PhTerminator.ORIGINAL.with(
                        0, new Postponed(Literal.text(UUID.randomUUID().toString()), asked)
                    )
                )
            )
        );
        ExecutedTest.message(failed);
        ExecutedTest.message(failed);
        MatcherAssert.assertThat(
            "The reason of the failure was not calculated exactly once",
            asked.get(),
            Matchers.equalTo(1)
        );
    }

    @Test
    void turnsJavaExceptionIntoTerminator() {
        final String reason = String.format("größe %s", UUID.randomUUID());
        MatcherAssert.assertThat(
            "The Java exception did not become a terminator that names it",
            ExecutedTest.message(
                Executed.phi(
                    new PhBare("five"),
                    self -> {
                        throw new IllegalStateException(reason);
                    }
                )
            ),
            Matchers.allOf(
                Matchers.containsString("IllegalStateException"),
                Matchers.containsString(reason)
            )
        );
    }

    @Test
    void ignoresArgumentsAfterFailure() {
        final String reason = UUID.randomUUID().toString();
        MatcherAssert.assertThat(
            "The argument given after the failure was not ignored",
            ExecutedTest.message(
                Executed.phi(
                    new PhBare("five"),
                    self -> {
                        throw new ExFailure("%s", reason);
                    }
                ).with(0, Literal.text("straße"))
            ),
            Matchers.equalTo(reason)
        );
    }

    @Test
    void letsInterruptionThrough() {
        Assertions.assertThrows(
            ExInterrupted.class,
            () -> Executed.phi(
                new PhBare("five"),
                self -> {
                    throw new ExInterrupted();
                }
            ),
            "The order to stop became a terminator"
        );
    }

    @Test
    void stopsRunningAtomsOnInterruptedThread() throws InterruptedException {
        final AtomicInteger runs = new AtomicInteger();
        final Thread thread = new Thread(
            () -> {
                Thread.currentThread().interrupt();
                while (runs.get() < 1000) {
                    Executed.phi(
                        new PhAtom(new PhBare("five"), runs), self -> ((Atom) self).lambda()
                    );
                }
            }
        );
        thread.setUncaughtExceptionHandler((ignored, error) -> { });
        thread.start();
        thread.join(10_000L);
        MatcherAssert.assertThat(
            "Atoms kept running on a thread that has to stop",
            runs.get(),
            Matchers.lessThan(64)
        );
    }

    private static String message(final Phi phi) {
        return Assertions.assertThrows(
            ExFailure.class, () -> Dataized.bytes(phi)
        ).getMessage();
    }
}
