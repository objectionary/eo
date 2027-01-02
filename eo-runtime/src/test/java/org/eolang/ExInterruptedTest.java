/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.opentest4j.TestAbortedException;

/**
 * Tests for {@link ExInterrupted}.
 *
 * <p>Each test starts a computation that never ends, the way JUnit starts
 * a test, and stops it the way a deadline or a memory limit does.</p>
 *
 * @since 0.64.0
 */
final class ExInterruptedTest {

    @Test
    void stopsLoopThroughAtoms() {
        MatcherAssert.assertThat(
            "The thread of an atom that returns itself outlived its deadline",
            ExInterruptedTest.outlived(() -> Normalized.phi(new PhRun(self -> self))),
            Matchers.equalTo(false)
        );
    }

    @Test
    void stopsLoopThroughDecoration() {
        MatcherAssert.assertThat(
            "The thread of an object that decorates itself outlived its deadline",
            ExInterruptedTest.outlived(() -> Normalized.phi(new PhCircle())),
            Matchers.equalTo(false)
        );
    }

    @Test
    void stopsEndlessRecursion() {
        MatcherAssert.assertThat(
            "The thread of a recursion that takes years outlived its deadline",
            ExInterruptedTest.outlived(() -> Normalized.phi(ExInterruptedTest.tree(64))),
            Matchers.equalTo(false)
        );
    }

    @Test
    @Budget("64G")
    void stopsEndlessAllocation() {
        MatcherAssert.assertThat(
            "A computation that never stops allocating outlived its memory limit",
            Assertions.assertThrows(
                TestAbortedException.class,
                () -> new Watched(1024L * 1024L, 500L).through(
                    () -> {
                        Normalized.phi(ExInterruptedTest.growing(new byte[1]));
                        return null;
                    }
                )
            ).getMessage(),
            Matchers.not(Matchers.containsString("would not stop"))
        );
    }

    private static boolean outlived(final Supplier<Phi> endless) {
        final AtomicReference<Thread> ran = new AtomicReference<>();
        final Thread watcher = Thread.currentThread();
        Assertions.assertThrows(
            InterruptedException.class,
            () -> new Watched(Long.MAX_VALUE, 500L).through(
                () -> {
                    ran.set(Thread.currentThread());
                    watcher.interrupt();
                    endless.get();
                    return null;
                }
            )
        );
        return ran.get().isAlive();
    }

    private static Phi tree(final int height) {
        return new PhRun(
            self -> {
                if (height > 0) {
                    Dataized.bytes(ExInterruptedTest.tree(height - 1));
                    Dataized.bytes(ExInterruptedTest.tree(height - 1));
                }
                return new PhData(new byte[] {(byte) height});
            }
        );
    }

    private static Phi growing(final byte[] junk) {
        return new PhRun(
            self -> ExInterruptedTest.growing(new byte[256 * 1024 + junk[0]])
        );
    }
}
