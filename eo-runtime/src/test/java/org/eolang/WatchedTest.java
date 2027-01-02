/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.opentest4j.TestAbortedException;

/**
 * Test case for {@link Watched}.
 *
 * @since 0.75.0
 */
final class WatchedTest {

    @Test
    void stopsBodyBeforeGuardReturns() {
        final AtomicBoolean stopped = new AtomicBoolean(false);
        Assertions.assertThrows(
            TestAbortedException.class,
            () -> new Watched(1024L * 1024L).through(
                () -> {
                    final byte[][] junk = new byte[1][];
                    while (!Thread.currentThread().isInterrupted()) {
                        junk[0] = new byte[256 * 1024];
                        WatchedTest.rest(5L);
                    }
                    stopped.set(true);
                    return null;
                }
            ),
            "A body that ate too much must be terminated, but it wasnt"
        );
        MatcherAssert.assertThat(
            "A body must already be stopped by the time the guard returns, but it wasnt",
            stopped.get(),
            Matchers.is(true)
        );
    }

    @Test
    void stopsBodyWhenTheWatcherIsInterrupted() {
        MatcherAssert.assertThat(
            "A body must be stopped when the thread watching it is interrupted, but it wasnt",
            WatchedTest.interrupted(),
            Matchers.is(true)
        );
    }

    @Test
    void saysWhenBodyRefusesToStop() {
        final AtomicBoolean release = new AtomicBoolean(false);
        try {
            MatcherAssert.assertThat(
                "A body ignoring the interrupt must be named as holding the heap, but it wasnt",
                Assertions.assertThrows(
                    TestAbortedException.class,
                    () -> new Watched(1024L * 1024L, 100L).through(
                        () -> {
                            final byte[][] junk = new byte[1][];
                            while (!release.get()) {
                                junk[0] = new byte[256 * 1024];
                                Thread.interrupted();
                                WatchedTest.rest(1L);
                            }
                            return null;
                        }
                    ),
                    "A body that would not stop must still be skipped, but it wasnt"
                ).getMessage(),
                Matchers.containsString("would not stop")
            );
        } finally {
            release.set(true);
        }
    }

    @Test
    void reportsInterruptOfFrugalBodyThatWillNotStop() {
        final AtomicBoolean release = new AtomicBoolean(false);
        final Thread watcher = Thread.currentThread();
        final Thread bell = new Thread(
            () -> {
                WatchedTest.rest(100L);
                watcher.interrupt();
            }
        );
        bell.setDaemon(true);
        bell.start();
        try {
            Assertions.assertThrows(
                InterruptedException.class,
                () -> new Watched(Long.MAX_VALUE, 100L).through(
                    () -> {
                        while (!release.get()) {
                            WatchedTest.rest(1L);
                        }
                        return null;
                    }
                ),
                "A body holding no heap must stay a skip when it will not stop, but it didnt"
            );
        } finally {
            release.set(true);
        }
    }

    @Test
    void interruptsBodyThatSwallowsTheFirstInterrupt() {
        final AtomicInteger jolts = new AtomicInteger();
        Assertions.assertThrows(
            TestAbortedException.class,
            () -> new Watched(1024L * 1024L).through(
                () -> {
                    final byte[][] junk = new byte[1][];
                    while (jolts.get() < 2) {
                        junk[0] = new byte[256 * 1024];
                        try {
                            Thread.sleep(5L);
                        } catch (final InterruptedException ex) {
                            jolts.incrementAndGet();
                        }
                    }
                    return null;
                }
            ),
            "A body that swallows the interrupt must be interrupted again, but it wasnt"
        );
        MatcherAssert.assertThat(
            "The group must be interrupted on every turn of the wait, but it wasnt",
            jolts.get(),
            Matchers.greaterThanOrEqualTo(2)
        );
    }

    @Test
    void skipsBodyThatAteTooMuchAndFinished() {
        Assertions.assertThrows(
            TestAbortedException.class,
            () -> new Watched(1024L * 1024L).through(
                () -> {
                    final byte[][] junk = new byte[1][];
                    for (int idx = 0; idx < 16; ++idx) {
                        junk[0] = new byte[256 * 1024];
                    }
                    return null;
                }
            ),
            "A body that ate more than it was given must be reported as skipped, but it wasnt"
        );
    }

    @Test
    void skipsBodyWhoseLiveThreadExceedsBudget() {
        Assertions.assertThrows(
            TestAbortedException.class,
            () -> new Watched(1024L * 1024L).through(
                () -> {
                    final byte[][] junk = new byte[1][];
                    final Thread extra = new Thread(
                        () -> {
                            junk[0] = new byte[8 * 1024 * 1024];
                            WatchedTest.rest(5000L);
                        }
                    );
                    extra.start();
                    extra.join(5000L);
                    return null;
                }
            ),
            "A body whose own thread ate more than the test was given must be reported as skipped, but it wasnt"
        );
    }

    @Test
    void stopsThreadTheBodyLeftBehind() {
        MatcherAssert.assertThat(
            "A thread the body left behind must be gone before the guard returns, but it wasnt",
            WatchedTest.lingering(),
            Matchers.is(true)
        );
    }

    @Test
    void skipsTerminatedBodyThatLeftAThread() {
        final AtomicBoolean release = new AtomicBoolean(false);
        final Watched watched = new Watched(1024L * 1024L, 100L);
        try {
            Assertions.assertThrows(
                TestAbortedException.class,
                () -> watched.through(
                    () -> {
                        final Thread extra = new Thread(
                            () -> {
                                while (!release.get()) {
                                    WatchedTest.rest(1L);
                                }
                            }
                        );
                        extra.setDaemon(true);
                        extra.start();
                        final byte[][] junk = new byte[1][];
                        while (!Thread.currentThread().isInterrupted()) {
                            junk[0] = new byte[256 * 1024];
                            WatchedTest.rest(1L);
                        }
                        return null;
                    }
                ),
                "A terminated body that left a thread must stay a skip, but it didnt"
            );
        } finally {
            release.set(true);
        }
    }

    @Test
    void namesThreadThatOutlivedItsBody() {
        final AtomicBoolean release = new AtomicBoolean(false);
        final Watched watched = new Watched(Long.MAX_VALUE, 100L);
        try {
            MatcherAssert.assertThat(
                "The thread that outlived the test must be named, but it wasnt",
                Assertions.assertThrows(
                    IllegalStateException.class,
                    () -> watched.through(
                        () -> {
                            final Thread extra = new Thread(
                                () -> {
                                    while (!release.get()) {
                                        WatchedTest.rest(1L);
                                    }
                                },
                                "deaf-worker"
                            );
                            extra.setDaemon(true);
                            extra.start();
                            return null;
                        }
                    ),
                    "A thread outliving the body it was started by must fail, but it didnt"
                ).getMessage(),
                Matchers.containsString("deaf-worker")
            );
        } finally {
            release.set(true);
        }
    }

    @Test
    void letsFrugalBodyThrough() {
        MatcherAssert.assertThat(
            "A body that eats almost nothing must run to its end, but it didnt",
            WatchedTest.where(64L * 1024L * 1024L),
            Matchers.notNullValue()
        );
    }

    @Test
    void letsFailureOfBodyThrough() {
        Assertions.assertThrows(
            IllegalStateException.class,
            () -> new Watched(64L * 1024L * 1024L).through(
                () -> {
                    throw new IllegalStateException("it broke");
                }
            ),
            "A body that failed must fail the test with its own problem, but it didnt"
        );
    }

    @Test
    void stopsReasonOfFailureThatEatsTooMuch() {
        Assertions.assertThrows(
            TestAbortedException.class,
            () -> new Watched(1024L * 1024L).through(
                () -> {
                    throw new ExFailure(
                        () -> {
                            final byte[][] junk = new byte[1][];
                            while (!Thread.currentThread().isInterrupted()) {
                                junk[0] = new byte[256 * 1024];
                                WatchedTest.rest(5L);
                            }
                            return "it ate everything";
                        }
                    );
                }
            ),
            "A reason that is calculated for ever must be stopped with the body, but it wasnt"
        );
    }

    @Test
    void readsReasonOfFailureWithoutLimit() {
        final AtomicInteger reads = new AtomicInteger();
        Assertions.assertThrows(
            ExFailure.class,
            () -> new Watched(0L).through(
                () -> {
                    throw new ExFailure(() -> Integer.toString(reads.incrementAndGet()));
                }
            ),
            "A body that failed must fail the test with its own problem, but it didnt"
        );
        MatcherAssert.assertThat(
            "The reason of the failure must be read before the body is over, but it wasnt",
            reads.get(),
            Matchers.equalTo(1)
        );
    }

    @Test
    void watchesNothingWithoutLimit() {
        MatcherAssert.assertThat(
            "With no limit the body must run on the very thread that called it, but it didnt",
            WatchedTest.where(0L),
            Matchers.sameInstance(Thread.currentThread())
        );
    }

    private static boolean lingering() {
        final AtomicBoolean stopped = new AtomicBoolean(false);
        Assertions.assertDoesNotThrow(
            () -> new Watched(Long.MAX_VALUE).through(
                () -> {
                    final Thread extra = new Thread(
                        () -> {
                            while (!Thread.currentThread().isInterrupted()) {
                                WatchedTest.rest(1L);
                            }
                            stopped.set(true);
                        }
                    );
                    extra.setDaemon(true);
                    extra.start();
                    return null;
                }
            ),
            "A body leaving a thread that stops when told must not fail, but it did"
        );
        return stopped.get();
    }

    private static boolean interrupted() {
        final AtomicBoolean stopped = new AtomicBoolean(false);
        final Thread watcher = Thread.currentThread();
        final Thread bell = new Thread(
            () -> {
                WatchedTest.rest(100L);
                watcher.interrupt();
            }
        );
        bell.setDaemon(true);
        bell.start();
        Assertions.assertThrows(
            InterruptedException.class,
            () -> new Watched(Long.MAX_VALUE).through(
                () -> {
                    while (!Thread.currentThread().isInterrupted()) {
                        WatchedTest.rest(1L);
                    }
                    stopped.set(true);
                    return null;
                }
            ),
            "The interrupt of the watching thread must be reported, but it wasnt"
        );
        return WatchedTest.awaited(stopped);
    }

    private static Thread where(final long limit) {
        final AtomicReference<Thread> ran = new AtomicReference<>();
        Assertions.assertDoesNotThrow(
            () -> new Watched(limit).through(
                () -> {
                    ran.set(Thread.currentThread());
                    return null;
                }
            ),
            "A body that eats almost nothing must not be touched, but it was"
        );
        return ran.get();
    }

    private static void rest(final long millis) {
        try {
            Thread.sleep(millis);
        } catch (final InterruptedException ex) {
            Thread.currentThread().interrupt();
        }
    }

    private static boolean awaited(final AtomicBoolean flag) {
        final long deadline = System.currentTimeMillis() + 500L;
        while (!flag.get() && System.currentTimeMillis() < deadline) {
            WatchedTest.rest(1L);
        }
        return flag.get();
    }
}
