/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.stream.LongStream;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Consumed}.
 *
 * @since 0.75.0
 */
@SuppressWarnings("PMD.AvoidThreadGroup")
final class ConsumedTest {

    @Test
    void countsBytesOfThreadThatIsAlreadyGone() throws InterruptedException {
        final int chunk = 8 * 1024 * 1024;
        MatcherAssert.assertThat(
            "The bytes of a thread must be counted while it lives and stay in the tally after it is gone, but they didnt",
            ConsumedTest.sampled(chunk),
            Matchers.greaterThanOrEqualTo((long) chunk)
        );
    }

    @Test
    void countsBytesOfThreadThatNobodySampled() throws InterruptedException {
        final int chunk = 8 * 1024 * 1024;
        MatcherAssert.assertThat(
            "The bytes of a thread that was born and gone between two readings must still be charged to its group, but they werent",
            ConsumedTest.missed(chunk),
            Matchers.greaterThan(chunk - 1024L * 1024L)
        );
    }

    @Test
    void countsBytesOfDeadThreadWhileStrangersAllocate() throws InterruptedException {
        final int chunk = 8 * 1024 * 1024;
        final AtomicBoolean running = new AtomicBoolean(true);
        final CountDownLatch started = new CountDownLatch(1);
        final Thread stranger = new Thread(
            () -> {
                started.countDown();
                final byte[][] sink = new byte[1][];
                while (running.get()) {
                    sink[0] = new byte[256 * 1024];
                }
            }
        );
        stranger.setDaemon(true);
        stranger.start();
        started.await();
        try {
            for (int idx = 0; idx < 8; ++idx) {
                MatcherAssert.assertThat(
                    "The bytes of a dead thread must not be undercounted while strangers allocate, but they were",
                    ConsumedTest.missed(chunk),
                    Matchers.greaterThan(chunk - 1024L * 1024L)
                );
            }
        } finally {
            running.set(false);
            stranger.join();
        }
    }

    @Test
    void countsNothingForEmptyGroup() {
        MatcherAssert.assertThat(
            "A group with no threads in it must have allocated almost nothing, but it didnt",
            LongStream.range(0L, 16L)
                .map(idx -> new Consumed(new ThreadGroup("consumed-empty")).bytes())
                .min()
                .orElseThrow(),
            Matchers.lessThan(4096L)
        );
    }

    private static long missed(final int chunk) throws InterruptedException {
        final ThreadGroup group = new ThreadGroup("consumed-missed");
        final Consumed consumed = new Consumed(group);
        final byte[][] junk = new byte[1][];
        final Thread thread = new Thread(group, () -> junk[0] = new byte[chunk]);
        thread.setDaemon(true);
        thread.start();
        thread.join();
        return consumed.bytes();
    }

    private static long sampled(final int chunk) throws InterruptedException {
        final ThreadGroup group = new ThreadGroup("consumed-counts");
        final Consumed consumed = new Consumed(group);
        final CountDownLatch taken = new CountDownLatch(1);
        final CountDownLatch counted = new CountDownLatch(1);
        final byte[][] junk = new byte[1][];
        final Thread thread = new Thread(
            group,
            () -> {
                junk[0] = new byte[chunk];
                taken.countDown();
                try {
                    counted.await();
                } catch (final InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
            }
        );
        thread.setDaemon(true);
        thread.start();
        taken.await();
        consumed.refresh();
        counted.countDown();
        thread.join();
        return consumed.bytes();
    }
}
