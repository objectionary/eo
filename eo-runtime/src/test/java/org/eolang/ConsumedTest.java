/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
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
    void excludesStrangerGrowthFromDepartedBytes() {
        final AtomicLong stranger = new AtomicLong(40L);
        MatcherAssert.assertThat(
            "Stranger growth between readings must not inflate the initial departed count",
            Consumed.initial(
                () -> 20L, () -> 80L + stranger.getAndAdd(50L),
                before -> before + stranger.getAndAdd(50L)
            ),
            Matchers.equalTo(10L)
        );
    }

    @Test
    void readsTotalAfterStrangerAllocates() {
        final AtomicLong total = new AtomicLong(100L);
        MatcherAssert.assertThat(
            "The total must include the stranger bytes in the live reading",
            Consumed.sample(
                () -> Map.of(1L, total.addAndGet(50L) - 100L), total::get, taken -> 0L
            ),
            Matchers.equalTo(150L)
        );
    }

    @Test
    void discountsOnlyObserverOverhead() {
        MatcherAssert.assertThat(
            "Only the observer's increase during sampling should be discounted",
            Consumed.sample(
                () -> Map.of(Thread.currentThread().getId(), 20L), () -> 160L,
                taken -> Consumed.overhead(taken, 30L)
            ),
            Matchers.equalTo(150L)
        );
    }

    @Test
    void countsNothingForEmptyGroup() {
        MatcherAssert.assertThat(
            "A group with no threads in it must have allocated nothing, but it didnt",
            LongStream.range(0L, 16L)
                .map(idx -> new Consumed(new ThreadGroup("consumed-empty")).bytes())
                .min()
                .orElseThrow(),
            Matchers.equalTo(0L)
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
