/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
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
    void ignoresAllocationsOfDepartedStranger() throws InterruptedException {
        MatcherAssert.assertThat(
            "The empty group should not pay for a terminated thread outside it",
            ConsumedTest.missed(
                new ThreadGroup("consumed-alone"), Thread.currentThread().getThreadGroup()
            ),
            Matchers.equalTo(0L)
        );
    }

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
    void ignoresThreadThatNobodySampled() throws InterruptedException {
        final ThreadGroup group = new ThreadGroup("consumed-missed");
        MatcherAssert.assertThat(
            "A thread that ended before the first reading should not contribute bytes",
            ConsumedTest.missed(group, group),
            Matchers.equalTo(0L)
        );
    }

    @Test
    void countsNothingForEmptyGroup() {
        MatcherAssert.assertThat(
            "An empty group should not report any allocations",
            new Consumed(new ThreadGroup("consumed-empty")).bytes(),
            Matchers.equalTo(0L)
        );
    }

    private static long missed(final ThreadGroup group, final ThreadGroup origin)
        throws InterruptedException {
        final Consumed consumed = new Consumed(group);
        final byte[][] junk = new byte[1][];
        final Thread thread = new Thread(origin, () -> junk[0] = new byte[8 * 1024 * 1024]);
        thread.setDaemon(true);
        thread.start();
        thread.join(5000L);
        if (thread.isAlive()) {
            throw new IllegalStateException("The allocating thread did not finish in time");
        }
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
                    counted.await(5L, TimeUnit.SECONDS);
                } catch (final InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
            }
        );
        thread.setDaemon(true);
        thread.start();
        if (!taken.await(5L, TimeUnit.SECONDS)) {
            throw new IllegalStateException("The group thread did not allocate in time");
        }
        consumed.refresh();
        counted.countDown();
        thread.join(5000L);
        return consumed.bytes();
    }
}
