/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.StreamSupport;
import org.cactoos.Scalar;
import org.cactoos.experimental.Threads;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link Lowered}.
 *
 * @since 0.78.0
 */
final class LoweredTest {

    @Test
    void computesLambdaOncePerInstance() {
        final AtomicInteger count = new AtomicInteger();
        final Phi atom = new LoweredTest.Fake(count, false);
        atom.take(Phi.LAMBDA);
        atom.normalized();
        atom.delta();
        atom.take(Phi.LAMBDA);
        MatcherAssert.assertThat(
            "A lowered atom must compute its λ only once, however often it is read",
            count.get(),
            Matchers.equalTo(1)
        );
    }

    @Test
    void answersTheSameInstanceEveryTime() {
        final Phi atom = new LoweredTest.Fake(new AtomicInteger(), false);
        MatcherAssert.assertThat(
            "A lowered atom must answer the very instance it kept",
            atom.take(Phi.LAMBDA),
            Matchers.sameInstance(atom.take(Phi.LAMBDA))
        );
    }

    @Test
    void startsEmptyInACopy() {
        final AtomicInteger count = new AtomicInteger();
        final Phi atom = new LoweredTest.Fake(count, false);
        atom.take(Phi.LAMBDA);
        final Phi copy = atom.copy();
        copy.take(Phi.LAMBDA);
        copy.take(Phi.LAMBDA);
        MatcherAssert.assertThat(
            "A copy of a lowered atom must compute its λ afresh, then keep it",
            count.get(),
            Matchers.equalTo(2)
        );
    }

    @Test
    void leavesHandwrittenAtomsAlone() {
        final AtomicInteger count = new AtomicInteger();
        final Phi atom = new LoweredTest.Handmade(count);
        atom.take(Phi.LAMBDA);
        atom.take(Phi.LAMBDA);
        MatcherAssert.assertThat(
            "An atom written by hand must run on every take, as a clock does",
            count.get(),
            Matchers.equalTo(2)
        );
    }

    @Test
    void doesNotCacheFailures() {
        final AtomicInteger count = new AtomicInteger();
        final Phi atom = new LoweredTest.Fake(count, true);
        Assertions.assertThrows(
            ExFailure.class,
            () -> atom.take(Phi.LAMBDA),
            "The first take must surface the failure of λ"
        );
        atom.take(Phi.LAMBDA);
        atom.take(Phi.LAMBDA);
        MatcherAssert.assertThat(
            "A failed λ must be retried by the next reader, then kept",
            count.get(),
            Matchers.equalTo(2)
        );
    }

    @Test
    void sharesOneComputationBetweenThreads() {
        final int threads = 100;
        final AtomicInteger count = new AtomicInteger();
        final Phi atom = new LoweredTest.Fake(count, false);
        MatcherAssert.assertThat(
            "Concurrent readers of a lowered atom must share one λ computation",
            new long[] {
                StreamSupport.stream(
                    new Threads<Phi>(
                        threads,
                        IntStream.range(0, threads).<Scalar<Phi>>mapToObj(
                            idx -> () -> atom.take(Phi.LAMBDA)
                        ).collect(Collectors.toList())
                    ).spliterator(), false
                ).count(),
                count.get(),
            },
            Matchers.equalTo(new long[] {threads, 1})
        );
    }

    @Test
    void retriesForAWaitingReaderAfterFailure() throws Exception {
        final AtomicInteger count = new AtomicInteger();
        final CountDownLatch entered = new CountDownLatch(1);
        final CountDownLatch release = new CountDownLatch(1);
        final Phi slow = new LoweredTest.Slow(count, entered, release);
        final AtomicReference<ExFailure> failed = new AtomicReference<>();
        final AtomicReference<Phi> answered = new AtomicReference<>();
        final Thread first = new Thread(
            () -> {
                try {
                    slow.take(Phi.LAMBDA);
                } catch (final ExFailure ex) {
                    failed.set(ex);
                }
            }
        );
        final Thread second = new Thread(
            () -> answered.set(slow.take(Phi.LAMBDA))
        );
        first.start();
        final boolean inside = entered.await(10, TimeUnit.SECONDS);
        second.start();
        boolean waiting = false;
        for (int idx = 0; idx < 10_000 && !waiting; ++idx) {
            waiting = second.getState() == Thread.State.BLOCKED;
            Thread.sleep(1L);
        }
        release.countDown();
        first.join(TimeUnit.SECONDS.toMillis(10L));
        second.join(TimeUnit.SECONDS.toMillis(10L));
        MatcherAssert.assertThat(
            "A reader waiting on a failed λ must retry it, not share the failure",
            new Object[] {
                inside, waiting, failed.get() != null,
                answered.get() != null, count.get(),
            },
            Matchers.equalTo(new Object[] {true, true, true, true, 2})
        );
    }

    /**
     * A lowered atom that counts how often its λ runs.
     *
     * @since 0.78.0
     */
    private static final class Fake extends PhDefault implements Atom, Lowered {

        /**
         * How many times λ ran.
         */
        private final AtomicInteger count;

        /**
         * Whether the first run of λ fails.
         */
        private final boolean fragile;

        /**
         * Ctor.
         *
         * @param runs Counter of λ runs
         * @param breaks Whether the first run fails
         */
        Fake(final AtomicInteger runs, final boolean breaks) {
            super(new Attrs(new Attr(Phi.RHO, new AtRho())));
            this.count = runs;
            this.fragile = breaks;
        }

        @Override
        public Phi lambda() {
            if (this.fragile && this.count.incrementAndGet() == 1) {
                throw new ExFailure("the first run of λ fails on purpose");
            }
            if (!this.fragile) {
                this.count.incrementAndGet();
            }
            return new PhDefault(new byte[] {0, 0, 0, 0, 0, 0, 0, 42});
        }
    }

    /**
     * An atom written by hand, which must run on every take.
     *
     * @since 0.78.0
     */
    private static final class Handmade extends PhDefault implements Atom {

        /**
         * How many times λ ran.
         */
        private final AtomicInteger count;

        /**
         * Ctor.
         *
         * @param runs Counter of λ runs
         */
        Handmade(final AtomicInteger runs) {
            super(new Attrs());
            this.count = runs;
        }

        @Override
        public Phi lambda() {
            this.count.incrementAndGet();
            return new PhDefault(new byte[] {0, 0, 0, 0, 0, 0, 0, 42});
        }
    }

    /**
     * A lowered atom whose first λ run blocks, then fails.
     *
     * @since 0.78.0
     */
    private static final class Slow extends PhDefault implements Atom, Lowered {

        /**
         * How many times λ ran.
         */
        private final AtomicInteger count;

        /**
         * Signalled when the first run of λ is inside.
         */
        private final CountDownLatch entered;

        /**
         * Holds the first run of λ until the test lets it fail.
         */
        private final CountDownLatch release;

        /**
         * Ctor.
         *
         * @param runs Counter of λ runs
         * @param inside Signalled on entry to the first run
         * @param hold Holds the first run until released
         */
        Slow(
            final AtomicInteger runs, final CountDownLatch inside,
            final CountDownLatch hold
        ) {
            super(new Attrs(new Attr(Phi.RHO, new AtRho())));
            this.count = runs;
            this.entered = inside;
            this.release = hold;
        }

        @Override
        public Phi lambda() throws Exception {
            if (this.count.incrementAndGet() == 1) {
                this.entered.countDown();
                this.release.await(10, TimeUnit.SECONDS);
                throw new ExFailure("the first run of λ fails on purpose");
            }
            return new PhDefault(new byte[] {0, 0, 0, 0, 0, 0, 0, 42});
        }
    }
}
