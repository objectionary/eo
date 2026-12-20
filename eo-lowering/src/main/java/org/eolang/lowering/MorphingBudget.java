/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import java.io.IOException;
import java.time.Duration;
import org.cactoos.Proc;

/**
 * Time for morphing one entry, with a stricter loop limit after a timeout.
 *
 * @since 0.69.0
 */
final class MorphingBudget implements Proc<MorphingBudget.Attempt> {

    /**
     * Time available to the entry.
     */
    private final Duration time;

    /**
     * Number of permitted loop re-entries in the first attempt.
     */
    private final int loops;

    /**
     * Locator of the entry.
     */
    private final String locator;

    /**
     * Whether inference gives the entry one exact primitive result type.
     */
    private final boolean primitive;

    /**
     * New budget.
     *
     * @param span Time available
     * @param again Loop re-entries initially permitted
     * @param loc Locator of the entry
     * @param known Whether the result has an exact primitive type
     */
    MorphingBudget(final Duration span, final int again, final String loc, final boolean known) {
        this.time = span;
        this.loops = again;
        this.locator = loc;
        this.primitive = known;
    }

    @Override
    public void exec(final Attempt attempt) throws IOException {
        final Duration spare = this.reserve();
        final Duration first = this.time.minus(spare);
        try {
            attempt.run(this.loops, first);
        } catch (final KilledException ex) {
            if (spare.isZero()) {
                throw ex;
            }
            Logger.info(
                this, "Retrying %s without loop re-entry after a %[ms]s timeout",
                this.locator, first.toMillis()
            );
            attempt.run(0, spare);
        }
    }

    private Duration reserve() {
        final long seconds = this.time.toSeconds();
        final Duration spare;
        if (this.primitive && this.loops > 0 && seconds >= 2L) {
            spare = Duration.ofSeconds(1L + (seconds - 1L) / 4L);
        } else {
            spare = Duration.ZERO;
        }
        return spare;
    }

    /**
     * One attempt at morphing an entry.
     *
     * @since 0.69.0
     */
    @FunctionalInterface
    interface Attempt {

        /**
         * Morph the entry.
         *
         * @param loops Permitted loop re-entries
         * @param budget Time for this attempt
         * @throws IOException If the attempt failed
         */
        void run(int loops, Duration budget) throws IOException;
    }
}
