/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import com.jcabi.log.Logger;
import java.io.IOException;
import org.cactoos.Proc;

/**
 * Firings for morphing one entry, with a stricter loop limit once they are
 * spent.
 *
 * <p>The retry must never depend on the clock. Otherwise a busy computer
 * makes another atom from the same sources. So, a run out of its time is
 * never retried here.</p>
 *
 * @since 0.69.0
 */
final class MorphingBudget implements Proc<MorphingBudget.Attempt> {

    /**
     * Number of atoms the first attempt may fire, or zero for no limit.
     */
    private final int firings;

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
     * @param cap Atoms the first attempt may fire, or zero for no limit
     * @param again Loop re-entries initially permitted
     * @param loc Locator of the entry
     * @param known Whether the result has an exact primitive type
     */
    MorphingBudget(final int cap, final int again, final String loc, final boolean known) {
        this.firings = cap;
        this.loops = again;
        this.locator = loc;
        this.primitive = known;
    }

    @Override
    public void exec(final Attempt attempt) throws IOException {
        if (this.primitive && this.loops > 0) {
            try {
                attempt.run(this.loops, this.firings);
            } catch (final SpentException ex) {
                Logger.info(
                    this, "Retrying %s without loop re-entry after %d firings",
                    this.locator, this.firings
                );
                attempt.run(0, 0);
            }
        } else {
            attempt.run(this.loops, 0);
        }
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
         * @param firings Atoms this attempt may fire, or zero for no limit
         * @throws IOException If the attempt failed
         */
        void run(int loops, int firings) throws IOException;
    }
}
