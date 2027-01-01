/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicInteger;

/**
 * An atom without voids, which counts how often its λ runs.
 *
 * @since 0.78.0
 */
final class PhAtom implements Atom {

    /**
     * Result of the λ.
     */
    private final Phi result;

    /**
     * How many times the λ ran.
     */
    private final AtomicInteger runs;

    PhAtom(final Phi result, final AtomicInteger runs) {
        this.result = result;
        this.runs = runs;
    }

    @Override
    public Phi lambda() {
        this.runs.incrementAndGet();
        return this.result;
    }

    @Override
    public Phi take(final String name) {
        return this.lambda().take(name);
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        throw new ExFailure("The atom has no voids");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        throw new ExFailure("The atom has no voids");
    }

    @Override
    public Phi get() {
        return this;
    }
}
