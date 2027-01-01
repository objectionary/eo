/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicInteger;

/**
 * An argument that is not calculated yet, which counts how often it is asked.
 *
 * @since 0.78.0
 */
final class Postponed implements Later {

    /**
     * The argument.
     */
    private final Phi value;

    /**
     * How many times it was asked.
     */
    private final AtomicInteger asked;

    Postponed(final Phi value) {
        this(value, new AtomicInteger());
    }

    Postponed(final Phi value, final AtomicInteger asked) {
        this.value = value;
        this.asked = asked;
    }

    @Override
    public Phi get() {
        this.asked.incrementAndGet();
        return this.value;
    }
}
