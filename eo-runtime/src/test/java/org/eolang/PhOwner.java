/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.concurrent.atomic.AtomicInteger;

/**
 * An object with a single attribute, which counts how often it is asked.
 *
 * @since 0.78.0
 */
final class PhOwner implements Phi {

    /**
     * Name of the attribute.
     */
    private final String attribute;

    /**
     * Value of the attribute.
     */
    private final Phi value;

    /**
     * How many times the attribute was asked.
     */
    private final AtomicInteger asked;

    PhOwner(final String attribute, final Phi value) {
        this(attribute, value, new AtomicInteger());
    }

    PhOwner(final String attribute, final Phi value, final AtomicInteger asked) {
        this.attribute = attribute;
        this.value = value;
        this.asked = asked;
    }

    @Override
    public Phi take(final String name) {
        if (!this.attribute.equals(name)) {
            throw new ExFailure("The owner was asked for \"%s\"", name);
        }
        this.asked.incrementAndGet();
        return this.value;
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        throw new ExFailure("The owner has no voids");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        throw new ExFailure("The owner has no voids");
    }

    @Override
    public Phi get() {
        return this;
    }
}
