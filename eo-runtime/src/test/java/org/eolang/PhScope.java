/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.function.UnaryOperator;

/**
 * An object with a single void, which decorates what is made of its argument.
 *
 * @since 0.78.0
 */
final class PhScope implements Phi {

    /**
     * What is made of the argument.
     */
    private final UnaryOperator<Phi> body;

    PhScope(final UnaryOperator<Phi> body) {
        this.body = body;
    }

    @Override
    public Phi take(final String name) {
        return PhTerminator.absent(this, "scope", name);
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return new PhRun(self -> this.body.apply(obj.get()));
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return this.with(0, obj);
    }

    @Override
    public Phi get() {
        return this;
    }
}
