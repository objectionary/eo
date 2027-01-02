/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.function.UnaryOperator;

/**
 * An atom without voids, which runs its λ the way a generated one does.
 *
 * @since 0.78.0
 */
final class PhRun implements Atom {

    /**
     * What the atom does.
     */
    private final UnaryOperator<Phi> body;

    PhRun(final UnaryOperator<Phi> body) {
        this.body = body;
    }

    @Override
    public Phi lambda() {
        return Executed.phi(this, this.body);
    }

    @Override
    public Phi take(final String name) {
        return this.lambda().take(name);
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return Voids.refused(pos, "run");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return Voids.refused(name, "run");
    }

    @Override
    public Phi get() {
        return this;
    }
}
