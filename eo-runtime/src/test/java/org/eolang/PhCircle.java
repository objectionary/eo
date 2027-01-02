/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An object that decorates itself.
 *
 * @since 0.78.0
 */
final class PhCircle implements Phi {

    @Override
    public Phi take(final String name) {
        return this;
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return Voids.refused(pos, "circle");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return Voids.refused(name, "circle");
    }

    @Override
    public Phi get() {
        return this;
    }
}
