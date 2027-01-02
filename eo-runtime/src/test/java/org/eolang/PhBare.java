/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An object that has no attributes, no voids, and decorates nothing.
 *
 * @since 0.78.0
 */
final class PhBare implements Phi {

    /**
     * Name of the object.
     */
    private final String title;

    PhBare(final String title) {
        this.title = title;
    }

    @Override
    public Phi take(final String name) {
        return PhTerminator.absent(this, this.title, name);
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return Voids.refused(pos, this.title);
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return Voids.refused(name, this.title);
    }

    @Override
    public Phi get() {
        return this;
    }
}
