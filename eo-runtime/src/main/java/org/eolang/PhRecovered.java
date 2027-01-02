/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An object that has an alternative.
 *
 * <p>Nobody checks the value in advance. When an attribute is needed, it is
 * taken from the value, and when data is needed, the value is dataized. If that
 * ends with a terminator, the same is done with the alternative.</p>
 *
 * <p>An attribute that the value doesn't have is not a failure of the
 * value, so the alternative is not asked for it.</p>
 *
 * @since 0.78.0
 */
final class PhRecovered implements Atom {

    /**
     * The atom "recovered", which has the value and the alternative.
     */
    private final Phi self;

    /**
     * Ctor.
     *
     * @param self The atom "recovered", which has the value and the alternative
     */
    PhRecovered(final Phi self) {
        this.self = self;
    }

    @Override
    public Phi take(final String name) {
        final Phi found = this.taken("v🌵value", name);
        final Phi result;
        if (found instanceof PhTerminator terminator && !terminator.lacks(this, name)) {
            result = this.taken("v🌵alternative", name);
        } else {
            result = found;
        }
        return result;
    }

    @Override
    public Phi with(final int pos, final Later obj) {
        return Voids.refused(pos, "recovered");
    }

    @Override
    public Phi with(final String name, final Later obj) {
        return Voids.refused(name, "recovered");
    }

    @Override
    public Phi get() {
        return this;
    }

    @Override
    public Phi lambda() {
        final Phi end = Normalized.phi(this.self.take("v🌵value"));
        final Phi result;
        if (end instanceof PhTerminator) {
            result = this.self.take("v🌵alternative");
        } else {
            result = end;
        }
        return result;
    }

    private Phi taken(final String from, final String name) {
        return Decorated.take(this, "recovered", this.self.take(from), name);
    }
}
