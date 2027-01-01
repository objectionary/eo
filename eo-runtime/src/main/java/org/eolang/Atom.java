/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * An EO object with λ, a body written in Java.
 *
 * <p>An atom decorates nothing. The way to its data goes through the result of
 * λ, which runs again on every dataization, since it may have side effects. A
 * regular object has no λ and goes through the object it decorates.</p>
 *
 * @since 0.36.0
 */
public interface Atom extends Phi {

    /**
     * Run the body.
     *
     * @return The result, or a terminator if the body failed
     */
    Phi lambda();
}
