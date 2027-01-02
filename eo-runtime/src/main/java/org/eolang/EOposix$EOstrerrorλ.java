/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import org.eolang.posix.Strerror;

/**
 * What the atom "strerror" of {@code posix} does.
 *
 * <p>It turns an error code into the message that the operating system has for
 * it, as {@code strerror(3)} does.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOstrerrorλ {

    /**
     * Ctor.
     */
    private EOposix$EOstrerrorλ() {
    }

    /**
     * Look the message up.
     *
     * @param self The atom, with its argument
     * @return The message
     */
    static Phi lambda(final Phi self) {
        final int code = Expect.integer("the 'code' attribute", self.take("v🌵code"));
        return Literal.text(new Strerror(code).it());
    }
}
