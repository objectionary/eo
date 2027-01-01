/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Objects;
import org.eolang.sys.Cstring;
import org.eolang.sys.win32.Msvcrt;

/**
 * What the atom "env" of {@code win32} does.
 *
 * <p>It tells the value of an environment variable, as {@code getenv} of
 * msvcrt does.</p>
 *
 * <p>An empty value and a missing variable are not the same thing, so the code
 * says whether the variable is set at all. The value of a missing one is an
 * empty text.</p>
 *
 * @since 0.78.0
 */
final class EOwin32$EOenvλ {

    /**
     * Ctor.
     */
    private EOwin32$EOenvλ() {
    }

    /**
     * Read the variable.
     *
     * @param self The atom, with its argument
     * @return A filled {@code win32.env-return}
     */
    static Phi lambda(final Phi self) {
        final String name = new Cstring(
            "the 'name' attribute", self.take("v🌵name")
        ).it();
        final String value = Msvcrt.INSTANCE.getenv(name);
        return Phi.Φ.take("win32").take("env-return")
            .with(0, Literal.bool(value != null))
            .with(1, Literal.text(Objects.requireNonNullElse(value, "")));
    }
}
