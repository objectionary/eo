/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Objects;
import org.eolang.posix.CStdLib;
import org.eolang.sys.Cstring;

/**
 * What the atom "env" of {@code posix} does.
 *
 * <p>It tells the value of an environment variable, as {@code getenv(3)}
 * does.</p>
 *
 * <p>An empty value and a missing variable are not the same thing, so the code
 * says whether the variable is set at all. The value of a missing one is an
 * empty text.</p>
 *
 * @since 0.78.0
 */
final class EOposix$EOenvλ {

    /**
     * Ctor.
     */
    private EOposix$EOenvλ() {
    }

    /**
     * Read the variable.
     *
     * @param self The atom, with its argument
     * @return A filled {@code posix.env-return}
     */
    static Phi lambda(final Phi self) {
        final String name = new Cstring(
            "the 'name' attribute", self.take("v🌵name")
        ).it();
        final String value = CStdLib.INSTANCE.getenv(name);
        return Phi.Φ.take("posix").take("env-return")
            .with(0, Literal.bool(value != null))
            .with(1, Literal.text(Objects.requireNonNullElse(value, "")));
    }
}
