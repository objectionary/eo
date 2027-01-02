/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Arrays;

/**
 * What the atom "slice" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOslice}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOsliceλ {

    private EObytes$EOsliceλ() {
    }

    /**
     * Take a part of the bytes.
     *
     * @param self The atom, with its parent and its arguments
     * @return The part, or what "cant-slice" says if the bytes end before it does
     */
    static Phi lambda(final Phi self) {
        final byte[] bytes = Dataized.bytes(self.take("ρ"));
        final int start = Expect.natural("the 'start' attribute", self.take("v🌵start"));
        final int len = Expect.natural("the 'len' attribute", self.take("v🌵len"));
        final Phi result;
        if ((long) start + len > bytes.length) {
            result = self.take("v🌵cant-slice").with(
                0,
                Literal.text(
                    String.format(
                        "cannot slice '%d' bytes from offset '%d' of bytes of size %d",
                        len, start, bytes.length
                    )
                )
            );
        } else {
            result = Literal.bytes(Arrays.copyOfRange(bytes, start, start + len));
        }
        return result;
    }
}
