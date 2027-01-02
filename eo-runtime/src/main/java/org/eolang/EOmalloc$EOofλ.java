/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

/**
 * What the atom "of" of "malloc" does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids are known
 * from EO, so they are in {@code EOmalloc$EOof}.</p>
 *
 * @since 0.78.0
 */
final class EOmalloc$EOofλ {

    private EOmalloc$EOofλ() {
    }

    /**
     * Allocate memory, let the scope use it, and free it afterwards.
     *
     * <p>The scope is dataized here, while the memory is still allocated.</p>
     *
     * @param self The atom, with its arguments
     * @return The bytes of the scope
     */
    static Phi lambda(final Phi self) {
        return Heaps.INSTANCE.malloc(
            Expect.natural("the 'size' attribute", self.take("v🌵size")),
            identifier -> Literal.bytes(
                Dataized.bytes(
                    self.take("v🌵scope").with(
                        0, Phi.Φ.take("chunk").with(0, Literal.number(identifier))
                    )
                )
            )
        );
    }
}
