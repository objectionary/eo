/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Arrays;

/**
 * What the atom "concat" of bytes does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EObytes$EOconcat}.</p>
 *
 * @since 0.78.0
 */
final class EObytes$EOconcatλ {

    private EObytes$EOconcatλ() {
    }

    /**
     * Put the bytes of the argument after the bytes.
     *
     * @param self The atom, with its parent and its argument
     * @return All the bytes together
     */
    static Phi lambda(final Phi self) {
        final byte[] head = Dataized.bytes(self.take("ρ"));
        final byte[] tail = Dataized.bytes(self.take("v🌵b"));
        final byte[] all = Arrays.copyOf(
            head, EObytes$EOconcatλ.size(head.length, tail.length)
        );
        System.arraycopy(tail, 0, all, head.length, tail.length);
        return Literal.bytes(all);
    }

    /**
     * Count the bytes of two arrays together.
     *
     * @param head How many bytes the first one has
     * @param tail How many bytes the second one has
     * @return The sum, if a Java array may be so long
     */
    static int size(final int head, final int tail) {
        if ((long) head + tail > Integer.MAX_VALUE) {
            throw new ExFailure(
                "Can't concatenate bytes of size %d with bytes of size %d: too big",
                head, tail
            );
        }
        return head + tail;
    }
}
