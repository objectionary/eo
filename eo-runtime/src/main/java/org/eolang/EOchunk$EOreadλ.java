/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang;

import java.util.Optional;

/**
 * What the atom "read" of a chunk of memory does.
 *
 * <p>This is the only part of the atom that a person writes. Its voids and its
 * parent are known from EO, so they are in {@code EOchunk$EOread}.</p>
 *
 * @since 0.78.0
 */
final class EOchunk$EOreadλ {

    private EOchunk$EOreadλ() {
    }

    /**
     * Read a part of the chunk.
     *
     * @param self The atom, with its parent and its arguments
     * @return The part, or what "cant-read" says if the chunk ends before it does
     */
    static Phi lambda(final Phi self) {
        final int identifier = Expect.natural(
            "the 'id' attribute", self.take("ρ").take("id")
        );
        final int offset = Expect.natural("the 'offset' attribute", self.take("v🌵offset"));
        final int length = Expect.natural("the 'length' attribute", self.take("v🌵length"));
        final Fetched fetched = Heaps.INSTANCE.fetched(identifier, offset, length);
        final Optional<byte[]> data = fetched.bytes();
        final Phi result;
        if (data.isPresent()) {
            result = Literal.bytes(data.get());
        } else {
            result = self.take("v🌵cant-read").with(
                0,
                Literal.text(
                    String.format(
                        "Can't read '%d' bytes from offset '%d', because only '%d' are allocated",
                        length, offset, fetched.size()
                    )
                )
            );
        }
        return result;
    }
}
