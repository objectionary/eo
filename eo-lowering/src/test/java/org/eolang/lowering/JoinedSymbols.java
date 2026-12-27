/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.util.stream.Collectors;
import java.util.stream.IntStream;

/**
 * A binary tree of forks in the protocol of an entry, where every fork joins
 * the symbols of the two forks under it, and the forks at the bottom join the
 * voids of the entry.
 *
 * @since 0.64.0
 */
final class JoinedSymbols {

    /**
     * How many forks are in the tree.
     */
    private final int count;

    /**
     * Ctor.
     *
     * @param count How many forks are in the tree
     */
    JoinedSymbols(final int count) {
        this.count = count;
    }

    /**
     * The body of the protocol.
     *
     * @return The XML of the steps, one after another
     */
    String xml() {
        return String.join(
            "",
            IntStream.range(0, this.count)
                .mapToObj(idx -> this.fork(this.count - idx))
                .collect(Collectors.joining()),
            "<manufactured meta=\"𝛿·0·1\">𝜎11</manufactured>"
        );
    }

    private String fork(final int index) {
        return String.format(
            String.join(
                "",
                "<evaluate λ=\"L_bytes_eq\" by=\"morph\" at=\"Φ.a🌵1\">",
                "<dataize at=\"Φ.a🌵2\"><manufactured meta=\"𝛿·1·1\">𝜎5</manufactured></dataize>",
                "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><dataize at=\"Φ.a🌵3\">",
                "<dataized meta=\"𝛿·1·2\" number=\"%1$d.0\">%2$s</dataized></dataize>",
                "<bound meta=\"𝛿2·1\">𝛿·1·2</bound><minted symbol=\"𝜎%3$d\">𝜎5 %2$s</minted>",
                "</evaluate><evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.a🌵4\">",
                "<dataize at=\"Φ.a🌵5\"><manufactured meta=\"𝛿·2·1\">𝜎%3$d</manufactured></dataize>",
                "<bound meta=\"𝛿1·2\">𝛿·2·1</bound>",
                "<joined symbol=\"𝜎%4$d\" on=\"𝛿1·2\" left=\"𝜎%5$d\" right=\"𝜎%6$d\"/></evaluate>"
            ),
            index,
            String.format("%016X", Double.doubleToLongBits(index))
                .replaceAll("(..)(?!$)", "$1-"),
            100_000 + index, 10 + index, this.child(2 * index), this.child(2 * index + 1)
        );
    }

    private int child(final int index) {
        final int symbol;
        if (index > this.count) {
            symbol = 4 + index % 2;
        } else {
            symbol = 10 + index;
        }
        return symbol;
    }
}
