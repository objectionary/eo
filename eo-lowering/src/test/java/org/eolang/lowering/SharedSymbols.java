/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.lowering;

import java.util.stream.Collectors;
import java.util.stream.IntStream;

/**
 * A chain of operations in the protocol of an entry, where every one of them
 * reads the symbol of the previous one twice. The number of the paths through
 * the chain doubles with every operation in it.
 *
 * @since 0.64.0
 */
final class SharedSymbols {

    /**
     * How many operations are in the chain.
     */
    private final int depth;

    /**
     * Ctor.
     *
     * @param depth How many operations are in the chain
     */
    SharedSymbols(final int depth) {
        this.depth = depth;
    }

    /**
     * The body of the protocol.
     *
     * @return The XML of the steps, one after another
     */
    String xml() {
        return String.join(
            "",
            "<evaluate λ=\"L_number_twice\" by=\"morph\" at=\"Φ.l🌵.e2\">",
            "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·1·1\">𝜎4</manufactured></dataize>",
            "<bound meta=\"𝛿1·1\">𝛿·1·1</bound><minted symbol=\"𝜎10\">𝜎4</minted></evaluate>",
            IntStream.range(10, 10 + this.depth)
                .mapToObj(SharedSymbols::sum)
                .collect(Collectors.joining()),
            String.format("<manufactured meta=\"𝛿·0·1\">𝜎%d</manufactured>", 10 + this.depth)
        );
    }

    private static String sum(final int index) {
        return String.format(
            String.join(
                "",
                "<evaluate λ=\"L_number_plus\" by=\"morph\" at=\"Φ.l🌵.e2\">",
                "<dataize at=\"ξ.ρ\"><manufactured meta=\"𝛿·%1$d·1\">𝜎%1$d</manufactured></dataize>",
                "<bound meta=\"𝛿1·%1$d\">𝛿·%1$d·1</bound>",
                "<dataize at=\"ξ.v🌵b\"><manufactured meta=\"𝛿·%1$d·2\">𝜎%1$d</manufactured></dataize>",
                "<bound meta=\"𝛿2·%1$d\">𝛿·%1$d·2</bound>",
                "<minted symbol=\"𝜎%2$d\">𝜎%1$d 𝜎%1$d</minted></evaluate>"
            ),
            index, index + 1
        );
    }
}
