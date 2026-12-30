/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import java.util.List;

/**
 * The object the arguments of an application go to: its head with the
 * {@code .method} chain behind it (§3.6 of the spec).
 *
 * <p>Two heads take no arguments: a formation in parentheses
 * (R-3.10.10a) and the identity object {@code I} (R-3.16.1). An argument
 * would land inside the formation, next to its voids and its φ. When a
 * method is called on one of them, the argument belongs to the method, so
 * {@code (5 > [x]).plus 1} and {@code I.eq 5} are fine. Extra parentheses
 * change nothing: {@code ((5 > [x])) 1} is refused as {@code (5 > [x]) 1}
 * is.</p>
 *
 * <p>Every place that reads a head with its arguments asks this class:
 * {@link LnApplication}, {@link LnCompactTuple}, {@link LnOnlyPhi} and
 * {@link Emissions#expression}. The {@code *N} marker of a compact tuple
 * is an argument too, since the head gets the tuple in any case.</p>
 *
 * @since 0.64.0
 */
final class Callee {

    /**
     * The head value.
     */
    private final Value head;

    /**
     * The {@code .method} chain after the head (may be empty).
     */
    private final List<MethodChain> chain;

    /**
     * The source line of the head.
     */
    private final int line;

    /**
     * Ctor.
     *
     * @param value The head value
     * @param links The dispatch chain
     * @param row The source line
     */
    Callee(final Value value, final List<MethodChain> links, final int row) {
        this.head = value;
        this.chain = links;
        this.line = row;
    }

    /**
     * Refuse an argument, at the column of the head, when this object
     * takes none.
     */
    void check() {
        if (this.closed()) {
            final String reason;
            if (this.identity()) {
                reason = Emissions.NO_IDENTITY_ARGS;
            } else {
                reason = Emissions.NO_FORMATION_ARGS;
            }
            throw new ParseError(this.line, this.head.pos(), reason);
        }
    }

    /**
     * Whether this object takes no arguments.
     *
     * @return True for a formation in parentheses or {@code I} that no
     *  method is called on
     */
    boolean closed() {
        return this.chain.isEmpty() && (this.identity() || this.core().formation());
    }

    /**
     * Whether the head is the identity object {@code I}, in parentheses or
     * not.
     *
     * @return True for {@code I}, {@code ( I )}, {@code (( I ))} and so on
     */
    boolean identity() {
        return this.core().identity();
    }

    private Value core() {
        Value core = this.head;
        while (core.group() && !core.formation()) {
            final Tokens tokens = core.inside(this.line);
            final Value inner = tokens.readValue();
            if (!tokens.tail().isBlank()) {
                break;
            }
            core = inner;
        }
        return core;
    }
}
