/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import java.util.EnumSet;
import java.util.List;
import java.util.Set;

/**
 * Cross-argument inline-binding validation — §6.6 of the spec.
 *
 * <p>A same-indent group of application arguments holds one kind of
 * argument: all unbound, all bound by slot number, or all bound by
 * name (R-6.6.2), and binds no label twice (R-6.6.5); {@link Ties}
 * spells both rules. The receiver of a reversed dispatch is exempt
 * from them and cannot itself carry a binding (R-6.6.3).</p>
 *
 * <p>This class collects the small rule set as static helpers shared
 * by every line shape that reads an argument group — {@link
 * LnApplication}, {@link LnMethod}, {@link LnReversed}, and {@link
 * LnPipe}.</p>
 *
 * @since 0.1
 */
final class Bindings {

    /**
     * The parent kinds whose deeper children are application arguments,
     * so R-6.6.2 and R-6.6.5 govern the group they form.
     * An inline-phi formation is one of them: the block under a bare
     * {@code φ} is the argument group of the expression the line binds to
     * {@code φ}, and an application is no less one for being written with
     * an inline-phi suffix instead of a head (#7919).
     */
    private static final Set<Kind> TRACKED = EnumSet.of(
        Kind.HEAD, Kind.HMETHOD, Kind.VAPPLICATION, Kind.IDENTITY_OBJECT,
        Kind.PIPE_APPLICATION, Kind.COMPACT_TUPLE, Kind.VMETHOD, Kind.ONLY_PHI
    );

    /**
     * No instances.
     */
    private Bindings() {
    }

    /**
     * Verify that a horizontal argument group holds one kind of
     * argument and binds no label twice — R-6.6.2 and R-6.6.5.
     *
     * <p>The args must carry no binding at all, a slot number each, or
     * a name each, every label once. Throws a {@link ParseError} at the
     * column of the first arg that breaks either rule: one whose kind
     * differs from the first arg's, or whose label an earlier arg
     * already binds.</p>
     *
     * <p>An empty list or a single arg is always valid.</p>
     *
     * @param args The argument group
     * @param span Source span (for error positioning)
     */
    static void checkAllOrNothing(final List<Value> args, final Span span) {
        Ties ties = new Ties();
        for (final Value arg : args) {
            ties = ties.with(arg.tie(), span.line(), arg.pos());
        }
    }

    /**
     * Verify that a reversed-dispatch receiver carries no binding —
     * R-6.6.3.
     *
     * @param receiver The receiver value (first arg of a horizontal
     *  reversed line)
     * @param span Source span
     */
    static void checkReceiver(final Value receiver, final Span span) {
        if (receiver.bound()) {
            throw new ParseError(
                span.line(), receiver.pos(),
                "reversed-dispatch receiver cannot carry a binding"
            );
        }
    }

    /**
     * Reject a binding that a same-indent {@code .method} chain
     * continuation would attach through a bare-reversed receiver host —
     * R-6.6.3. When the chain being extended is the receiver of a
     * reversed dispatch, a binding on a later link names the whole
     * reversed expression, which is the same as binding the receiver.
     *
     * @param below The chain head's parent (what the upgrade would
     *  touch), or the stack's bottom sentinel when there is none
     * @param span Source span of the continuation line
     */
    static void checkReceiverUpgrade(final Level below, final Span span) {
        if (below.kind() == Kind.BARE_REVERSED && below.children() <= 1) {
            throw new ParseError(
                span.line(), span.indent(),
                "reversed-dispatch receiver cannot carry a binding"
            );
        }
    }

    /**
     * Observe a freshly-pushed child line's outer binding against its
     * parent context — cross-line R-6.6.2 / R-6.6.3 / R-6.6.5 / R-3.12.3.
     *
     * <p>For arg-bearing parents — every kind of {@link #TRACKED},
     * {@code VMETHOD} among them — the binding label joins the parent's
     * argument group, which rejects a second kind or a repeated label.
     * For {@code BARE_REVERSED} parents the first child is the receiver
     * (no binding allowed); subsequent children form the argument group.
     * For formation / top-level parents, any binding is rejected per
     * R-3.12.3. A {@code <T} alternative is no argument, so it joins no
     * group and carries no binding (R-3.17.6).</p>
     *
     * @param stack Indent stack (the new child is already on top)
     * @param outer Outer binding label, empty when the line carries none
     * @param span Source span of the child line
     */
    static void observeChild(final Stack stack, final String outer, final Span span) {
        final Level parent = stack.below();
        if (parent.recovered()) {
            Bindings.rejectAlternativeBinding(outer, span);
        } else if (parent.kind() == Kind.TOP_LEVEL || parent.kind() == Kind.BARE_FORMATION) {
            Bindings.rejectBinding(outer, span);
        } else if (parent.kind() == Kind.BARE_REVERSED) {
            Bindings.observeReversedChild(parent, outer, span);
        } else if (Bindings.tracksBindings(parent.kind())) {
            parent.observeBinding(outer, span);
        }
    }

    private static boolean tracksBindings(final Kind kind) {
        return Bindings.TRACKED.contains(kind);
    }

    private static void rejectBinding(final String outer, final Span span) {
        if (!outer.isEmpty()) {
            throw new ParseError(
                span.line(), span.indent(),
                "binding allowed only in argument position"
            );
        }
    }

    private static void rejectAlternativeBinding(final String outer, final Span span) {
        if (!outer.isEmpty()) {
            throw new ParseError(
                span.line(), span.indent(),
                "a `<T` alternative cannot carry a binding"
            );
        }
    }

    private static void observeReversedChild(
        final Level parent, final String outer, final Span span
    ) {
        if (parent.children() > 1) {
            parent.observeBinding(outer, span);
        } else if (!outer.isEmpty()) {
            throw new ParseError(
                span.line(), span.indent(),
                "reversed-dispatch receiver cannot carry a binding"
            );
        }
    }
}
