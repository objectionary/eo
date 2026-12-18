/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

/**
 * A line that ends with {@code <T} — the alternative of the expression
 * above it, §3.17 of the spec.
 *
 * <p>Form: {@code expr <T}, written as the last deeper-indent line under
 * an expression. The line is not an argument of that expression: it is
 * what the expression turns into when it terminates, so
 * {@code x.read} over {@code 100} and {@code 00-11-22 <T} means
 * {@code recovered} applied to {@code x.read 100} and {@code 00-11-22}.
 * The line itself, with the marker cut off, is any ordinary line shape,
 * which this one wraps: it is announced to the expression above before
 * the wrapped line is pushed under it, so that the push goes through an
 * expression closed for arguments, joins no argument group and no
 * tuple, and the wrapped object is then marked with
 * {@code @alternative}, which the {@code wrap-recoveries} reshape
 * consumes.</p>
 *
 * @since 0.64.0
 */
final class LnAlternative implements Line {

    /**
     * The line's source span, without the {@code <T} marker.
     */
    private final Span span;

    /**
     * The line the span classifies into on its own.
     */
    private final Line inner;

    /**
     * Ctor.
     *
     * @param source The source span, without the {@code <T} marker
     * @param line The line the span classifies into on its own
     */
    LnAlternative(final Span source, final Line line) {
        this.span = source;
        this.inner = line;
    }

    @Override
    public void into(final Stack stack, final Globals globals, final Emit emit) {
        if (this.span.head() == '.' || Tokens.fragileAhead(this.span.body(), 0)) {
            throw this.error("a method continuation cannot be a `<T` alternative");
        }
        if (this.span.head() == '|') {
            throw this.error("a pipe cannot be a `<T` alternative");
        }
        if (stack.empty() || stack.top().indent() + 2 >= this.span.indent()) {
            this.announce(stack);
        }
        this.inner.into(stack, globals, emit);
        final Level level = stack.top();
        if (level.named()) {
            throw this.error("a `<T` alternative cannot carry a name");
        }
        level.conclude();
        if (level.kind() == Kind.ONLY_PHI) {
            emit.outerAlternative();
        } else {
            emit.alternative();
        }
    }

    private void announce(final Stack stack) {
        final Level parent;
        if (!stack.empty() && stack.top().indent() < this.span.indent()) {
            parent = stack.top();
        } else {
            parent = stack.below();
        }
        if (parent.kind() == Kind.TOP_LEVEL) {
            throw this.error("a `<T` alternative must stand under the expression it recovers");
        }
        if (parent.kind() == Kind.BARE_FORMATION) {
            throw this.error("a `<T` alternative cannot stand directly inside a formation");
        }
        if ((parent.kind() == Kind.BARE_REVERSED || parent.kind() == Kind.ONLY_PHI)
            && !parent.taken()) {
            throw this.error(
                "a `<T` alternative cannot be the receiver of a reversed dispatch"
            );
        }
        if (parent.kind() != Kind.VOID) {
            parent.await(this.span.line(), this.span.indent());
        }
    }

    private ParseError error(final String message) {
        return new ParseError(this.span.line(), this.span.indent(), message);
    }
}
