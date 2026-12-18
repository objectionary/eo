/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Test case for {@link LnAlternative}.
 *
 * @since 0.64.0
 */
final class LnAlternativeTest {

    @Test
    void passesThroughHorizontalApplication() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        final Emit emit = new Emit();
        new LnFormation(new Span("[] > foo", 1)).into(stack, globals, emit);
        new LnApplication(new Span("  bar 42 > @", 2)).into(stack, globals, emit);
        final Span span = new Span("    7", 3);
        new LnAlternative(span, new LnApplication(span)).into(stack, globals, emit);
        MatcherAssert.assertThat(
            "the alternative must be pushed under a horizontal application, but it wasnt",
            stack.top().indent(),
            Matchers.equalTo(4)
        );
    }

    @Test
    void marksTheParentRecovered() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        final Emit emit = new Emit();
        new LnFormation(new Span("[] > foo", 1)).into(stack, globals, emit);
        new LnApplication(new Span("  bar > @", 2)).into(stack, globals, emit);
        final Span span = new Span("    7", 3);
        new LnAlternative(span, new LnApplication(span)).into(stack, globals, emit);
        MatcherAssert.assertThat(
            "the expression above the alternative must become recovered, but it didnt",
            stack.below().recovered(),
            Matchers.is(true)
        );
    }

    @Test
    void rejectsAlternativeInFormationBody() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        final Emit emit = new Emit();
        new LnFormation(new Span("[] > foo", 1)).into(stack, globals, emit);
        final Span span = new Span("  7", 2);
        MatcherAssert.assertThat(
            "an alternative right inside a formation must be rejected, but it wasnt",
            Assertions.assertThrows(
                ParseError.class,
                () -> new LnAlternative(span, new LnApplication(span))
                    .into(stack, globals, emit)
            ).getMessage(),
            Matchers.equalTo("a `<T` alternative cannot stand directly inside a formation")
        );
    }

    @Test
    void rejectsSecondAlternative() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        final Emit emit = new Emit();
        new LnFormation(new Span("[] > foo", 1)).into(stack, globals, emit);
        new LnApplication(new Span("  bar > @", 2)).into(stack, globals, emit);
        final Span first = new Span("    7", 3);
        new LnAlternative(first, new LnApplication(first)).into(stack, globals, emit);
        final Span second = new Span("    8", 4);
        MatcherAssert.assertThat(
            "a second alternative of one expression must be rejected, but it wasnt",
            Assertions.assertThrows(
                ParseError.class,
                () -> new LnAlternative(second, new LnApplication(second))
                    .into(stack, globals, emit)
            ).getMessage(),
            Matchers.equalTo("an expression may have only one `<T` alternative")
        );
    }

    @Test
    void rejectsNamedAlternative() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        final Emit emit = new Emit();
        new LnFormation(new Span("[] > foo", 1)).into(stack, globals, emit);
        new LnApplication(new Span("  bar > @", 2)).into(stack, globals, emit);
        final Span span = new Span("    7 > seven", 3);
        MatcherAssert.assertThat(
            "a named alternative must be rejected, but it wasnt",
            Assertions.assertThrows(
                ParseError.class,
                () -> new LnAlternative(span, new LnApplication(span))
                    .into(stack, globals, emit)
            ).getMessage(),
            Matchers.equalTo("a `<T` alternative cannot carry a name")
        );
    }
}
