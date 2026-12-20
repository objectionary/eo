/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import com.jcabi.matchers.XhtmlMatchers;
import org.hamcrest.MatcherAssert;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.xembly.Directives;
import org.xembly.Xembler;

/**
 * Test case for {@link LnMethod}.
 *
 * @since 0.1
 */
final class LnMethodTest {

    @Test
    void rejectsAChainOfContinuationsDeeperThanTheLimit() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo > x", 1))
            .into(stack, new Globals(), new Emit());
        for (int line = 2; line <= Stack.DEEPEST + 1; line = line + 1) {
            new LnMethod(new Span(".bar", line)).into(stack, new Globals(), new Emit());
        }
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span(".bar", Stack.DEEPEST + 2))
                .into(stack, new Globals(), new Emit()),
            "a chain spelled as `.method` continuation lines must stop at the depth limit of R-3.5.3c, the way one spelled on a single line does"
        );
    }

    @Test
    void rejectsAChainWhoseContinuationsFollowHorizontalHops() {
        final Stack stack = new Stack();
        new LnApplication(new Span(String.format("foo%s > x", ".bar".repeat(Stack.DEEPEST)), 1))
            .into(stack, new Globals(), new Emit());
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span(".bar", 2))
                .into(stack, new Globals(), new Emit()),
            "the hops a line spells on itself and the ones its continuation lines bring must count toward one limit, since both become levels of the same tree"
        );
    }

    @Test
    void rejectsAtTopLevel() {
        final Stack stack = new Stack();
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span(".bar", 1))
                .into(stack, new Globals(), new Emit()),
            "a `.method` line with an empty stack must be rejected per R-5.2.10"
        );
    }

    @Test
    void rejectsAfterHorizontallyCompletedPredecessor() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo a b > x", 1))
            .into(stack, new Globals(), new Emit());
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span(".bar", 2))
                .into(stack, new Globals(), new Emit()),
            "a `.method` line after a happlication must be rejected per R-5.2.3(b)"
        );
    }

    @Test
    void extendsHeadToVmethodKind() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo > x", 1))
            .into(stack, new Globals(), new Emit());
        new LnMethod(new Span(".bar > y", 2))
            .into(stack, new Globals(), new Emit());
        MatcherAssert.assertThat(
            "a `.method` continuation must promote the same-indent top to VMETHOD",
            stack.top().kind(),
            Matchers.equalTo(Kind.VMETHOD)
        );
    }

    @Test
    void leavesVmethodOpenForFurtherContinuations() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), new Emit());
        new LnMethod(new Span(".bar", 2))
            .into(stack, new Globals(), new Emit());
        MatcherAssert.assertThat(
            "vmethod must stay OPEN so further .method continuations can extend the chain",
            stack.top().openness(),
            Matchers.equalTo(Openness.OPEN)
        );
    }

    @Test
    void closesChainOnHargsContinuation() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), new Emit());
        new LnMethod(new Span(".bar 42", 2))
            .into(stack, new Globals(), new Emit());
        MatcherAssert.assertThat(
            "a .method continuation with horizontal args must promote the kind to VMETHOD_HARGS",
            stack.top().kind(),
            Matchers.equalTo(Kind.VMETHOD_HARGS)
        );
    }

    @Test
    void marksHargsContinuationHorizontallyCompleted() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), new Emit());
        new LnMethod(new Span(".bar 42", 2))
            .into(stack, new Globals(), new Emit());
        MatcherAssert.assertThat(
            "VMETHOD_HARGS must be HCOMPLETED so no further extension is allowed",
            stack.top().openness(),
            Matchers.equalTo(Openness.HCOMPLETED)
        );
    }

    @Test
    void emitsFlatSiblingForLink() {
        final Emit emit = new Emit();
        final Stack stack = new Stack((level, naming) -> emit.close());
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), emit);
        new LnMethod(new Span(".bar > x", 2))
            .into(stack, new Globals(), emit);
        emit.close();
        MatcherAssert.assertThat(
            "a .method continuation must emit a sibling <o>, not nest inside the predecessor",
            LnMethodTest.render(emit),
            XhtmlMatchers.hasXPaths(
                "/object/o[@base='foo']",
                "/object/o[@base='.bar' and @method='' and @name='x']"
            )
        );
    }

    @Test
    void recordsDotColumnForChainLink() {
        final Emit emit = new Emit();
        final Stack stack = new Stack();
        new LnFormation(new Span("[] > parent", 1))
            .into(stack, new Globals(), emit);
        new LnApplication(new Span("  foo", 2))
            .into(stack, new Globals(), emit);
        new LnMethod(new Span("  .bar > x", 3))
            .into(stack, new Globals(), emit);
        emit.close();
        emit.close();
        MatcherAssert.assertThat(
            "the chain link's @pos must equal the column of the leading dot per R-9.1.3",
            LnMethodTest.render(emit),
            XhtmlMatchers.hasXPath("//o[@base='.bar' and @pos='2']")
        );
    }

    @Test
    void marksLevelNamedWhenContinuationCarriesSuffix() {
        final Stack stack = new Stack();
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), new Emit());
        new LnMethod(new Span(".bar > x", 2))
            .into(stack, new Globals(), new Emit());
        MatcherAssert.assertThat(
            "a continuation carrying `> name` must flip the level's named flag",
            stack.top().named(),
            Matchers.is(true)
        );
    }

    @Test
    void emitsHargsAsChildrenOfLastLink() {
        final Emit emit = new Emit();
        final Stack stack = new Stack((level, naming) -> emit.close());
        new LnApplication(new Span("foo", 1))
            .into(stack, new Globals(), emit);
        new LnMethod(new Span(".bar 42 > x", 2))
            .into(stack, new Globals(), emit);
        emit.close();
        MatcherAssert.assertThat(
            "horizontal args on a .method line must nest inside the link's <o>",
            LnMethodTest.render(emit),
            XhtmlMatchers.hasXPath("/object/o[@base='.bar']/o[@base='Φ.number']")
        );
    }

    @Test
    void rejectsAttributeWithoutPrecedingBlankLine() {
        final Emit emit = new Emit();
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        new LnApplication(new Span("foo", 1)).into(stack, globals, emit);
        new LnMethod(new Span(".bar +> t", 2)).into(stack, globals, emit);
        emit.close();
        MatcherAssert.assertThat(
            "a `+>` test attribute on a method-continuation line with no blank line above must emit an R-6.5.3 error",
            LnMethodTest.render(emit),
            XhtmlMatchers.hasXPath("/object/errors/error[@line='2']")
        );
    }

    @Test
    void rejectsContinuationOnTruthyAttribute() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        stack.push(0, 1, Kind.BARE_FORMATION, Openness.OPEN);
        globals.blank();
        new LnFormation(new Span("  ++> t", 2)).into(stack, globals, new Emit());
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span("  .bar > x", 3))
                .into(stack, globals, new Emit()),
            "a `.method` continuation on a test attribute must be rejected per R-6.3.3"
        );
    }

    @Test
    void acceptsAttributeAfterBlankLine() {
        final Emit emit = new Emit();
        final Stack stack = new Stack();
        stack.push(0, 1, Kind.BARE_FORMATION, Openness.OPEN);
        final Globals globals = new Globals();
        new LnApplication(new Span("  foo", 1)).into(stack, globals, emit);
        globals.blank();
        new LnMethod(new Span("  .bar +> t", 2)).into(stack, globals, emit);
        emit.close();
        MatcherAssert.assertThat(
            "a `+>` test attribute on a method-continuation line preceded by one blank line must not emit any error",
            LnMethodTest.render(emit),
            Matchers.not(XhtmlMatchers.hasXPath("/object/errors"))
        );
    }

    @Test
    void rejectsContinuationOnVoidAttribute() {
        final Stack stack = new Stack();
        final Globals globals = new Globals();
        stack.push(0, 1, Kind.BARE_FORMATION, Openness.OPEN);
        new LnVoid(new Span("  ? > v", 2)).into(stack, globals, new Emit());
        Assertions.assertThrows(
            ParseError.class,
            () -> new LnMethod(new Span("  .foo > y", 3))
                .into(stack, globals, new Emit()),
            "a `.method` continuation on a void attribute must be rejected, since a void declares an attribute and is not an expression to dispatch on"
        );
    }

    private static String render(final Emit emit) {
        return new Xembler(
            new Directives().add("object").append(emit.directives())
        ).xmlQuietly();
    }
}
