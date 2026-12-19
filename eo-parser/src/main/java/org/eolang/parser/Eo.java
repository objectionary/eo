/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import org.xembly.Directive;

/**
 * An EO program — the top-level entry of the spec-driven parser.
 *
 * <p>Wraps EO source text and exposes the parsed XMIR as an iterable of
 * Xembly {@link Directive}s. The walk is single-pass: each {@link Span}
 * from {@link Source} is classified into a {@link Line} per Appendix B
 * of the spec, then dispatched into the shared {@link Stack},
 * {@link Globals}, and {@link Emit} state. Recovery (§7) is line-local
 * — a {@link ParseError} is caught, the line's directives are rolled
 * back to a {@link Emit#savepoint()}, the error is emitted, and the
 * block nested under the failed line is skipped up to the point
 * {@link Recovery} names.</p>
 *
 * <p>This is the analogue of {@code EoSyntax} on the ANTLR side, but
 * with no parser-grammar dependency: classification, validation, and
 * emission all happen here against the spec rules directly.</p>
 *
 * @since 0.1
 */
final class Eo implements Iterable<Directive> {

    /**
     * What a line indented with a tab is told, wherever it is written.
     */
    static final String TAB = "tab character in leading whitespace";

    /**
     * What a line indented with neither a space nor a tab is told.
     */
    static final String ALIEN = "invalid character in leading whitespace";

    /**
     * What a line with a space at its end is told, wherever it is written.
     */
    private static final String TRAILING = "trailing whitespace at end of line";

    /**
     * Raw EO source text.
     */
    private final String source;

    /**
     * Ctor.
     *
     * @param text The EO program text
     */
    Eo(final String text) {
        this.source = text;
    }

    @Override
    public Iterator<Directive> iterator() {
        return this.directives().iterator();
    }

    /**
     * Walk the source and accumulate directives.
     *
     * @return Directives in source order
     */
    Iterable<Directive> directives() {
        final Globals globals = new Globals();
        final List<Span> spans = new ArrayList<>(10);
        new Source(this.source).forEach(spans::add);
        final Emit emit = new Emit(spans);
        final Stack stack = new Stack(
            (level, naming) -> Eo.checkOnClose(level, emit, naming),
            parent -> Eo.beforeChild(parent, emit)
        );
        final Recovery recovery = new Recovery(spans);
        int tail = spans.size();
        while (tail > 0 && spans.get(tail - 1).blank()) {
            tail = tail - 1;
        }
        int idx = 0;
        while (idx < spans.size()) {
            final Span span = spans.get(idx);
            final int carriage = span.text().indexOf('\r');
            if (carriage >= 0) {
                emit.error(
                    span.line(), carriage, "standalone carriage return is not a line ending"
                );
                idx = recovery.after(idx);
            } else if (!globals.inTextBlock() && !span.trailing()
                && Eo.opensBytes(spans, idx)) {
                idx = Eo.mergeBytesContinuation(spans, idx, stack, globals, emit, recovery);
            } else if (Eo.process(span, idx >= tail, stack, globals, emit)) {
                idx = recovery.after(idx);
            } else {
                idx = idx + 1;
            }
        }
        stack.close();
        Eo.finish(globals, emit, spans);
        return emit.directives();
    }

    /**
     * The index of the substring {@code "> ["} at paren depth 0 (i.e.,
     * outside of any paren group and outside of strings), or -1 if
     * none exists. Shared by the {@link Eo#onlyPhi} classifier and
     * {@link LnOnlyPhi}, so both agree on where an only-phi formation
     * splits.
     *
     * @param body Line body to scan
     * @return Index of the top-level marker, or -1
     */
    static int topLevelGreaterBracketIndex(final String body) {
        return Tokens.topLevelMarker(
            body,
            idx -> body.charAt(idx) == '>'
                && body.charAt(idx + 1) == ' '
                && body.charAt(idx + 2) == '['
        );
    }

    /**
     * The index of the {@code ++>} test shorthand marker used in the
     * inline-phi suffix position ({@code lhs ++> name}, R-3.10.8 /
     * R-6.3.6), at paren depth 0 and outside strings, or -1 if none
     * exists. The marker must be preceded by a space, which
     * distinguishes the suffix use from the head-of-line form
     * ({@code ++> name}) that {@link Eo#plussed} routes to a bare
     * formation. Shared by the {@link Eo#onlyPhi} classifier and
     * {@link LnOnlyPhi}, so both agree on where a compact test
     * shorthand splits its LHS.
     *
     * @param body Line body to scan
     * @return Index of the top-level marker, or -1
     */
    static int topLevelPlusPlusArrowIndex(final String body) {
        return Tokens.topLevelMarker(body, idx -> Eo.spacedMarker(body, idx, "++>"));
    }

    /**
     * The index of the {@code -->} throwing-test shorthand marker used
     * in the inline-phi suffix position ({@code lhs --> name}, the
     * throwing counterpart of {@code ++>}), at paren depth 0 and
     * outside strings, or -1 if none exists. The marker must be
     * preceded by a space, which distinguishes the suffix use from the
     * head-of-line form ({@code --> name}) that {@link Eo#classify}
     * routes to a bare formation. Shared by the {@link Eo#onlyPhi}
     * classifier and {@link LnOnlyPhi}, so both agree on where a
     * compact throwing-test shorthand splits its LHS.
     *
     * @param body Line body to scan
     * @return Index of the top-level marker, or -1
     */
    static int topLevelMinusMinusArrowIndex(final String body) {
        return Tokens.topLevelMarker(body, idx -> Eo.spacedMarker(body, idx, "-->"));
    }

    /**
     * The §4.5 check for a level that has just been given a name: reject
     * it when the level sits in argument position of an only-phi
     * formation's φ. Run at the point of naming — {@link Transition} for
     * a head-line suffix, {@link LnMethod} for a same-indent
     * {@code .method} continuation's suffix — rather than deferred to
     * close time, since only that call site knows the line the name
     * actually appeared on.
     *
     * @param level The freshly named level
     * @param emit Directive sink
     * @param naming Span of the line that named it
     */
    static void checkArgumentNaming(final Level level, final Emit emit, final Span naming) {
        if (level.argument() && level.named()) {
            emit.error(naming.line(), naming.indent(), level.onlyPhiNamingError());
        }
    }

    private static boolean spacedMarker(
        final String body, final int idx, final String marker
    ) {
        return idx > 0 && body.charAt(idx - 1) == ' '
            && body.startsWith(marker, idx);
    }

    private static int mergeBytesContinuation(
        final List<Span> spans, final int start, final Stack stack,
        final Globals globals, final Emit emit, final Recovery recovery
    ) {
        final Span head = spans.get(start);
        final StringBuilder body = new StringBuilder(head.body().stripTrailing());
        int idx = start + 1;
        int above = head.indent();
        boolean broken = false;
        while (idx < spans.size()) {
            final Span next = spans.get(idx);
            final String trimmed = next.body().stripTrailing();
            if (next.trailing()) {
                emit.error(next.line(), 0, Eo.TRAILING);
                broken = true;
                break;
            }
            if (new BytesIndent(next, head.indent(), above).reported(emit)) {
                broken = true;
                break;
            }
            above = next.indent();
            final int mark = Eo.mark(trimmed);
            final String chunk = Eo.bare(Eo.run(trimmed));
            if (!Eo.isBytesOnly(chunk)) {
                emit.error(
                    next.line(), 0, "multi-line bytes interrupted by non-byte content"
                );
                broken = true;
                break;
            }
            body.append(chunk).append(trimmed.substring(mark));
            idx = idx + 1;
            if (mark < trimmed.length() || !Eo.carriesMore(trimmed)) {
                break;
            }
        }
        final int resumption;
        if (broken) {
            resumption = recovery.skip(idx, head.indent());
        } else if (Eo.process(
            new Span(" ".repeat(head.indent()).concat(body.toString()), head.line()),
            false, stack, globals, emit
        )) {
            resumption = recovery.skip(idx, head.indent());
        } else {
            resumption = idx;
        }
        return resumption;
    }

    private static boolean opensBytes(final List<Span> spans, final int start) {
        final String body = spans.get(start).body();
        return Eo.isBytesContinuation(body) || Eo.isByte(body) && Eo.joinedBelow(spans, start);
    }

    private static boolean joinedBelow(final List<Span> spans, final int start) {
        return start + 1 < spans.size()
            && spans.get(start + 1).indent() >= spans.get(start).indent()
            && Eo.isJoined(Eo.run(spans.get(start + 1).body().stripTrailing()));
    }

    private static String run(final String body) {
        return body.substring(0, Eo.mark(body));
    }

    private static boolean isBytesContinuation(final String body) {
        final String trimmed = body.stripTrailing();
        return trimmed.length() >= 6 && trimmed.endsWith("-") && Eo.isBytesOnly(trimmed);
    }

    private static boolean carriesMore(final String body) {
        return Eo.isBytesContinuation(body) || Eo.isJoined(body) && body.endsWith("-");
    }

    private static boolean isJoined(final String body) {
        return body.length() > 2 && body.charAt(0) == '-' && Eo.isBytesOnly(body.substring(1));
    }

    private static String bare(final String body) {
        final String stripped;
        if (Eo.isJoined(body)) {
            stripped = body.substring(1);
        } else {
            stripped = body;
        }
        return stripped;
    }

    private static int mark(final String body) {
        int found = body.length();
        for (final String tail : new String[] {" >", " <T"}) {
            final int idx = body.indexOf(tail);
            if (idx >= 0 && idx < found) {
                found = idx;
            }
        }
        return found;
    }

    private static boolean isByte(final String body) {
        final String trimmed = body.stripTrailing();
        return trimmed.length() == 3 && Eo.isBytesOnly(trimmed);
    }

    private static boolean isBytesOnly(final String body) {
        boolean valid = !body.isEmpty();
        int idx = 0;
        while (valid && idx < body.length()) {
            if (idx + 1 >= body.length()
                || !Eo.hex(body.charAt(idx))
                || !Eo.hex(body.charAt(idx + 1))) {
                valid = false;
            } else {
                idx = idx + 2;
                if (idx < body.length() && body.charAt(idx) != '-') {
                    valid = false;
                } else {
                    idx = idx + 1;
                }
            }
        }
        return valid;
    }

    private static boolean hex(final char glyph) {
        return glyph >= '0' && glyph <= '9' || glyph >= 'A' && glyph <= 'F';
    }

    private static boolean process(
        final Span span, final boolean tail, final Stack stack, final Globals globals,
        final Emit emit
    ) {
        boolean failed = false;
        if (globals.inTextBlock()) {
            Eo.continueTextBlock(span, stack, globals, emit);
        } else if (span.tab() && !span.blank()) {
            emit.error(span.line(), 0, Eo.TAB, true);
            failed = true;
        } else if (span.alien() && !span.blank()) {
            emit.error(span.line(), 0, Eo.ALIEN, true);
            failed = true;
        } else if (!span.blank() && span.indent() % 2 == 1) {
            emit.error(span.line(), 0, "unexpected odd indent", true);
            failed = true;
        } else if (span.trailing()) {
            emit.error(span.line(), 0, Eo.TRAILING, true);
            failed = true;
        } else if (Eo.opensTextBlock(span)) {
            globals.sealOrReport(emit, span);
            Blanks.enterAfterMeta(span, globals, emit);
            globals.openTextBlock(span.line(), span.indent());
            globals.markEmitted();
        } else {
            failed = Eo.dispatch(span, tail, stack, globals, emit);
        }
        return failed;
    }

    private static void continueTextBlock(
        final Span span, final Stack stack, final Globals globals, final Emit emit
    ) {
        if (Eo.closesTextBlock(span, globals)) {
            if (span.trailing()) {
                emit.error(span.line(), 0, Eo.TRAILING);
            }
            stack.popDeeperThan(span.indent());
            final Rollback point = new Rollback(stack, emit, emit.savepoint(), stack.snapshot());
            try {
                new LnTextBlock(span).into(stack, globals, emit);
            } catch (final ParseError err) {
                point.apply();
                emit.error(err.line(), err.pos(), err.getMessage(), true);
                globals.closeTextBlock();
                globals.clearBlanks();
            }
        } else {
            final String raw = span.text();
            if (span.trailing()) {
                emit.error(span.line(), 0, Eo.TRAILING);
            }
            if (!span.blank() && span.indent() < globals.textBlockOpenIndent()) {
                emit.error(
                    span.line(), 0,
                    "text block body line indented less than opener"
                );
            }
            globals.appendTextLine(raw);
        }
    }

    private static boolean dispatch(
        final Span span, final boolean tail, final Stack stack, final Globals globals,
        final Emit emit
    ) {
        if (!span.blank() && span.head() != '#') {
            stack.popDeeperThan(span.indent());
        }
        final Rollback point = new Rollback(stack, emit, emit.savepoint(), stack.snapshot());
        final Globals saved = globals.savepoint();
        boolean failed = false;
        try {
            Eo.classify(span, tail).into(stack, globals, emit);
        } catch (final ParseError err) {
            point.apply();
            globals.restore(saved);
            globals.clearBlanks();
            emit.error(err.line(), err.pos(), err.getMessage(), true);
            failed = true;
        }
        return failed;
    }

    private static boolean opensTextBlock(final Span span) {
        boolean opens = !span.blank() && span.body().startsWith("\"\"\"");
        if (opens) {
            final String body = span.body();
            for (int idx = 3; idx < body.length(); idx = idx + 1) {
                if (body.charAt(idx) != ' ' && body.charAt(idx) != '\t') {
                    opens = false;
                    break;
                }
            }
        }
        return opens;
    }

    private static boolean closesTextBlock(final Span span, final Globals globals) {
        final String body = span.body();
        return !span.blank()
            && span.indent() == globals.textBlockOpenIndent()
            && body.startsWith("\"\"\"")
            && " .:?".indexOf(body.concat(" ").charAt(3)) >= 0;
    }

    private static Line classify(final Span span, final boolean tail) {
        final Line line;
        if (span.blank()) {
            line = new LnBlank(span, tail);
        } else if (span.head() == '#') {
            line = new LnComment(span);
        } else if (!Eo.metaHead(span) && Eo.alternativeIndex(span.body()) >= 0) {
            line = Eo.alternative(span, tail);
        } else {
            line = Eo.headed(span);
        }
        return line;
    }

    private static Line headed(final Span span) {
        final Line line;
        if (Eo.metaHead(span)) {
            line = Eo.plussed(span);
        } else if (Eo.throwHead(span)) {
            line = new LnFormation(span);
        } else if (span.head() == '[') {
            line = new LnFormation(span);
        } else if (span.head() == '.') {
            line = new LnMethod(span);
        } else if (span.head() == '|') {
            line = new LnPipe(span);
        } else if (span.head() == '?') {
            line = Eo.questioned(span);
        } else {
            line = Eo.applied(span);
        }
        return line;
    }

    private static int alternativeIndex(final String body) {
        return Tokens.topLevelMarker(
            body,
            idx -> body.startsWith(" <T", idx)
                && (idx + 3 == body.length() || body.charAt(idx + 3) == ' ')
        );
    }

    private static Line alternative(final Span span, final boolean tail) {
        final String body = span.body();
        final int mark = Eo.alternativeIndex(body);
        final Line line;
        if (mark + 3 == body.length()) {
            final Span bare = new Span(
                " ".repeat(span.indent()).concat(body.substring(0, mark)), span.line()
            );
            line = new LnAlternative(bare, Eo.classify(bare, tail));
        } else {
            final String reason;
            if (Eo.suffixAt(body, mark + 4)) {
                reason = "a `<T` alternative cannot carry a name";
            } else {
                reason = "`<T` must stand at the end of a line";
            }
            line = (stack, globals, emit) -> {
                throw new ParseError(span.line(), span.indent() + mark + 1, reason);
            };
        }
        return line;
    }

    private static Line applied(final Span span) {
        final Line line;
        if (Eo.nameHead(span)) {
            line = Eo.applicative(span, Eo.reversedDispatch(span));
        } else if (Eo.rootHead(span)) {
            line = Eo.applicative(span, Eo.rootReversedDispatch(span));
        } else if (Eo.topLevelGreaterBracketIndex(span.body()) == 0) {
            line = new LnOnlyPhi(span);
        } else {
            line = Eo.rejected(span);
        }
        return line;
    }

    private static Line rejected(final Span span) {
        final String reason;
        if (span.body().codePoints().findFirst().orElse(0) == 0x1F335) {
            reason = "cactus emoji is reserved for auto-names; not allowed as a line head";
        } else if (Eo.bytesAttempt(span)) {
            reason = "invalid bytes literal";
        } else {
            reason = "line head does not start any known object shape";
        }
        return (stack, globals, emit) -> {
            throw new ParseError(span.line(), span.indent(), reason);
        };
    }

    private static boolean metaHead(final Span span) {
        return span.head() == '+' && !Eo.signedDigit(span);
    }

    private static boolean throwHead(final Span span) {
        return span.head() == '-' && span.body().startsWith("-->");
    }

    private static boolean nameHead(final Span span) {
        return span.head() >= 'a' && span.head() <= 'z';
    }

    private static Line plussed(final Span span) {
        final Line line;
        if (span.body().startsWith("++>")) {
            line = new LnFormation(span);
        } else {
            line = new LnMeta(span);
        }
        return line;
    }

    private static Line applicative(final Span span, final boolean reversed) {
        final Line line;
        if (Eo.onlyPhi(span)) {
            line = new LnOnlyPhi(span);
        } else if (reversed) {
            line = new LnReversed(span);
        } else if (Eo.compactTuple(span)) {
            line = new LnCompactTuple(span);
        } else {
            line = new LnApplication(span);
        }
        return line;
    }

    private static void finish(
        final Globals globals, final Emit emit, final List<Span> spans
    ) {
        if (globals.inTextBlock()) {
            emit.error(
                globals.textBlockOpenLine(), 0,
                String.format(
                    "unclosed text block opened at line %d",
                    globals.textBlockOpenLine()
                )
            );
        }
        if (!globals.pendingComments().isEmpty()) {
            final List<Span> pending = globals.pendingComments();
            emit.comment(pending, pending.get(pending.size() - 1).line());
            globals.clearComments();
        }
        final int blanks = globals.trailingBlanks();
        if (blanks > 1) {
            emit.error(
                spans.get(spans.size() - blanks + 1).line(), 0,
                "more than one trailing blank line"
            );
        }
    }

    private static boolean rootHead(final Span span) {
        return Eo.tokenHead(span.head()) || Eo.literalHead(span);
    }

    private static boolean tokenHead(final char head) {
        return "*(QTI@^$".indexOf(head) >= 0;
    }

    private static boolean literalHead(final Span span) {
        final char head = span.head();
        return head == '"' || Eo.bytesHead(head) || Eo.numberHead(span);
    }

    private static boolean bytesAttempt(final Span span) {
        final String body = span.body();
        int end = body.indexOf(' ');
        if (end < 0) {
            end = body.length();
        }
        return end > 1 && Eo.dashedAlphanumerics(body.substring(0, end));
    }

    private static boolean dashedAlphanumerics(final String head) {
        boolean dashed = false;
        boolean shaped = true;
        for (int idx = 0; idx < head.length() && shaped; idx = idx + 1) {
            final char glyph = head.charAt(idx);
            if (glyph == '-') {
                dashed = true;
            } else {
                shaped = Eo.alphanumeric(glyph);
            }
        }
        return shaped && dashed;
    }

    private static boolean alphanumeric(final char glyph) {
        return glyph < 128 && Character.isLetterOrDigit(glyph);
    }

    private static boolean bytesHead(final char head) {
        return head >= 'A' && head <= 'F' || head == '-';
    }

    private static boolean numberHead(final Span span) {
        final char head = span.head();
        return head >= '0' && head <= '9' || Eo.signedDigit(span);
    }

    private static boolean signedDigit(final Span span) {
        final String body = span.body();
        return body.length() >= 2
            && Eo.signHead(span.head())
            && body.charAt(1) >= '0' && body.charAt(1) <= '9';
    }

    private static boolean signHead(final char head) {
        return head == '+' || head == '-';
    }

    private static Line questioned(final Span span) {
        final Line line;
        if (Tokens.fragileAhead(span.body(), 0)) {
            line = new LnMethod(span);
        } else {
            line = new LnVoid(span);
        }
        return line;
    }

    private static boolean onlyPhi(final Span span) {
        return Eo.topLevelGreaterBracketIndex(span.body()) >= 0
            || Eo.topLevelPlusPlusArrowIndex(span.body()) >= 0
            || Eo.topLevelMinusMinusArrowIndex(span.body()) >= 0;
    }

    private static boolean compactTuple(final Span span) {
        final String body = span.body();
        int depth = 0;
        int idx = 0;
        while (idx < body.length() && (depth > 0 || !Eo.endsHead(body, idx))) {
            final char glyph = body.charAt(idx);
            if (glyph == '"' && Tokens.opensString(body, idx)) {
                idx = Tokens.closingQuote(body, idx);
            } else if (glyph == '(') {
                depth = depth + 1;
            } else if (glyph == ')') {
                depth = depth - 1;
            }
            idx = idx + 1;
        }
        final int star = Eo.starAfter(body, idx);
        boolean compact = false;
        if (star >= 0) {
            final int after = star + 1;
            compact = after >= body.length() || Eo.starTail(body, after);
        }
        return compact;
    }

    private static boolean endsHead(final String body, final int idx) {
        final char glyph = body.charAt(idx);
        return glyph == ' ' || glyph == '*' && idx > 0;
    }

    private static int starAfter(final String body, final int idx) {
        final int star;
        if (idx < body.length() && body.charAt(idx) == '*') {
            star = idx;
        } else if (idx + 1 < body.length() && body.charAt(idx + 1) == '*') {
            star = idx + 1;
        } else {
            star = -1;
        }
        return star;
    }

    private static boolean starTail(final String body, final int after) {
        final char next = body.charAt(after);
        final boolean confirmed;
        if (next == ' ') {
            confirmed = Eo.suffixAt(body, after + 1);
        } else {
            confirmed = next == '>' || next >= '0' && next <= '9';
        }
        return confirmed;
    }

    private static boolean suffixAt(final String body, final int from) {
        final boolean starts;
        if (from >= body.length()) {
            starts = false;
        } else if (body.charAt(from) == '>') {
            starts = true;
        } else {
            starts = from + 1 < body.length()
                && (body.charAt(from) == '+' || body.charAt(from) == '-')
                && body.charAt(from + 1) == '>';
        }
        return starts;
    }

    private static boolean reversedDispatch(final Span span) {
        final String body = span.body();
        int idx = 0;
        boolean reversed = false;
        while (idx < body.length()) {
            final char glyph = body.charAt(idx);
            if (glyph == '.') {
                reversed = idx + 1 >= body.length() || body.charAt(idx + 1) == ' ';
                break;
            }
            if (Tokens.fragileAhead(body, idx)) {
                reversed = idx + 2 >= body.length() || body.charAt(idx + 2) == ' ';
                break;
            }
            if (Eo.nameTerminator(glyph)) {
                break;
            }
            idx = idx + 1;
        }
        return reversed;
    }

    private static boolean rootReversedDispatch(final Span span) {
        final char head = span.head();
        final String body = span.body();
        final boolean root = head == '^' || head == '@' || head == '$';
        final boolean reversed;
        if (root && body.length() >= 2 && body.charAt(1) == '.') {
            reversed = body.length() == 2 || body.charAt(2) == ' ';
        } else if (root && Tokens.fragileAhead(body, 1)) {
            reversed = body.length() == 3 || body.charAt(3) == ' ';
        } else {
            reversed = false;
        }
        return reversed;
    }

    private static boolean nameTerminator(final char glyph) {
        return " \t,|':;!?*[]{}()".indexOf(glyph) >= 0;
    }

    private static void checkOnClose(final Level level, final Emit emit, final boolean naming) {
        try {
            level.commitArg();
        } catch (final ParseError err) {
            emit.error(err.line(), err.pos(), err.getMessage());
        }
        Eo.checkNaming(level, emit, naming);
        if ((level.kind() == Kind.BARE_REVERSED || level.kind() == Kind.ONLY_PHI)
            && !level.taken()) {
            emit.error(
                level.start(), level.indent(),
                "reversed dispatch missing receiver"
            );
        }
        if (level.kind() == Kind.COMPACT_TUPLE || level.star()) {
            Eo.closeCompactTuple(level, emit);
        }
        if (level.kind() == Kind.ONLY_PHI) {
            emit.close();
        }
        emit.close();
    }

    private static void checkNaming(final Level level, final Emit emit, final boolean naming) {
        if (naming && !level.named()
            && (level.parent() == Kind.TOP_LEVEL
                || level.parent() == Kind.BARE_FORMATION)) {
            final String message;
            if (level.kind() == Kind.ONLY_PHI) {
                message = "inline-phi formation must carry a name on the right";
            } else {
                message = "object inside formation must have a name";
            }
            emit.error(level.start(), level.indent(), message);
        }
    }

    private static void closeCompactTuple(final Level level, final Emit emit) {
        if (level.children() < level.count()) {
            emit.error(
                level.start(), level.indent(),
                String.format(
                    "compact tuple requires at least %d children, got %d",
                    level.count(), level.children()
                )
            );
        }
        if (!level.tupled() && level.children() == level.count()) {
            emit.unnamedObject(
                "Φ.tuple", level.start(), level.indent()
            );
            emit.star();
            emit.close();
        } else if (level.tupled() && !level.recovered()) {
            emit.close();
        }
    }

    private static void beforeChild(final Level parent, final Emit emit) {
        final boolean compact = parent.kind() == Kind.COMPACT_TUPLE || parent.star();
        if (parent.recovered()) {
            if (compact && parent.tupled()) {
                emit.close();
            }
        } else {
            if (compact && parent.children() == parent.count()) {
                emit.unnamedObject(
                    "Φ.tuple", parent.start(), parent.indent()
                );
                emit.star();
            }
            parent.child();
        }
    }
}
