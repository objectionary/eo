/*
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */
package org.eolang.parser;

import java.util.Optional;

/**
 * One entry of the indent stack — §5.1 of the spec.
 *
 * <p>Mutable record. Most fields flip after construction as later lines
 * extend the level's expression (e.g., a {@link Kind#HEAD} entry promotes
 * to {@link Kind#VAPPLICATION} once its first deeper child arrives; its
 * {@code openness} progresses from {@link Openness#OPEN OPEN} to
 * {@link Openness#VCOMPLETED VCOMPLETED} when the child block
 * ends).</p>
 *
 * <p>Per the parser-pragmatism rule, this class deliberately holds more
 * than four fields and is mutable in-place: an immutable {@code Level} +
 * copy-on-write would allocate a new object on every line transition,
 * pushing the parser's per-line cost from O(1) to O(D). Mutation is
 * confined to the {@link Stack} that owns this entry; no other class
 * keeps a reference.</p>
 *
 * @since 0.1
 */
final class Level {

    /**
     * An absent label: the name an entry carries while no naming line
     * has claimed it, and the binding of the in-progress arg while none
     * is tracked.
     */
    private static final Optional<String> ABSENT = Optional.empty();

    /**
     * Indent (spaces) at which this entry's expression starts.
     */
    private final int indent;

    /**
     * Source line on which this entry was first pushed (for error messages).
     */
    private final int start;

    /**
     * Kind of the parent entry — i.e., the entry one position deeper in the
     * stack, or {@link Kind#TOP_LEVEL} for the bottom entry.
     */
    private final Kind parent;

    /**
     * True if the parent entry is itself an atom (a formation with a
     * {@code /sig} suffix). Read by R-5.3.4.
     */
    private final boolean patom;

    /**
     * Current outer kind of this entry's expression. Updates as the
     * expression is extended.
     */
    private Kind kind;

    /**
     * Current openness of this entry. Updates as the entry's block closes
     * or as it absorbs horizontal args.
     */
    private Openness openness;

    /**
     * The source name on the line that currently owns this entry
     * ({@code foo} for {@code > foo}, the handle for {@code >> foo},
     * empty for a bare {@code >>}), or absent when that line carried
     * no suffix. Doubles as the named flag ({@link #named()}) and
     * names the offender in §4.5 errors. A same-indent {@code .method}
     * continuation takes the entry over and drops what the previous
     * link left here ({@link #sealed()}), since R-6.2.2 puts the
     * chain's naming line on the last link.
     */
    private Optional<String> label;

    /**
     * The source name of the only-phi formation this entry argues
     * (empty when anonymous), or {@code null} when it is not such an
     * argument. Set by {@link Stack} (see {@link #argues(String)});
     * doubles as the argument flag ({@link #argument()}) and names the
     * formation in §4.5 errors.
     */
    private String formation;

    /**
     * True if this entry's expression is an atom (formation + {@code /sig}).
     */
    private boolean atom;

    /**
     * For {@link Kind#BARE_REVERSED}, and for {@link Kind#ONLY_PHI}
     * whose φ is a bare reversed dispatch: whether the receiver child
     * has been consumed yet. Every other {@link Kind#ONLY_PHI} starts
     * with this already true — {@link LnOnlyPhi} sets it right after
     * construction — since it needs no receiver.
     */
    private boolean taken;

    /**
     * True once a non-void child has been added under this entry —
     * after which a {@link Kind#VOID} child is rejected (R-3.4.9,
     * voids must precede every other attribute).
     */
    private boolean plain;

    /**
     * For {@link Kind#COMPACT_TUPLE}: the {@code N} count from {@code *N}.
     */
    private int count;

    /**
     * For {@link Kind#COMPACT_TUPLE}: number of deeper-indent children
     * seen so far.
     */
    private int children;

    /**
     * For a {@link Kind#ONLY_PHI} whose φ is a compact tuple
     * ({@code seq * > [m]}, R-3.9.1 + R-3.10.6): true so the φ absorbs
     * deeper-indent lines into a {@code Φ.tuple} wrapper like a
     * {@link Kind#COMPACT_TUPLE} head, reusing {@link #count} /
     * {@link #children}.
     */
    private boolean star;

    /**
     * Cross-line argument group of an arg-bearing parent — the kind its
     * args hold (none bound, slot numbers, or names) and the labels they
     * bind. Joined by {@link #commitArg()} per R-6.6.2 and R-6.6.5.
     */
    private Ties ties;

    /**
     * The outer binding label of the in-progress child arg — the empty
     * string when that arg carries none, and absent while no arg is
     * tracked. Held apart from {@link #ties} until {@link #commitArg()}
     * joins it, since {@link #upgradeArgBinding(String, Span)} may still
     * give it a label when a {@code .method} continuation picks up an
     * outer binding.
     */
    private Optional<String> arg;

    /**
     * Why a same-indent {@code .method} continuation must be refused on
     * this entry, empty while one is still allowed. Read by
     * {@link LnMethod} — a chain link carrying an inline binding
     * (R-6.6.4) and a naming line declaring a test attribute (R-6.3.3)
     * both close the chain, each with its own diagnostic.
     */
    private String refusal;

    /**
     * Source span of the line that gave the in-progress arg its binding
     * label (or its lack of one), used for error positioning when
     * {@link #commitArg()} rejects the arg against the group.
     */
    private Span argspan;

    /**
     * How the block of this entry ends: with no {@code <T} alternative,
     * with one announced but not pushed yet, or with one pushed
     * (R-3.17).
     */
    private Ending ending;

    /**
     * Ctor — fresh level pushed at {@code indent} on {@code line} under
     * {@code parent}.
     *
     * @param ind Indent
     * @param line Start line (1-indexed)
     * @param outer Initial outer kind
     * @param state Initial openness
     * @param parent Parent kind (or {@link Kind#TOP_LEVEL})
     * @param patom Whether the parent entry is itself an atom
     */
    Level(
        final int ind, final int line, final Kind outer, final Openness state,
        final Kind parent, final boolean patom
    ) {
        this.indent = ind;
        this.start = line;
        this.kind = outer;
        this.openness = state;
        this.parent = parent;
        this.patom = patom;
        this.label = Level.ABSENT;
        this.atom = false;
        this.taken = false;
        this.count = 0;
        this.children = 0;
        this.star = false;
        this.ties = new Ties();
        this.arg = Level.ABSENT;
        this.refusal = "";
        this.ending = Ending.PLAIN;
    }

    /**
     * Indent of this entry.
     *
     * @return Indent
     */
    int indent() {
        return this.indent;
    }

    /**
     * Source line on which the entry was first pushed.
     *
     * @return Start line
     */
    int start() {
        return this.start;
    }

    /**
     * Current outer kind.
     *
     * @return Kind
     */
    Kind kind() {
        return this.kind;
    }

    /**
     * Current openness.
     *
     * @return Openness
     */
    Openness openness() {
        return this.openness;
    }

    /**
     * Parent kind (or {@link Kind#TOP_LEVEL}).
     *
     * @return Parent kind
     */
    Kind parent() {
        return this.parent;
    }

    /**
     * Whether the parent entry is an atom.
     *
     * @return Parent-atom flag
     */
    boolean patom() {
        return this.patom;
    }

    /**
     * Whether this entry has been given a name on its naming line.
     *
     * @return Named flag
     */
    boolean named() {
        return this.label.isPresent();
    }

    /**
     * The name a child of this entry should use for its governing
     * only-phi formation: this entry's own name when it is the
     * {@link Kind#ONLY_PHI}, otherwise the name propagated
     * onto it (see {@link #argues(String)}). Never {@code null} — an
     * anonymous formation propagates as the empty string.
     *
     * @return Governing formation name (possibly empty)
     */
    String governingFormation() {
        final String owner;
        if (this.kind == Kind.ONLY_PHI) {
            owner = this.label.orElse("");
        } else {
            owner = this.formation;
        }
        final String result;
        if (owner == null) {
            result = "";
        } else {
            result = owner;
        }
        return result;
    }

    /**
     * The §4.5 diagnostic naming the offending attribute and the
     * formation (generic when auto-named / anonymous).
     *
     * @return The error message
     */
    String onlyPhiNamingError() {
        final String owner;
        if (this.formation == null || this.formation.isEmpty()) {
            owner = "an only-phi formation";
        } else {
            owner = String.format("only-phi formation %s", this.formation);
        }
        return String.format(
            "%s cannot be a named attribute of %s, which binds only its φ decoratee",
            this.label.filter(text -> !text.isEmpty()).orElse("an auto-named attribute"),
            owner
        );
    }

    /**
     * Whether this entry's expression is itself an atom.
     *
     * @return Atom flag
     */
    boolean atom() {
        return this.atom;
    }

    /**
     * Whether the bare-reversed receiver child has been seen.
     *
     * @return Receiver-consumed flag
     */
    boolean taken() {
        return this.taken;
    }

    /**
     * Whether this entry is an argument of an only-phi formation's φ.
     *
     * @return Argument-position flag
     */
    boolean argument() {
        return this.formation != null;
    }

    /**
     * Whether a child pushed under this entry sits in argument position
     * of an only-phi formation's φ (§4.5): true for a direct child of
     * the only-phi entry, and for a deeper child that stays in argument
     * position — the flag propagates down through nested applications
     * but resets at a formation boundary, where naming resumes.
     *
     * @return True if a child of this entry is an only-phi argument
     */
    boolean argumentative() {
        return this.kind == Kind.ONLY_PHI
            || this.formation != null && !this.kind.formation();
    }

    /**
     * Flag this entry as an argument of an only-phi formation's φ,
     * recording the formation's name for the §4.5 diagnostic.
     *
     * @param owner The formation's name (empty if anonymous, non-null)
     */
    void argues(final String owner) {
        this.formation = owner;
    }

    /**
     * Compact-tuple {@code N} count.
     *
     * @return Compact N
     */
    int count() {
        return this.count;
    }

    /**
     * Deeper-indent child count (for compact-tuple validation).
     *
     * @return Child count
     */
    int children() {
        return this.children;
    }

    /**
     * Mutate the outer kind (e.g., promote {@link Kind#HEAD} to
     * {@link Kind#VAPPLICATION}).
     *
     * @param next New kind
     */
    void become(final Kind next) {
        this.kind = next;
    }

    /**
     * Mutate the openness state.
     *
     * @param next New openness
     */
    void close(final Openness next) {
        this.openness = next;
    }

    /**
     * Record the suffix's source name, which also marks the entry named
     * ({@link #named()}).
     *
     * @param text The name label (empty for a bare {@code >>}); never
     *  {@code null}
     * @param form Whether the suffix that set this name was a
     *  {@code TEST} or {@code THROWS} form
     */
    void name(final String text, final boolean form) {
        this.label = Optional.of(text);
        if (form) {
            this.refusal = "method continuation not allowed on a test attribute";
        }
    }

    /**
     * Flag this entry as an atom (formation with {@code /sig}).
     */
    void mark() {
        this.atom = true;
    }

    /**
     * Mark the bare-reversed receiver as consumed.
     */
    void consumeReceiver() {
        this.taken = true;
    }

    /**
     * Observe a child of the given {@code kind} being added under this
     * entry, enforcing the void-ordering rule (R-3.4.9): a
     * {@link Kind#VOID} child is rejected once a non-void child has
     * appeared, and every non-void child records that fact.
     *
     * @param shape Kind of the child being added
     * @param line Source line of the child (for the error)
     * @param column Source indent of the child (for the error)
     */
    void observeVoid(final Kind shape, final int line, final int column) {
        if (shape == Kind.VOID && this.plain) {
            throw new ParseError(
                line, column,
                "a void attribute must be declared above all other attributes"
            );
        }
        if (shape != Kind.VOID) {
            this.plain = true;
        }
    }

    /**
     * Announce that the next line pushed under this entry is its
     * {@code <T} alternative (R-3.17).
     *
     * @param line Source line of the alternative (for the error)
     * @param column Source indent of the alternative (for the error)
     */
    void await(final int line, final int column) {
        if (this.ending != Ending.PLAIN) {
            throw new ParseError(
                line, column, "an expression may have only one `<T` alternative"
            );
        }
        this.ending = Ending.AWAITED;
    }

    /**
     * Whether the line being pushed under this entry is its announced
     * {@code <T} alternative.
     *
     * @return Awaited flag
     */
    boolean awaits() {
        return this.ending == Ending.AWAITED;
    }

    /**
     * Take a new line under this entry: the announced {@code <T}
     * alternative turns the entry into a recovered one, while any line
     * after the alternative is rejected (R-3.17.4).
     *
     * @param line Source line of the child (for the error)
     * @param column Source indent of the child (for the error)
     */
    void adopt(final int line, final int column) {
        if (this.ending == Ending.RECOVERED) {
            throw new ParseError(
                line, column,
                "a `<T` alternative must be the last line under the expression it recovers"
            );
        }
        if (this.ending == Ending.AWAITED) {
            this.ending = Ending.RECOVERED;
        }
    }

    /**
     * Whether a {@code <T} alternative has been pushed under this entry.
     *
     * @return Recovered flag
     */
    boolean recovered() {
        return this.ending == Ending.RECOVERED;
    }

    /**
     * Refuse a same-indent {@code .method} continuation on this entry,
     * which is a {@code <T} alternative: the dot would dispatch on the
     * alternative alone, not on the recovered expression (R-3.17.5).
     */
    void conclude() {
        this.refusal = "method continuation not allowed after a `<T` alternative";
    }

    /**
     * Set the compact-tuple {@code N} count.
     *
     * @param value N
     */
    void compact(final int value) {
        this.count = value;
    }

    /**
     * Increment the deeper-indent child counter.
     */
    void child() {
        this.children = this.children + 1;
    }

    /**
     * Whether the compact-tuple wrapper has been opened, which happens
     * right before the (N+1)-th child is counted, so it is open exactly
     * when the children outnumber {@code N}.
     *
     * @return Flag
     */
    boolean tupled() {
        return (this.kind == Kind.COMPACT_TUPLE || this.star) && this.children > this.count;
    }

    /**
     * Whether this only-phi formation's φ is a compact tuple that
     * absorbs deeper-indent lines as {@code Φ.tuple} elements (R-3.9.1
     * + R-3.10.6).
     *
     * @return Compact-φ flag
     */
    boolean star() {
        return this.star;
    }

    /**
     * Flag this only-phi φ as a compact tuple, so the {@code Φ.tuple}
     * wrapper mechanics apply to its children as for a
     * {@link Kind#COMPACT_TUPLE} head.
     */
    void markStar() {
        this.star = true;
    }

    /**
     * Forget the compact-tuple state and the name the sealed line
     * carried, after the closer has already accounted for them - the
     * entry stays on the stack as the wrapper a same-indent
     * {@code .method} continuation put around it, and the wrapper is
     * neither a tuple of its own nor named by the link it replaced
     * (R-6.2.2).
     */
    void sealed() {
        this.star = false;
        this.children = 0;
        this.count = 0;
        this.ties = new Ties();
        this.arg = Level.ABSENT;
        this.label = Level.ABSENT;
        this.ending = Ending.PLAIN;
    }

    /**
     * Observe a child arg's outer binding label and validate it against
     * the group — R-6.6.2 and R-6.6.5. The first arg fixes the kind of
     * the group; later ones must match it and bind a label of their own.
     *
     * <p>For vmethod chains (head + same-indent {@code .method}
     * continuations), the binding may live on the last link rather
     * than on the head. This method tracks the currently in-progress
     * arg separately and only commits it to the group when the
     * next sibling arg starts or the parent closes. A late binding
     * picked up via {@link #upgradeArgBinding(String, Span)} is
     * reflected at commit time.</p>
     *
     * @param outer The child's outer binding label, empty when it carries none
     * @param span Source span of the child (for error positioning)
     */
    void observeBinding(final String outer, final Span span) {
        this.commitArg();
        this.arg = Optional.of(outer);
        this.argspan = span;
    }

    /**
     * Give the currently in-progress arg the binding label a
     * {@code .method} chain continuation carries, which names the whole
     * expression (binding lives on the last link per the chain-binding
     * rule). A rejection of that label then points at the continuation.
     *
     * @param outer The continuation's outer binding label
     * @param span Source span of the continuation line
     */
    void upgradeArgBinding(final String outer, final Span span) {
        this.arg = Optional.of(outer);
        this.argspan = span;
    }

    /**
     * Commit the currently in-progress arg's binding label into the
     * group and verify it against R-6.6.2 and R-6.6.5. Called before
     * starting a new arg and at parent close time.
     */
    void commitArg() {
        if (this.arg.isPresent()) {
            final Optional<String> tie = this.arg.filter(text -> !text.isEmpty());
            this.arg = Level.ABSENT;
            this.ties = this.ties.with(
                tie, this.argspan.line(), this.argspan.indent()
            );
        }
    }

    /**
     * Why a {@code .method} continuation is refused on this entry.
     *
     * @return The diagnostic, empty when a continuation is allowed
     */
    String refusal() {
        return this.refusal;
    }

    /**
     * Record that the link this chain now ends with carries an inline
     * binding, so a further {@code .method} continuation can tell that it
     * would leave that binding on a link that is no longer the last one
     * (R-6.6.4).
     */
    void tie() {
        this.refusal = "inline binding allowed only on the last method in a chain";
    }

    /**
     * A detached twin of this entry, carrying the same mutable state at
     * the moment of copying. Lets {@link Stack} take a savepoint that
     * later mutation of this entry cannot reach (R-7.3).
     *
     * @return A copy of this entry
     */
    Level twin() {
        final Level copy = new Level(
            this.indent, this.start, this.kind, this.openness, this.parent, this.patom
        );
        copy.absorb(this);
        return copy;
    }

    private void absorb(final Level other) {
        this.label = other.label;
        this.formation = other.formation;
        this.atom = other.atom;
        this.taken = other.taken;
        this.plain = other.plain;
        this.count = other.count;
        this.children = other.children;
        this.star = other.star;
        this.ties = other.ties;
        this.arg = other.arg;
        this.argspan = other.argspan;
        this.refusal = other.refusal;
        this.ending = other.ending;
    }

    /**
     * How the block of an entry ends (R-3.17).
     *
     * @since 0.64.0
     */
    private enum Ending {

        /**
         * No {@code <T} alternative, at least so far.
         */
        PLAIN,

        /**
         * A {@code <T} alternative is announced and about to be pushed.
         */
        AWAITED,

        /**
         * A {@code <T} alternative is pushed, the block is over.
         */
        RECOVERED
    }
}
