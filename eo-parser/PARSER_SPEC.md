<!-- markdownlint-disable MD007 MD012 MD013 MD032 MD038 MD040 MD043 -->

# EO Parser Specification

This document is the complete contract for an EO parser. It defines the input language (EO source code), the output language (XMIR), and every rule that turns one into the other. The spec is self-sufficient: an implementer can build a conforming parser from this document alone.

The spec is written from simple constructs to complex; each section builds on terminology and rules established earlier.

---

## 0. Background and conventions

### 0.1 EO

**EO** is an object-oriented programming language with significant whitespace. A program is a tree of *objects*; every object has zero or more *named attributes*. Indentation determines nesting: deeper indent means a child of the previous shallower line. Objects are declared inside *formations* (templates with named parameters) and combined by *application* (passing arguments to a head expression) and *method dispatch* (calling a named attribute of an object). Two notations exist for both operations — a one-line *horizontal* form and a multi-line *vertical* form.

### 0.2 XMIR

**XMIR** (XML-based meta-representation of EO) is the parser's output format. An XMIR document is an XML tree whose every node is `<o>` and whose attributes carry the object's name, base reference, position, etc. The complete XMIR schema is governed by an external XSD; this spec covers only the surface aspects the parser must emit.

Special XMIR markers used in this spec:

| Marker | Meaning |
| --- | --- |
| `<o>` | A single EO object node. Carries `name`, `base`, line/column attributes. |
| `<part>` | Sub-element of a meta directive (§3.2). |
| `@as='name'` | Attribute on an `<o>` indicating which slot of the parent it fills (used for inline bindings, §3.12). |
| `@star` | Attribute marking a tuple of vertical children (§3.9). |
| `Φ` | The XMIR root namespace marker — the global namespace of all objects. The source-level `Q` token is promoted to `Φ` in XMIR output. |
| `/object/errors/error` | Where the parser writes recoverable errors (§7). |

Each line's classification (§3) maps to one or more `<o>` emissions, and the indent stack (§5) controls when nested objects open and close. Concrete emission recipes per outer kind are described per construct in §3 and §4; the formal XMIR schema below this surface contract is normative for downstream consumers.

#### External XMIR references

The following documents describe XMIR beyond this spec. They are not required to implement the parser, but are normative for the XMIR format the parser produces and useful when verifying emitted output:

- **XSD schema** — `https://www.eolang.org/XMIR.xsd`. The XML schema all conforming XMIR must validate against.
- **XMIR HTML specification** — `https://www.eolang.org/XMIR.html`. Human-readable description of XMIR element/attribute semantics.
- **XMIR introduction** — `https://news.eolang.org/2022-11-25-xmir-guide.html`. Background on why XMIR exists and how it sits between parsing and code generation.

If this spec and the XSD ever disagree on the shape of emitted XMIR, the XSD wins — this spec describes *what the parser does*; the XSD defines *what valid XMIR is*.

### 0.3 The parser model

The parser is a single-pass, direct EO → XMIR converter. There is no intermediate abstract syntax tree: each source line emits XMIR as it is recognised. The classifier, the cross-line validator, and the emitter share one in-memory data structure — the *indent stack* defined in §5.

### 0.4 Reading this document

- Every rule has a numbered identifier (`R-N.M`) for cross-reference.
- Code shown in fenced blocks is EO source. Where a snippet is illegal, the comment `← rejected` marks the failing line.
- The phrase "the parser must" describes hard constraints. "Should" describes recommended behavior an implementation may relax.
- §1 establishes terminology used everywhere else. Read it first.

### 0.5 Performance and memory characteristics

A conforming parser meets these complexity bounds:

- **Time:** O(n) in the number of source lines (single pass). Per-line work is O(L) in line length for classification and emission; total: O(N) in source character count.
- **Memory:** O(D) for the indent stack (§5.1), where D is the maximum indent depth in the source. O(B) for any open BYTES continuation (§3.13) or TEXT block (§3.11), where B is body size. O(C) for the pending comment buffer (§5.1.1), where C is the largest comment block.
- **No backtracking:** the cross-line FSM (§5.2) consults only the current stack top and a small global state; no rewriting of earlier emission is required after a line is processed (modulo the per-line savepoint for error recovery, §7.2).
- **Pathological inputs:** deeply nested formations grow the indent stack linearly with depth; no superlinear blowup, and nesting past 256 levels is rejected outright, whether it comes from indentation (R-5.2.7a) or from paren groups (R-3.6.6a). Long `.method` chains emit O(K) flat siblings for K chain links (§9.0.3).

---

## 1. Terminology

The terms below are used precisely throughout this document.

### 1.1 Source structure

- **Source text** — the input character stream.
- **Line** — a maximal substring of the source that contains no line terminator. Lines are numbered from 1.
- **Blank line** — a line whose contents are entirely whitespace (or empty).
- **Comment line** — a line whose first non-space character is `#`.
- **Indent** — the count of leading spaces of a non-blank line. Must be even (§2.2).
- **Indent level** — `indent / 2`. The top-level indent level is 0.

### 1.2 Objects and expressions

- **Object** — the EO unit of meaning. Compiles to one XMIR `<o>` element.
- **Expression** — the syntactic form that introduces an object. May span one or more lines.
- **Single-line expression** — an expression occupying exactly one line.
- **Multi-line expression** — an expression spanning a head line and a block of deeper-indented children, possibly continued by same-indent `.method` lines.
- **Sibling expressions** — expressions sharing the same indent and the same immediate parent.
- **Outer kind** of an expression — the kind of its outermost AST node. The complete enumeration of outer kinds is given in §4 and summarised in Appendix A.
- **Naming line** of an expression — the source line on which the expression's name suffix is required to live. See §6.2 for the per-kind mapping.
- **Formation** — an EO object that introduces a new namespace of named attributes. Syntactic form: a head line opening with `[` listing zero or more *void parameters*, optionally followed by a body block of child expressions at the next indent. A formation may carry a name suffix (§1.4). When the suffix is `> name /sig`, the formation is also an **atom** (§6.3). The shorthand `> [params] >` mid-line introduces an **inline-phi formation** (§4.5).
- **Void** — a parameter slot of a formation. Has a name but no value at declaration time; the value is supplied by the caller.

### 1.3 Children of a formation

A formation's body block contains child expressions. We distinguish two roles based on syntactic shape:

- **Master child** — a child expression whose outer kind is `bare-formation`, `inline-phi-formation`, or whose name suffix is `/sig` (atom). I.e., children whose role is self-evident from the brackets (`[` head or `> [..] >` mid-line marker). A master child may carry an optional name suffix; it may be preceded by zero or one blank line, and when its name suffix is a `+>` test attribute the blank line is mandatory (§6.5).
- **Plain child** — every other child expression: `head`, `hmethod`, `happlication`, `vapplication`, `vmethod`, `bare-reversed`, `reversed-with-hargs`, `compact-tuple`, or `text-block`. A plain child **must** carry a name suffix on its naming line (§6.2). A plain child may not be preceded by a blank line.

The distinction is structural: master children open a sub-formation visible in the source via brackets, so a name is optional. Plain children would be visually indistinguishable from siblings without an explicit name suffix, so one is required.

### 1.4 Name suffixes

Four base forms (mutually exclusive on any given line) plus their modifiers; §3.10 is authoritative. Reference enumeration:

- **`> name`** — explicit name binding. May carry modifiers: `!` (const) and `/sig` (atom signature). The modifiers are not separate forms — they decorate the `> name` base.
- **`>>`** — auto-generated name. May carry `!` (const). `/sig` is forbidden on `>>` (R-3.10.2).
- **`+> name`** — truthy test attribute (§6.3). `name` must be a `NAME` token.
- **`-> name`** — throwing test attribute (§6.3): the test is expected to throw an exception. Parallel to `+>` in every respect (same `NAME`-token rule, same depth constraint R-6.3.3, same mandatory blank line R-6.5.3); only the emitted marker prefix differs (`n🌵` instead of `p🌵`, §9.4).
- **(none)** — no suffix. Legal except when the object is a plain child of a formation (§6.2).

A composite inline-phi suffix `> [params] > name` (or `> [params] >>`) introduces an inline-phi formation as the line's outer kind (§3.10, §4.5). This is not a separate base form — it embeds one of the base forms on its right side.

### 1.5 The indent stack

The data structure the parser maintains across lines. Defined in full in §5. Briefly: a stack of *level records*, one per occupied indent. Each record carries `(indent, outer kind, openness, parent kind, named?)` and is updated on each line.

### 1.6 Openness

A property of a level record. One of:

- **`open`** — the expression may still receive deeper-indent children or a same-indent `.method` continuation.
- **`vertical-completed`** — the expression's child block has ended; a same-indent `.method` may still wrap it, but no more vertical args may be added.
- **`horizontal-completed`** — the expression cannot be extended in any direction.

---

## 2. Lexical layer

### 2.1 Encoding and line endings

R-2.1.1. Source is UTF-8.
R-2.1.2. Line endings are `\n` or `\r\n`. The parser normalises both to `\n` internally.
R-2.1.3. A byte order mark (U+FEFF) at the very start of the source is dropped before the lines are split, the way a carriage return is, since some editors write one into a UTF-8 file. A U+FEFF anywhere else is an ordinary character of the program.

### 2.2 Indentation

R-2.2.1. The indent unit is **two spaces**. Odd leading-space counts are an error: `unexpected odd indent`.
R-2.2.2. Between two consecutive non-blank lines, indent may **increase by at most one level** (i.e., +2 spaces).
R-2.2.3. Indent may decrease by any amount.
R-2.2.4. Tabs in leading whitespace are rejected.
R-2.2.5. A non-blank line whose last character is a space or a tab is rejected: `trailing whitespace at end of line`. This applies to every line, including a text-block body line (§3.11), which bypasses the ordinary line dispatch but is checked the same way. A whitespace-only (blank) line is exempt.
R-2.2.6. The leading whitespace of a line runs to its first character that is neither a whitespace nor a Unicode space separator, so a no-break space (U+00A0) and its kin count towards the indent although Java does not call them whitespace. Anything there other than a space or a tab is rejected: `invalid character in leading whitespace`. A line copied from a web page or a chat often carries such a space where the editor shows a plain one, and the message names what the author cannot see.

Example:

```
[] > foo
  a > x          ← indent 2 (level 1), parent foo at indent 0
    b           ← indent 4 (level 2), one level deeper than parent
      c         ← indent 6 (level 3)
  d > y          ← decrease from 6 to 2, allowed
```

Illegal:

```
[] > foo
  a > x
      b         ← rejected: indent jumped from 2 to 6 (skipping 4)
```

### 2.3 Tokens

The parser recognises the following lexical tokens:

| Token | Description / pattern |
| --- | --- |
| `META` | `+` `NAME` followed by zero or more space-separated parts; each part is one or more non-whitespace characters. Parts may contain `:`, `.`, `-`, `/`, e.g. `+rt jvm a.b.c:lib:1.0.0`. |
| `COMMENTARY` | `#` followed by the rest of the line. |
| `NAME` | `[a-z]` followed by characters other than space, line break, tab, `,`, `.`, `\|`, `'`, `:`, `;`, `!`, `?`, `/`, `*`, `]`, `[`, `}`, `{`, `)`, `(`, `🌵`. The slash is excluded for the same reason `!` and `?` are: it opens an atom signature (§6.3), so a name ends where it starts. The star is excluded for the same reason: it opens a compact-tuple marker (§3.9), so `foo.bar*1` is the head `foo.bar` and a marker glued to it, not an attribute called `bar*1`. |
| `PHI` | `@` |
| `RHO` | `^` |
| `ROOT` | `Q` |
| `XI` | `$` |
| `TERM` | `T` — the terminator term (§9.3), similar to `⊥` in 𝜑-calculus. A value: it may carry arguments, horizontal (`T 42`) or vertical, which are the cause of the terminator, the way `T "why it failed"` is used across the runtime, and a `.method` chain (`T.foo` parses as `⊥.foo`), like any other head. |
| `IDENTITY` | `I` — the identity object (§3.16), the one-character spelling of `x > [x]`. A value accepted as a line head or argument; it takes no direct arguments, but supports a `.method` chain and same-indent `.method` continuation (R-3.16.1). |
| `VOID` | `?` — the vertical-void marker (§3.4). A `? > name` body line declares a void attribute, equivalent to listing `name` in `[…]`. |
| `RECOVER` | `<T` — the alternative marker (§3.17). Recognised only as the last token of a line, after a space and outside string literals and paren groups; `<` glued to the token before it is not the marker. |
| `QDOT` | `?.` — the fragile-dispatch operator (§3.5). Accepted in every position the plain `.` dispatch is, recorded as `@fragile` in XMIR. A `?` immediately followed by `.` is `QDOT`; a `?` followed by space (`? > name`) is `VOID`. |
| `INT` | optional sign, then `0` or non-zero digit string. |
| `FLOAT` | optional sign, digits, `.`, digits, optional exponent. |
| `HEX` | `0x` followed by ASCII hex digits (R-9.8.3). |
| `STRING` | `"..."` with standard escape sequences. |
| `BYTES` | one of: `--` (empty); a single byte followed by `-`; a sequence `BB-BB(-BB)*` optionally continued across lines via trailing `-` + newline (§3.13). |
| `TEXT` | triple-quoted text block (§3.11). |
| `STAR` | `*` |
| `ARROW` | `>` |
| `DOT` | `.` |
| `COLON` | `:` |
| `SLASH` | `/` |
| `CONST` | `!` |
| `LSQ` / `RSQ` | `[` / `]` |
| `LB` / `RB` | `(` / `)` |

Indent is read directly from line leading-whitespace by the classifier (§3); there is no separate INDENT/DEDENT lexer phase.

---

## 3. Per-line classification

Each non-blank, non-comment line is classified into exactly one shape, determined by the first non-space character (after the indent) and a small lookahead.

### 3.1 Classification table

| First char (after indent) | Lookahead | Line shape |
| --- | --- | --- |
| anything that opens neither a meta nor a comment | the line ends with ` <T` | alternative line (§3.17), classified by this table once the marker is cut off |
| `+` | followed by digit | signed-number application (see §3.6) |
| `+` | followed by `+>` | test-attribute shorthand — `++> name` desugars to `[] +> name` (§3.4 / R-6.3.6) |
| `+` | otherwise | meta directive (§3.2) |
| `-` | followed by `->` | throwing-test-attribute shorthand — `--> name` desugars to `[] -> name` (§3.4 / R-6.3.6) |
| `-` | otherwise | application starting with literal — signed number, `--` empty bytes, etc. (§3.6) |
| `#` | — | comment (§3.3) |
| `.` | — | method-dispatch line (§3.5) |
| `\|` | — | pipe-application line (§3.14) |
| `[` | — | formation line (§3.4) |
| `"""` (start of line, no other content) | — | text-block opener (§3.11) |
| identifier | ends with `.` followed by space/EOL | reversed-dispatch line (§3.8) |
| identifier | otherwise | application or just-an-identifier (§3.6) |
| literal (`"…"`, `42`, `--`, `AB-CD`, `0xFF`, signed number) | — | application starting with literal (§3.6) |
| `*` | — | star tuple as application head (§3.6) |
| `(` | — | application starting with group (§3.6) |
| `I` | — | identity object as application head (§3.16) |

The classifier emits a **line-shape record**:

```
LineShape {
  indent: int
  kind: enum { Meta, Comment, Blank, Formation, Application, MethodDispatch,
               ReversedDispatch, InlinePhi, TextBlockOpen, TextBlockBody,
               TextBlockClose }
  outer_kind: OuterKind     // see §4 / Appendix A
  has_name_suffix: bool
  name_suffix: NameForm     // > name | >> | +> name | -> name | > name /sig | none
  has_horizontal_args: bool
  horizontal_arg_count: int
  has_inline_phi: bool      // line ends with `> [...] >`
  has_compact_tuple: bool
  compact_tuple_n: int      // -1 means absent; 0+ valid
  // ... raw token slices for the emitter
}
```

This record is the only artefact passed from the classifier to the validator (§5) and the emitter. It contains everything the cross-line rules need.

### 3.2 Meta directive — `+name [parts]`

R-3.2.1. Legal only at indent 0.
R-3.2.2. Legal only **before** any non-meta object has been emitted.
R-3.2.3. Each space-separated token after the `+name` becomes a `<part>` element. A leading `Q` in any part is promoted to `Φ`.
R-3.2.4. At most one space between parts.
R-3.2.5. `+` followed by a digit is **not** a meta (see §3.6 — it's a signed-number literal). If the digits do not form a valid `INT` or `FLOAT` token per §9.8, the lexer rejects with the error R-9.8.4 defines; **the parser does not silently fall back to interpreting the line as a meta**.

```
+architect yegor256@gmail.com         ← meta, legal at top
+version 0.0.0                        ← meta
+1.5                                  ← NOT a meta, it's a number literal
```

### 3.3 Comment — `# text`

A program may carry at most one comment block, and only on top of the file, before all metas and objects (issue #3993). It documents the whole program. Every other comment — indented, after a meta, after an object, or a second block lower down — is rejected. Objects are expected to be self-explanatory; per-object documentation is generated later by external tooling, not written by hand.

R-3.3.1. Leading-space count must be even (derived from R-2.2.1, which applies to every non-blank line including comments — restated here for readability).
R-3.3.2. The top comment block is a contiguous run of `#` lines at indent 0 on top of the file, before all metas and objects. It collects into a single **comment block** documenting the program (§6.4).
R-3.3.3. Inside the comment block, every line shares indent 0.
R-3.3.4. No blank line inside the comment block (§6.5.1).
R-3.3.5. At most one blank line may precede the comment block (§6.5.3).
R-3.3.6. A comment is allowed only in the top block. A comment that is indented, follows a meta, follows an object, or opens a second block is rejected: error "comment is allowed only on top of the file, before metas".
R-3.3.7. Exactly one blank line must separate the comment block from the first meta or object (§6.5.2). A block immediately followed by a meta or object, with no blank in between, is rejected: error "a blank line must separate the top comment block from the rest of the file".

```
# This is the file-level comment.
# Continued on the next line.

+package foo
+version 1.0.0

[] > foo
  # rejected — comments are allowed only on top of the file, before metas
  [] > bar
```

### 3.4 Formation — `[params] [> name [/sig]]`

R-3.4.1. Each parameter becomes a void child of the formation.
R-3.4.2. The standalone `@` parameter maps to `φ`. **Lexer note:** the §2.3 `NAME` token excludes `@`, so the `@` inside `[…]` is lexed as the `PHI` token, not as `NAME`. The void parameter list therefore accepts the token sequence `(NAME | PHI) (SPACE (NAME | PHI))*`, not just `NAME`.
R-3.4.3. The standalone `^` (`RHO` token) parameter maps to `ρ` and declares the formation's **parent** (R-3.4.11). It may stand in any position and may carry a readable name written right after it, `^name` (R-3.4.13), so the void parameter list accepts `(NAME | PHI | RHO | RHO NAME) (SPACE (NAME | PHI | RHO | RHO NAME))*`, with no space between the `RHO` and the `NAME` it carries.
R-3.4.4. No leading/trailing space inside `[ ]`.
R-3.4.12. The formation head's `[` must be closed by a matching `]` on the same line; a missing `]` is its own error, distinct from R-3.4.4's leading/trailing-space check, which never runs without a `]` to bound the search.
R-3.4.5. No double space between parameter names.
R-3.4.6. The formation line may end with one of the optional name suffixes (§3.10).
R-3.4.7. A void attribute may also be declared **vertically** as a `? > name` body line of the formation (the `?` is the `VOID` token of §2.3). It is equivalent to listing `name` among the bracket parameters: it emits the same void child (§9.4), in source order behind the head voids, so `[name] > foo` with body lines `? > bar` and `? > test` is identical in XMIR to `[name bar test] > foo`. The parser emits the voids of a formation ahead of everything else it holds — in particular ahead of an atom's `λ` marker (R-9.4), which is read off the head line but written out only once the last void has landed. The name may also be `^`, which declares the parent and emits a void named `ρ` (R-3.4.11), in whatever position it is written. Inside an atom, whose bracket head R-3.4.10 keeps empty, the name may instead be `@`, the only spelling left for a φ void there; it maps to `φ` per R-3.4.2 / R-9.3, the same way `^` maps to `ρ`. `? > name`, `? > ^` and `? > @`, each optionally followed by one type annotation (§3.4.8), are the **only** shapes the `?` marker may take: the marker is not a value, so it may not appear as an argument (`foo ? bar`), a method target (`?.read`), or a reversed-dispatch argument (`foo. ? q`), and a bare `?` or any other trailing tokens are an error. The form requires a name suffix and is legal only as a direct child of a formation, which has no children of its own (a deeper-indent line under a void is rejected). The `>>` auto-name suffix (§3.10) is rejected on a void, bare or with a handle (`? >>`, `? >> name`), and so is a `!` const marker (`` a void attribute must be written as `? > name` ``): a caller fills a void by its name (R-9.2.5), and no caller could name a void whose name the compiler made. A type annotation, however, is permitted inside an atom (§3.4.8). Reverse printing canonicalises a void to the bracket form, since the two are indistinguishable in XMIR — except where the bracket form cannot carry what the void holds: a type annotation (R-3.4.8) or membership in an atom (R-3.4.10), each of which prints vertically.
R-3.4.8. **Type annotations on voids (atom-only).** Inside an **atom** (a formation whose head carries `/sig`), a void — always a vertical one, per R-3.4.10 — may carry **exactly one** type annotation. Both forms below are optional; an unannotated void is left untyped (its type is inferred), and an annotated void may be followed by an unannotated one. Outside an atom either form is an error (`a void type annotation is allowed only inside an atom`), and the two forms are mutually exclusive on one void (`a void attribute may carry at most one type annotation`).

```
void-anno ::=  '/' type '?'?                    (own type; trailing ? = maybe-⊥)
            |  '/{' type (SPACE type)* '}'       (callback arg types; no ?)
type      ::=  one
one       ::=  type-var | path ('(' type (',' type)* ')')?
path      ::=  NAME ('.' NAME)* | 'Q' ('.' NAME)+
```

- **Own type — `? > name /type`.** `type` is a type tree (see *Type trees* below) with an optional trailing `?` that marks a **maybe-⊥** value and covers the whole type. Emits a `@type` attribute on the void's `<o>`. A `type-var` is emitted verbatim; every `Q.` root is promoted to `Φ.` at parse (R-9.3), and every other bare name is homed later by `add-default-package`. A trailing `?` is kept. Examples: `? > value /A?` emits `<o name='value' base='∅' type='A?'/>`; `? > s /Q.string?` emits `type='Φ.string?'`; `? > b /Q.pair(Q.number,Q.string)?` emits `type='Φ.pair(Φ.number,Φ.string)?'`.
- **Callback argument types — `? > name /{type …}`.** The void is itself a formation the atom fills; the brace list gives the types of *its* void parameters, which are the arguments the atom supplies to that branch. Each member is a type tree, members are separated by single spaces, and at least one is required. The optional marker `?` is **not** allowed inside the list (`? is not allowed inside a /{…} argument list`). Emits an `@args` attribute that keeps each member as a type tree. Examples: `? > not-found /{string io.file-error}` emits `<o name='not-found' base='∅' args='Φ.string io.file-error'/>`; `? > cant /{Q.string B}` emits `args='Φ.string B'`; `? > cant /{Q.a(Q.b,A) B}` emits `args='Φ.a(Φ.b,A) B'`. (The type-checker treats the callback's result as the atom's own return type; the parser records only `@args`.)

**Type trees.** The same `type` grammar is used in all three places a type is written: the atom's return signature (R-3.10.10), a void's own type, and each member of a callback list.

- A bracket list belongs to the name right before it. It gives the types of the voids of the object that name stands for, in declaration order, the way a positional call fills them. So `Q.posix.status-return(Q.number,Q.string)` is a `status-return` with a number in its first void and a string in its second. Brackets must follow a name (`brackets in a type must follow a name`, as in `/(Q.a,Q.b)` or `/Q.x(Q.a)(Q.b)`) and hold at least one type (`brackets in a type must hold at least one type`, as in `/Q.x()`). A type variable takes no brackets (`a type variable takes no brackets`, as in `/A(Q.bytes)`).
- There is no union of types: a `|` anywhere in a type is rejected where it stands (`a type must not contain |`), as in `/Q.true|Q.false`, `/Q.x(Q.a|Q.b)`, `/{Q.a|Q.b}` or `/Q.a | Q.b`.
- A `,` must stand between two types inside brackets (`a comma in a type must stand between two types inside brackets`), so `/Q.x(Q.a,)` and `/Q.a,Q.b` are rejected. The parser also rejects a `(` that is never closed (`unclosed bracket in a type`), a `)` with no `(` before it (`unmatched closing bracket in a type`), and a name written right after a `)` (`unexpected name after a closing bracket in a type`).
- A type has no spaces, so the annotation stays one word on the line. A type that goes on past a space, such as `/Q.x(Q.a, Q.b)`, is rejected (`a type must not contain spaces`).
- `?` may only end a void's own type. Inside brackets it is rejected (`optional marker ? is not allowed inside brackets`, as in `/Q.x(Q.a?)`), and so is a `?` anywhere else before the end of the type (`optional marker ? may stand only at the end of a void type`, as in `/Q.a?(Q.b)`). A return signature (R-3.10.10) and a callback list take no `?` at all.
- The parser checks only the shape of a type. It sees one file at a time, so whether a bracket list is as long as the object's voids is left to the lints.

In XMIR the whole type stays one string, with no spaces, in `@atom`, `@type` or `@args`. Every `Q.` root in it becomes `Φ.` (R-9.3) and every type variable stays as written. `resolve-aliases` and `add-default-package` treat each name in the tree the way they treat a lone name. For example, `/Q.posix.status-return(Q.number,Q.string)` emits `atom='Φ.posix.status-return(Φ.number,Φ.string)'`, and `/status(number,io.text,A)` ends up as `atom='Φ.status(Φ.number,io.text,A)'` after homing.

Every segment of a path is a `NAME` token (§2.3). This holds for every name of a type tree, in both annotation forms and in a return signature alike, so a scope token (`/$`, `/@`, `/^`) and any other segment that does not open with a lowercase ASCII letter (`/1foo`, `/-foo`, `/_foo`) is rejected (`type must be a dotted path of NAME tokens`) rather than homed into the default package.

Every `type-var` in an atom — the return signature, a `@type`, or an `@args` member — denotes the same variable when spelled with the same letter, universally quantified over that atom (§3.10.10). So `B` in `cant /{Q.string B}` is the `B` of `? > y /B`.
R-3.4.9. Vertical voids must stay **on top**: every `? > name` line must precede all non-void attributes of the formation body. A void that follows a non-void child — or sits between non-void children — is an error (`a void attribute must be declared above all other attributes`). For example,

```
[] > foo
  6 > six
  ? > x
```

is rejected, whereas `? > x` above `6 > six` is accepted. (Bracket-head voids are always above the body, so the rule constrains only the relative order of body lines.)
R-3.4.11. **The parent is a void named `^`.** A formation may declare the object it is dispatched off as an ordinary void named `^`, written either as a bracket parameter (`[^ x] > lt`) or as a body line (`? > ^`); both emit `<o name='ρ' base='∅'/>` (§9.4). As a body line the `^` is an ordinary name suffix (§3.10), so it admits the spacing every other name admits (`?  >   ^` binds the parent), and `> ^` written on any line that is not a void attribute is an error (§9.9). Its position among the voids is free — `[x ^] > foo` and a `? > ^` written after another void are both legal — because a dispatch looks the parent up by *name*, not by position. Being a void, it obeys R-3.4.9 like every other one: it may not stand below a bound attribute (`a void attribute must be declared above all other attributes`). Writing it first is good practice and a lint may one day say so, but the parser does not require it. Inside an atom the parent takes a type annotation like any other void (R-3.4.8, `? > ^ /Q.bytes`), and outside one it takes none. Whichever way the `^` is written, the formation that declares it must have a name (R-3.4.14).

R-3.4.13. **The parent may carry a readable name.** A bracket parameter written as `^name` — the `^` with a `NAME` right after it, no space between — declares the same parent void as `^` (R-3.4.11) and gives it a *file-local handle* `name` (R-3.10.12), so the body must write `name` wherever it would write `^` for this parent, and a bare `^` that reads it is rejected (`The parent of "foo" is named "name", write "name" instead of "^"`, with the method suffix carried over where one follows). Thus

```
[^s args] > printf
  s.^.bar args > @
```

is identical to `[^ args] > printf` with the body `^.^.bar args > @`, except that the `ρ` void carries the handle: `<o name='ρ' base='∅' local='s'/>` (§9.2). The handle resolves like every other one (R-9.2.3): a formation nested inside reaches it bare (`s`) or through its scope (`^.s`), and a second handle of the same name in the formation is an error (`duplicate local name 's'`). Only a bracket head spells it — a formation head or an only-phi head (R-3.10.8) — since a vertical `? > ^s` is not a name suffix (`name must start with a lowercase letter`), and an atom, whose voids are vertical-only (R-3.4.10), keeps the bare `? > ^`. Anything but a `NAME` after the `^` is rejected (`parameter names in voids must be NAME, @, ^ or ^NAME`). Reverse printing keeps the handle: the head prints `^s` back, a reference from the declaring formation prints as `s`, and one from a formation nested inside it prints as `^.s`, the way every other handle a nested formation reads keeps its `^.` hops.

R-3.4.14. **A formation with a parent has a name.** A name makes a formation an attribute of the formation around it, and that one is its parent. A nameless formation is nobody's attribute, so it may not declare `^`, `^name` or `? > ^` (`a formation that declares ^ must have a name`, reported at the `^`). `> name`, `>>`, `>> name` and the test arrows are all names; a lone `!` is none, and neither is a name on the `.method` line below the formation, which names the chain (R-6.2.2). Thus

```
foo > bar
  [^ x] >>                            ← auto-named, so it may declare its parent
    x > y
  [^ x]                               ← rejected: an argument with no name
    x > y
  5 > [^ x]                           ← rejected: the same as an only-phi line
```

A paren-grouped inline-phi (R-3.10.10a), an argument of an only-phi formation (§4.5) and a `<T` alternative (R-3.17.5) take no name at all, so a formation written there cannot declare its parent. The error rolls nothing back (§7): the formation stays in the tree, and the lines below it are parsed as usual. A nameless formation that sits directly in the body of another one, or at the top level, gets the ordinary missing-name error of its line (R-5.3.1, R-3.10.8) as well.

R-3.4.10. **Atom voids are vertical-only.** An **atom** must declare every void as a `? > name` body line; a non-empty bracket head on a `/sig` line is an error (`an atom must declare its void attributes vertically, as ? > name lines`). Only a vertical void can carry the type annotation a native contract needs (R-3.4.8), and a head that also held untyped voids would put them ahead of the typed ones wherever the source wrote them, since head voids come out before body ones. With the head empty, source order *is* void order, so an annotated void may be followed by an unannotated one without the two swapping places. A non-atom formation is untouched: it keeps both forms and may mix them freely.

```
[] > slice /Q.bytes                   ← atom: head empty, voids below
  ? > start /Q.number
  ? > len                             ← an untyped void may follow a typed one

[start len] > slice /Q.bytes          ← rejected: an atom's voids must be vertical
```

Outer kind: **`bare-formation`** (master; openness `open` for body).

```
[a b] > foo                           ← formation with two voids, named foo
[] > bar                              ← formation with no voids, named bar
[] > foo /number                      ← atom declaration (§6.3), voids go below
```

### 3.5 Method dispatch line — `.name [args] [> name]`

A line that begins with `.` is a *method-dispatch line*. The classifier produces line shape `MethodDispatch` regardless of how the cross-line machinery later promotes it (§5.2.3 extends it into `vmethod` or `vmethod-with-hargs`).

R-3.5.1. Leading `.` consumes the dot. The position recorded for the dispatch (`@pos`) aligns with the `.` itself, not with the method name (§9.1.3).
R-3.5.2. Name mapping inside the dispatch: `@` → `φ`, `^` → `ρ`. (Cross-references §9.3.)
R-3.5.3. Horizontal arguments are accepted after the method name; they become args of the method.
R-3.5.3a. **Fragile dispatch `?.`.** Anywhere the plain `.` dispatch operator is accepted, the fragile operator `?.` (`QDOT`, §2.3) is equally accepted: a horizontal chain link (`x?.read`, mixed `a.b?.c`), a `?.method` continuation line, and a reversed dispatch (`name?. …`). It parses identically to `.` and emits the same `<o>` — the only difference is an added `@fragile=''` marker on that link (§9.4). The operator is **syntax only** in this revision: the parser does not require `?.` for any target nor forbid `.`, because fragility is not known at parse time; enforcement (a fragile object must use `?.`) is a separate concern that reads the `@fragile` marker downstream. A `?` that is not immediately followed by `.` is the vertical-void marker (§3.4), not a dispatch.
R-3.5.3b. **Fragile-dispatch enforcement (warning).** A first, purely syntactic slice of the enforcement that R-3.5.3a deferred: when a regular `.` dispatch is performed **directly** on a fragile `?.` dispatch that was not applied, a `warning`-severity `<error check='fragile-dispatch'>` is reported (no type inference — only the in-chain case decidable from the `@fragile` markers is checked). `x?.y.a` warns (write `x?.y?.a`); `x?.y?.a` is clean; `(x?.y 1 2).a` is clean because the dispatch is on the result of an application, not directly on `?.y`. Structurally the offending link is a method dispatch (`@method`, no `@fragile`) whose immediately-preceding sibling is a *childless* fragile link — an application carries arg children and so does not match. The check runs before `wrap-method-calls` (on the flat chain) and covers horizontal, vertical, and reversed dispatch uniformly; the broader "object known to be fragile" case needs type inference and is out of scope.
R-3.5.3c. **Depth limit.** One chain holds 256 hops at the most. Otherwise: error `object nested deeper than 256 levels`, reported at the dot that goes too far. Every hop becomes one more level of the emitted tree, even though the source holds them all on one flat line, so the limit is the one R-5.2.7a puts on indentation, and it is there for the same reason.

R-3.5.4. **Cross-line ownership of standalone-`.method` rejection.** A `.method` line carries an optional name suffix; the line's *legality* is decided cross-line, not per-line. Three rules own the rejection paths:
  - **R-5.2.3(b)** — same-indent `.method` after a horizontally-completed predecessor.
  - **R-5.2.5** — `.method` as a deeper-indent line (no previous sibling at this indent).
  - **R-5.2.10** — `.method` at top level (empty stack).

  This rule exists in §3.5 only to point readers at those three locations from the per-line side of the spec.

Cross-line behaviour: covered in §5.2.3. The outer kind a `MethodDispatch` line ultimately becomes is decided there:

- 0 horizontal args on the line → top's kind becomes `vmethod` (still open for more continuations).
- ≥1 horizontal args → top's kind becomes `vmethod-with-hargs` (chain closes, horizontally-completed).

### 3.6 Application — `head [arg…] [> name]`

The largest single-line construct. `head` is one of:

- A paren group `( … )`, optionally followed by chained `.method.method` segments.
- A data literal (`"…"`, `42`, `--`, `AB-CD`, `0xFF`, signed number, hex), optionally followed by chained `.method.method` segments (e.g. `42.as-bytes`, `01-.eq x`).
- A `*` star tuple, optionally followed by chained `.method.method` segments (e.g. `*.with 1` — chains on `*` dispatch against the empty tuple object after the standard `*` → `Φ.tuple star=""` head emission of R-9.4.2).
- A bare identifier with optional chained `.method.method` segments.

After the head, zero or more space-separated arguments may follow. Each argument is itself a small dispatch:

- A group `( … )` (the parens are redundant unless the group contains more than one token or is followed by `.method`).
- A data literal with its method chain (e.g., `42.as-bytes` is one argument).
- A `*` tuple, optionally with its method chain.
- An identifier head with optional method chain.

R-3.6.1. Argument separation is by single space.
R-3.6.2. Inline binding `:label` or `:N` may follow an argument (§6.6).
R-3.6.3. All-or-nothing binding rule (§6.6.2) applies to the argument list.
R-3.6.4. The shape detector that classifies the line ignores characters inside parens and string literals — only top-level spaces and dots count.
R-3.6.5. **Horizontal formations are not arguments.** A `[params]`-headed expression is legal as a *top-of-line construct* (a `bare-formation` line, §3.4) — which includes appearing **as a vertical argument at deeper indent under another expression**. It is also legal as the inline-phi parameter list (`> [params] >`, §3.10). What is **rejected** is the horizontal anonym form: `[x]` (or `[x] body`) as a *horizontal* argument token inside another expression — typically wrapped in parens. The current ANTLR grammar admits the horizontal form via `scope : LB (happlication | hanonym) RB`; the new spec deliberately removes it.

Legal — formation as a vertical arg:

```
foo
  [x]                        ← legal: formation occupies its own line at deeper indent (vapp arg)
  5
```

Illegal — formation as a horizontal arg:

```
foo ([x] body)               ← rejected: horizontal formation as argument
foo [x] 5                    ← rejected: `[x]` in the horizontal arg list of foo
```

R-3.6.6a. **Depth limit.** Paren groups nest 256 deep at the most, counted over the whole line. Otherwise: error `object nested deeper than 256 levels`, reported at the opening parenthesis of the outermost group. Every group becomes one more level of the emitted tree, and the reader of a group parses its contents in turn, so the limit is the one R-5.2.7a puts on indentation and R-3.5.3c on a chain, and it is there for the same reason.

R-3.6.6. **A paren group is consumed whole.** The expression between `(` and `)` must account for every character inside it; a group is an expression, not a recovery boundary. Anything the inner expression leaves behind — an optional marker, a name suffix, a test attribute, any token that has no place at that position — is rejected (`unexpected content inside a parenthesised expression`) rather than dropped, so `foo (bar baz?)`, `foo (bar baz >)` and `foo (bar baz +> test)` fail the same way `bar baz?` does without the parens.

Outer kinds produced:
- Head only, no args, no chained `.method` → **`head`**. A `*` token alone in head position is also `head` kind, emitted with `@base='Φ.tuple'` and `@star=''` (see §9.4.2 "Star tuple as head"). Openness and wrappability are the same as any other `head`.
- Head with chained `.method.method…` but 0 horizontal args → **`hmethod`**. The head of the chain may itself be a paren group, a literal, `*`, or an identifier; the chain wraps it.
- Head + ≥1 horizontal arg → **`happlication`**. This subsumes "chain + args" — the chained head is *inside* the happlication, but the outer kind is happlication, not hmethod.
- Identifier-with-trailing-dot at line start (reversed dispatch) → covered by §3.8.

```
foo                                   ← head only
foo.bar.baz                           ← hmethod, 0 args
foo a b c                             ← happlication, 3 args
foo.bar 42 "x"                        ← happlication (head is hmethod, 2 args)
(foo bar).baz x                       ← happlication (head is hmethod over a group, 1 arg)
```

### 3.7 (Reserved)

This section number is reserved; the method-dispatch line continuation rules previously held here are folded into §3.5. Cross-references to §3.7 elsewhere in this spec resolve to §3.5.

### 3.8 Reversed dispatch — `name. [args] [> name | >> | +> name]`

The trailing-dot prefix-notation form.

R-3.8.1. The identifier ends with a trailing `.` followed by space or end-of-line. **The identifier preceding the trailing dot must be a single `NAME`, `PHI` (`@`), `RHO` (`^`), or `XI` (`$`) token** — no dotted paths and no `ROOT`/literal-rooted prefixes. Chained heads (`Q.x.foo.`) are not valid as the lead of a reversed dispatch — a trailing dot after `Q.x.foo` does not produce a reversed-dispatch line and is reported as a lexical/parse error.
R-3.8.2. **Horizontal form** — `name. arg1 arg2 …`:
  - `arg1` is the **dispatch target** of `.name`.
  - `arg2…` are method arguments of `.name`.
  - No vertical continuation under this line (closed for deeper-indent children).
  - Inline bindings on args follow §6.6, with the target-exclusion clause (§6.6.3).

R-3.8.3. **Vertical form** — `name.` with no horizontal args:
  - The next non-blank line must be at exactly `indent + 2` and **must not begin with `.`**.
  - That first deeper line is the target.
  - Subsequent same-indent siblings (at `indent + 2`) are method args of `.name`.
  - The line itself is closed for same-indent `.method` continuation until its child block ends.

R-3.8.4. The horizontal and vertical forms are **mutually exclusive** — no mixing on the same dispatch.

Outer kinds produced:
- Vertical form → **`bare-reversed`**.
- Horizontal form (with hargs) → **`reversed-with-hargs`**.

```
if. > @                               ← vertical bare-reversed, name @
  cond                                ← target
  then                                ← method arg 1
  else                                ← method arg 2

if. cond then else                    ← horizontal form, target=cond, args=then, else

if. false 1:a 2:b > second            ← horizontal form, target=false (no binding per R-6.6.3),
                                      ← method args 1:a and 2:b (both bound)
```


Illegal:

```
name. a b                             ← horizontal
  c                                   ← rejected: vertical continuation under horizontal reversed

name. > @                             ← bare reversed waiting for target
  .other                              ← rejected: first deeper line starts with `.`
```

### 3.9 Compact tuple — `head *N`

R-3.9.1. Syntactic form: a *head expression* followed by `*` and an optional integer `N` (default `0`). The head expression on a compact-tuple line is one of:
  - a `head` (bare identifier, `*`, or literal — though `*` as head is unusual on a compact-tuple line; see §9.4.2);
  - an `hmethod` with 0 horizontal args (e.g., `foo.bar *`).

  These are the same forms the grammar's `compactTuple : (hmethod | applicable) SPACE STAR INT?` admits. Heads carrying horizontal args (`happlication`, `reversed-with-hargs`) cannot also carry `*N` — the compact-tuple marker comes after the head and before any args. A reversed-dispatch head (`bare-reversed`) is not a valid compact-tuple head; `name. *N` is not legal syntax. The marker counts as an argument, because the head gets the tuple whatever `N` is, so a head that takes no arguments takes no marker: `(5 > [x]) *1` is rejected by R-3.10.10a and `I *1` by R-3.16.1, while `(5 > [x]).bar *1` and `I.eq *1` are legal.
R-3.9.2. The head's vertical children are partitioned:
  - The first `N` children become direct positional arguments of the head.
  - The remaining children are collected into a single `Φ.tuple @star` argument appended at the end.
R-3.9.3. If the number of children is less than `N`, the line is reported as an error.

R-3.9.4. **`N = 0` is legal.** A 3-line block

```
seq * > @
  true
  false
```

is a perfectly valid compact tuple: the head is `seq` (a `head`-kind expression), `N` defaults to 0, and the two vertical children become elements of the synthesised `Φ.tuple`. This is the canonical "tuple of N elements as one arg" form.

R-3.9.4a. **Size limit.** A tuple holds 256 elements at the most, since each of them becomes one more level of the emitted tree. Otherwise: error `object nested deeper than 256 levels`, reported at the line of the tuple.

R-3.9.5. The marker must be preceded by a space. A `*` glued to the head ends the name (§2.3), so `foo.bar*1` is the head `foo.bar` with a glued marker, not a dispatch on an attribute called `bar*1`, and the line is rejected: error "compact tuple marker must follow a space".

Outer kind: **`compact-tuple`** (open for vertical children; closed for `.method` continuation until the block ends).

```
sprintf * > first                     ← N=0, all children tupled
  x
  y

sprintf *1 > second                   ← N=1, first child direct, remainder tupled
  x
  y
  z

sprintf *2 > third                    ← N=2, first 2 direct, remainder tupled
  x
  y
  z
```

### 3.10 Name suffixes (after any head construct)

There are **four base forms** of name suffix (mutually exclusive on any one line) plus **two inline-phi composite forms** that incorporate a base form. A line may carry at most one suffix overall.

**Base forms:**

| Form | Meaning |
| --- | --- |
| `> name` | Explicit name. Optional trailing `!` for const. Optional ` /sig` to declare an atom. |
| `>>` | Auto-generated name (deterministic, derived from line and column). Optional `!`. Optional trailing `NAME` — a file-local handle (R-3.10.12). Atom signature forbidden. |
| `+> name` | Truthy test attribute. `name` must be a `NAME` token, not `PHI` (`@`) — see R-6.3.5. Legal only at indent level 1 of a top-level object (§6.3). |
| `-> name` | Throwing test attribute — expected to throw. Same rules as `+> name`; emits the `n🌵` marker prefix instead of `p🌵` (§9.4). |
| (none) | Allowed unless the object is a plain child of a formation (§6.2). |

**Inline-phi composite forms** (introduce an inline-phi formation as the line's outer kind):

| Form | Meaning |
| --- | --- |
| `> [params] > name` | Inline-phi formation with **explicit** name. |
| `> [params] >>` | Inline-phi formation with **auto-generated** name (the right-hand side `>>` replaces `> name`). |

R-3.10.1. Inline-phi mechanics: the LHS of the leftmost `> [` is the formation's body (assigned to `φ` of the inline-phi formation); the formation itself is named by the suffix on the right. The LHS head must fit on the same line. When the LHS carries no horizontal args its `φ` is open and accepts a deeper-indent vertical-argument block; when the LHS is a happlication the line is closed for deeper-indent children (§4.5).

Examples:

```
right x.neg > [x] > left                  ← explicit name
f.put (f.as-number.plus 1) > [s] >>       ← auto name
"x" > [a b] > pair                        ← multi-param
```

R-3.10.2. `>>` cannot carry `/sig` (auto-named atoms are nonsense).
R-3.10.3. `> name! /sig` is rejected (const + atom forbidden together).
R-3.10.4. Const-marking (`!`) follows the main suffix table at the top of §3.10: any **name suffix** (explicit `> name!` or auto-generated `>>!`) may carry `!`. In inline-phi composite forms, the `!` attaches to the **RHS** name (`> [params] > name!` and `> [params] >>!`), never to the LHS expression — the LHS has no name slot of its own (see R-3.10.5). The only constraint specific to auto-names is R-3.10.2 (`>> /sig` rejected). Const-marking an auto-generated name has limited practical use but is syntactically valid; user choice.
R-3.10.5. The LHS of inline-phi (the body, before `> [`) cannot carry its own `!`. `!` is a name-suffix modifier; the LHS has no name of its own — the line's only name lives on the RHS.
R-3.10.6. The LHS of inline-phi must be non-empty: at least one expression with outer kind `head`, `hmethod`, or `happlication` must precede the `> [`. A bare `> [x] > name` with no LHS is rejected. *Note on parentheses:* a paren group is not its own outer kind — it is a head-shape inside `head`/`hmethod`/`happlication` (see R-3.6 "head ... is one of: A paren group `(...)`"). The LHS may therefore appear paren-wrapped, but the kind classification still resolves to one of the three listed above. Two further LHS restrictions tighten the grammar deliberately:
  - The LHS may **not** be a `reversed-with-hargs` line (e.g., `if. a b c > [x] > foo` is rejected).
  - The LHS may **not** be a `bare-formation` (e.g., `[x] > [y] > name` is rejected). The grammar's `onlyphi` rule admits `hformation` as LHS, but horizontal formations are entirely removed from the new spec (R-3.6.5), so this case is rejected by the formation-removal rule as well.

  Only the four kinds enumerated above (head, hmethod, happlication, paren group) are permitted as inline-phi LHS.
R-3.10.7. **Exactly one `> [params]` suffix per line.** Chained inline-phi suffixes (`expr > [a] > [b] > name`) are rejected, even though the underlying grammar can express them. The construct is unused in practice and adds parsing complexity for no gain.
R-3.10.8. **Inline-phi suffix variants.** The right-hand suffix on an inline-phi line may take any of these forms (optionally with `!` const on the name): `> [params] > name` (explicit name), `> [params] >>` (auto-generated name), `> [params] +> name` (truthy test attribute), `> [params] -> name` (throwing test attribute), or bare `> [params]` (anonymous — the formation gets no name of its own, so it is legal only where an anonymous object is: an argument, or a paren group per R-3.10.10a; directly inside a formation body it is rejected, `inline-phi formation must carry a name on the right`, and with a `^` among its params it is rejected everywhere, R-3.4.14). All shapes are accepted by the parser; the test-attribute forms additionally inherit the depth constraint of R-6.3.3. An atom signature is **not** among them: an atom declares its voids vertically (R-3.4.10) and holds nothing but tests (R-6.3.1), while an only-phi line declares a void in brackets and binds `φ` to an expression, so `/sig` on one of these lines is rejected (`an only-phi formation cannot be an atom`). **Compact test shorthand `++>` / `-->`.** A parameterless test attribute whose only binding is the `φ` decoratee also has a collapsed spelling that merges the empty `[]` param list with the `++>` (truthy) or `-->` (throwing) head shorthand (R-6.3.6): `lhs ++> name` is sugar for `lhs > [] +> name`, and `lhs --> name` is sugar for `lhs > [] -> name`. The `++>` / `-->` marker is recognised in this inline-phi suffix position only when preceded by a space (a leading `++>` / `-->` at the head of a line is the bare-formation shorthand of R-6.3.6, not an inline-phi suffix). XMIR emission is identical to the expanded `> [] +> name` / `> [] -> name` form.
R-3.10.9. Anything after the name is reported as "unexpected content" without aborting the line.
R-3.10.10a. **Anonymous inline-phi as a paren-grouped value.** Inline-phi formations are normally line-level suffixes (R-3.10.1), but the bare form `body > [params]` (no `> name` / `>>` / `+> name` on the right) is **also legal inside a paren group** as a value-level expression: `(body > [params])`. The group then evaluates to an anonymous formation with the given params and `body` bound to its `φ` slot; the enclosing context (a horizontal arg, the LHS of a binding, etc.) supplies any naming. Only the bare (anonymous) form is permitted in this position — `(body > [params] > name)`, `(body > [params] >>)`, and `(body > [params] +> name)` are rejected: naming and test attributes must attach at line level. The group never carries a name of its own, so its formation may not declare its parent (R-3.4.14): `foo (5 > [^ x])`, `(5 > [^ x]).foo` and `(5 > [^ x]) > [y] > foo` are all rejected, `^name` included. The last one is written as `[y] > foo` with `5 > [^ x] > @` below. The construct is rare; the canonical use is passing a one-parameter formation as a horizontal arg without dedicating a separate line, e.g. `malloc.of 8 (m.put 10 > [m])`.

A formation in parentheses takes **no direct arguments** (`horizontal formation not allowed as argument`). An argument would become one more child of the formation, next to its voids and its `φ`. This holds for an argument on the same line, for the `*N` marker of a compact tuple (R-3.9.1), and for a deeper-indent line under a formation with a binding, such as `(5 > [x]):a`. The error is reported at the formation when the argument is on its line, and at the offending child when it is below. Extra parentheses around the formation change nothing. When a method is called on the formation, the argument belongs to the method and is legal:

```
(5 > [x]) 1 > foo                     ← rejected: the formation takes no arguments
((5 > [x])) 1 > foo                   ← rejected: the same formation
(5 > [x]) 1 > [y] > foo               ← rejected: the same application, as a φ
bar ((5 > [x]) 1) > foo               ← rejected: the same application, inside a group
(5 > [x]).plus 1 > foo                ← `1` is an argument of `plus`
((5 > [x]).plus) 1 > foo              ← so it is here
bar (5 > [x]) 1 > foo                 ← `1` is an argument of `bar`
```

**Atom signature `/sig`.** The `sig` is a type tree as in R-3.4.8, without a trailing `?`. In its simplest form it is a **type variable**, a single `NAME`, or a dotted path of names optionally rooted at `Q`:

```
/sig      ::=  type                       (R-3.4.8; no trailing ?)
type-var  ::=  'A' | 'B' | 'C' | 'D' | 'E' | 'F'
```

R-3.10.10. `sig` declares the atom's return type. A `NAME`/dotted form names a **concrete** forma (`/number`, `/bytes`, `/Q.org.eolang.number`). A tree names a concrete forma together with the types of its voids (`/Q.posix.status-return(Q.number,Q.string)`), under the rules of R-3.4.8. A `type-var` declares a **generic** return: a universally-quantified type variable scoped to the atom. Same letter ⇒ same type throughout that atom; distinct atoms are independent. The variable set is capped at `A`–`F` (six) for now; any other letter, or a multi-character uppercase-initial token, used where a variable is expected is rejected (`type variable must be one of A-F`). A return signature carries **no** trailing `?`: the optional marker is legal only on a void attribute (§3.4.8), so `/A?` and `/Q.a(Q.b)?` on a return are rejected (`optional marker ? is allowed only on a void attribute`). A bare `/Q` (root alone, no dot-name) is rejected, as are the other malformed sigs (bare `/`, trailing dot `/Q.`, sigs starting with `.`).
R-3.10.11. Every `Q` root in a concrete `sig`, at its head and inside its brackets alike, is promoted to `Φ` in XMIR (the source→XMIR mapping table in §9.3 is the single source of truth for all Q→Φ / @→φ / ^→ρ promotions). A `type-var` is emitted **verbatim**: never `Φ`-promoted, never alias-expanded, never homed by `add-default-package` (§9.3).

R-3.10.12. **File-local handles — `>> name`.** A `>>` auto-name suffix may carry an optional trailing `NAME`: a *file-local handle*. The object stays **anonymous** — it still receives its cactus `@name` (§9.2) and never enters the visible namespace, though `>>` does count as a name where a rule asks for one, as R-3.4.14 does for a formation that declares `^` — but `name` becomes a typeable alias for that cactus name, usable anywhere in the same `.eo` file (`resolve-local-names`, §9.2, rewrites references to the cactus name). So an anonymous helper can recurse by its handle or be reached from a sibling — unlike plain `> name`, which would expose `name` on the enclosing object's public surface. Accepted uniformly wherever bare `>>` is (bare formation, inline-phi formation, application, method continuation R-3.5, reversed dispatch R-3.8, compact tuple R-3.9, text block R-3.11.4, pipe R-3.14), but never on a vertical void (R-3.4.7), and a parent bracket parameter carries one too, written `^name` (R-3.4.13), where the handle names the `ρ` void rather than a cactus one; `!` const stays allowed (`>>! name`), `/sig` stays forbidden (R-3.10.2). A handle declared twice within one enclosing formation is a compile-time error (`duplicate local name 'name'`), while two sibling formations may each declare a handle of the same name; a reference with no matching handle is left untouched for later scope resolution. See §9.2 for the emission and the `handle → cactus-name` rewrite.

A file-local handle (`>> name` or `^name`) that shares its name with a void or
bound attribute of its declaring formation is a compile-time error
(`local name 'name' hides the attribute 'name'`). The handle and attribute may
share a name when they belong to different formations.

### 3.11 Triple-quoted text block — `"""`

R-3.11.1. An opening `"""` with nothing else on the line opens a block.
R-3.11.2. Body lines must be indented at least as deep as the opening; the block's text is the body lines joined by `\n` with the opening indent stripped.
R-3.11.3. A `"""` on its own line (at the opening indent) closes the block.
R-3.11.4. After the closing `"""`, a method chain is allowed (`""".as-bytes`), then the optional binding and suffix.
R-3.11.5. An unclosed block is reported at end-of-stream as a recoverable error.

```
"""
hello
world
""" > text-value                      ← multi-line string named text-value
```

### 3.12 Inline binding — `:label` or `:N`

R-3.12.1. After an object body in an argument position, `:label` may appear, setting the attribute the argument attaches to. Only a void can be filled this way, and since a void is hidden behind `v🌵` in canonical XMIR, so is the label (R-9.2.5).
R-3.12.2. `:N` (digit) maps to `α0`, `α1`, … positional slot names.
R-3.12.2a. `:^` is forbidden: dispatch fills the parent the callee declares (R-3.4.11), so it cannot be filled by an argument binding. Use `y.lt x` to dispatch `lt` from `y` and bind `x` to its first void other than the parent.
R-3.12.3. Binding is forbidden inside formation context — plain children carry their name via the name suffix, not the binding (§6.2).
R-3.12.4. Binding rules in same-indent groups (§6.6) apply.

### 3.13 Multi-line BYTES literal

A BYTES literal that ends a line with a trailing `-` continues on the next line. This is the one exception to "lines are atomic units of classification" — the lexer must recognise the continuation before line classification (§3.1) runs.

R-3.13.1. A BYTES token has one of three forms:
- `--` — empty bytes.
- `BB-` — a single byte (two hex digits) followed by `-`. **Complete on its own line**, unless the line below it opens with `-` (R-3.13.1a). A bare `CA-` followed by anything else is a single-byte literal, never the opening chunk of a multi-line BYTES.
- `BB-BB(-BB)*` — two or more bytes joined by `-`, optionally followed by `-` and a newline, then another `BB(-BB)*` chunk. Continuation may repeat. An undashed continuation chunk of one byte does not carry the literal further; a dashed one does (R-3.13.1a).

R-3.13.1a. A continuation chunk may lead with `-`, written `-BB(-BB)*`, and that dash joins it to the chunk above instead of doubling the separator: `44-` over `-43-FE` is the literal `44-43-FE`. Only the dashed form lets a one-byte chunk open or carry a multi-line literal, so a one-byte line stands alone whenever the line under it does not lead with `-`, and the two forms may be mixed within one literal.

R-3.13.1b. `BB` is two **uppercase** hex digits: `0A-` is a byte, `0a-` is not. R-9.8.3 reads `HEX` either way, and bytes do not, so that the one spelling a program may carry is the one the printer writes.

R-3.13.1c. A token that opens with a hex digit and holds a `-` is read as a BYTES literal, and nothing of it may be left over: an odd hex run, a lowercase digit, a doubled dash, or any tail the forms above do not cover is `invalid bytes literal`, reported at the column where the token starts rather than at the character the reader stopped on. A dash with nothing after it ends the literal, so it is a dangling continuation dash only when the token ends there; `0A-0B--0C` goes on for two more digits and is malformed instead.

R-3.13.2. The continuation indent of the second and subsequent chunks must be at least as deep as the indent of *the line that began the BYTES token* (the first chunk's line, not the enclosing expression). Lower indent terminates the literal and is an error.

R-3.13.2a. **Position attribute for multi-line BYTES.** The emitted `<o>` for a multi-line BYTES literal records `@line` and `@pos` from the **first chunk's line** (the line where the token starts), not from the continuation line. The token spans multiple source lines but is positioned at its opening.

R-3.13.3. The continuation chunks are part of the **same token** — they do not produce separate LineShape records. The classifier sees one line containing the whole multi-line literal, with its source span covering all the affected source lines.

R-3.13.4. A comment, blank line, or any non-byte content inside the continuation is an error.

R-3.13.5. The last chunk may close the literal with a name suffix, written `BB(-BB)* > name` or `BB(-BB)* >> name`, and the dash-joined form of R-3.13.1a may carry one too. The name belongs to the merged token rather than to the chunk it is written on, so `CA-FE-` over `BE-BE > ml` is one BYTES literal of four bytes named `ml`. The suffix ends the literal: no chunk follows it, and it is part of the token rather than the non-byte content R-3.13.4 refuses.

Example:

```
size.
  CA-FE-                               ← first chunk, ends with trailing `-`
  BE-BE                                ← continuation chunk
```

The two indented lines under `size.` form **one** BYTES literal `CA-FE-BE-BE`, occupying one argument slot of the reversed dispatch `size.`.

```
foo
  44-                                  ← one-byte first chunk, opened by the dash below
  -43-FE-A8-                           ← dashed continuation chunk
  -CD-C3-67-FE-8D                      ← last chunk, no trailing `-`
```

Those three lines are the literal `44-43-FE-A8-CD-C3-67-FE-8D`.

Illegal:

```
size.
  CA-FE-
                                       ← rejected: blank line inside multi-line BYTES
  BE-BE

size.
  CA-FE-
  # a comment                          ← rejected: comment inside multi-line BYTES
  BE-BE
```

**Implication for the classifier.** Before §3.1 runs, the lexer must scan ahead: if a line's last non-whitespace character is `-` and that line contains a partial BYTES token, or holds one byte with a dashed BYTES line under it, the lexer consumes additional lines until the BYTES token is complete, then emits a single virtual line for classification. The indent stack (§5) is unaffected — the multi-line BYTES is one expression at one indent.

### 3.14 Pipe application — `| [arg…] [> name]`

A line whose first non-space character is `|` is a *pipe-application line*. It applies arguments to the **same-indent predecessor** — the object declared on the lines just above it — without naming that object at the call site. This is the surface form of phi-calculus *formation-with-application* `⟦…⟧(…)`: the predecessor is formed, then the pipe supplies its arguments. The `|` reads as an up-arrow to "the object above".

R-3.14.1. When anything follows the `|` — a horizontal argument list (§3.6), a name suffix (§3.10), or both — a single space separates it from the pipe. Nothing has to follow: the vertical form (R-3.14.3) carries no argument list and may carry no suffix either, and then the line is the bare `|` alone, since `| ` with a trailing space is rejected by R-2.2.5. The tail is parsed exactly as an application's argument list plus suffix — the pipe supplies the arguments; the *head* is the implicit predecessor.

R-3.14.2. **Predecessor requirement.** The stack top at the pipe's indent must be a **formation** (`bare-formation`, `inline-phi-formation` or `identity-object`) or another **pipe-application**, and it must be **named** (an explicit `> name` or an auto-generated `>>`). A pipe with no predecessor (top-level / empty stack), a deeper-indent ("descending") pipe, or a pipe whose predecessor is an unnamed formation, a plain value, an application, or any `.method` dispatch is an error. The named requirement is what lets the pipe refer to the predecessor by name (R-3.14.7); an unnamed formation cannot be a pipe target — give it a `>>`.

R-3.14.3. **Two forms**, distinguished by whether horizontal args are present on the line:
  - **Horizontal form** — `| arg1 arg2 … [> name]` (≥1 arg): the args are the application arguments. The line takes no deeper-indent children (`vertical-completed`), but may still be wrapped by a same-indent `.method` (§3.5) or extended by a following pipe (chained application, R-3.14.5).
  - **Vertical form** — `| [> name]` (0 args on the line): a deeper-indent argument block follows, exactly as under a `vapplication` head (§4.1). The args become the application arguments.

R-3.14.4. **No pipe after `.method`.** A pipe may follow a formation or another pipe only. Once a `.method` has dispatched an attribute off the predecessor, the formation is no longer the object in hand, so a pipe after a `.method` line (of any completion state) is rejected. Cross-line ownership: §5.2 (R-5.2.4a / R-5.2.5a / R-5.2.11a). Conversely a `.method` **after** a pipe is legal (the pipe application is a complete value); a pipe after a pipe is legal (R-3.14.5).

R-3.14.5. **Chaining.** Consecutive pipe lines build left-associated applications: `| a` then `| b` after formation `F` is `((F a) b)`, two applications. Each pipe in a chain is its own object and so must be named (R-3.14.2 applies to the *predecessor*, which for the second pipe is the first pipe). Contrast a single `| a b` (one application, two args).

R-3.14.6. Name suffix per §3.10: `> name`, `>>`, or none (the last only when the pipe is an unnamed intermediate immediately wrapped by a `.method`, which names the whole chain). The atom signature `/sig` and the test attribute are rejected — a pipe is an application, not a formation. All three test markers of R-3.10.8 are refused alike, so `| 5 ++> t` and `| 5 --> t` are rejected the way `| 5 +> t` is; without the check `--` at the head of `-->` reads as an empty bytes literal and the line quietly becomes an ordinary attribute. All-or-nothing inline binding (§6.6) applies to the argument group.

R-3.14.7. **Emission / XMIR.** A pipe line desugars to an ordinary application whose head is a reference to the (named) predecessor. So `| a > r` after a formation `F` (named `F`) is identical in XMIR to `F a > r`; `| a` then `| b` after `F >>` (auto-name `A`) is `A a` (auto-named) followed by `A′ b`. The parser emits the pipe line as a base-less `<o pipe=''>` with the args as children; the `wrap-applications` reshape (§9) sets `@base` from the preceding sibling's `@name`, so every downstream pass (scope resolution, base rolling) treats it as a hand-written application. The `@pipe` marker is **kept** on the application, as a cosmetic hint that lets the printer restore the compact `|` syntax (#5684); every compilation pass reads `@base` and ignores the marker.

R-3.14.8. **Predecessor placement — body vs argument block.** Where the predecessor formation ends up depends on where the pipe sits:
  - **Body of a formation** (the pipe's parent is abstract): the predecessor stays in place as a named attribute alongside the pipe application, so both are visible to siblings. `[x] > foo` then `| 5 > foo5` yields two attributes, `foo` and `foo5 = foo 5`.
  - **Argument block** (the pipe's parent is an application, so its siblings are collected as positional arguments): leaving the predecessor in place would make the enclosing application receive it *and* the pipe application as two arguments. Instead the predecessor **floats up** to the nearest enclosing abstract object (via `vars-float-up`, §9) and leaves no argument slot of its own, so the enclosing application receives exactly one argument — the pipe application referring to the floated definition. `wrap-applications` marks such a predecessor with a transient `@float-up`; `vars-float-up` consumes it. For example,

    ```
    [] > foo
      bar > @
        [] > hello
        | 5
    ```

    is identical in XMIR to

    ```
    [] > foo
      bar > @
        $.hello 5
      [] > hello
    ```

Outer kind: **`pipe-application`** (openness `open` for the vertical form's body, `vertical-completed` for the horizontal form).

```
[] > app
  [x] > foo                           ← named formation
    x.plus x > @
  | 5 > foo5                          ← foo5 = foo applied to 5 (i.e. (5).plus 5)

  [a b] >>                            ← auto-named (anonymous) formation
    a.plus b > @
  | 2 3 > pair                        ← one application, two args, referring to the auto-name
```

A pipe belongs inside a body or an argument block, never at file level: the
predecessor and the pipe are two objects (R-3.14.8), and a file holds one.

Illegal:

```
6 > six
| 5 > n                               ← rejected: predecessor `six` is not a formation or pipe

[x] > foo
  ...
.x
| 6 > n                               ← rejected: pipe after a `.method`

| 5 > n                               ← rejected: no object above
```

### 3.16 Identity object — `I`

An `I` token is *the one-character spelling of the identity object* `x > [x]` — the formation that binds a single void and decorates it, so that dataizing it dataizes whatever was applied to it. It is the object counterpart of the [identity function](https://mathworld.wolfram.com/IdentityFunction.html), and it reads best where a callback is asked for but nothing is to be done with the value:

```
"hello".at 1.5 I                      ← the error branch hands the message back
```

R-3.16.1. `I` is a value: it is recognised wherever a value is expected — as a line head, as a horizontal argument, as a vertical one, and inside a paren group — and takes a `.method` chain with the ordinary application shape (§3.6), including a same-indent continuation. It takes **no direct arguments**, in any position: a bare `I` line cannot receive a deeper-indent child, and neither can an only-phi line whose `φ` is a bare `I`; horizontal arguments and the `*N` marker (R-3.9.1) are rejected. Extra parentheses, as in `( I ) 5`, change nothing. An argument after a `.method` belongs to the method, so it is legal on the same line and below it.

```
I 5 > r                               ← rejected: the identity takes no horizontal arguments
foo (I 5) > r                         ← rejected: the same application, inside a group
I *1 > r                              ← rejected: the tuple would be an argument of the identity
I.eq 5 > r                            ← `5` is an argument of `eq`
foo (I.eq 5) > r                      ← so it is inside a group
I > r                                 ← rejected: a bare identity cannot receive a vertical argument
  5

I
.eq > r                               ← a same-indent method may wrap the identity
  5                                   ← the method, not `I`, receives the argument
```

R-3.16.2. **The void.** The void `I` binds is always named `x`, since nothing but the φ ever reads it. A same-named attribute of an enclosing formation does not capture that φ: the void is the nearest declaration of `x`, so scope resolution binds to it.

R-3.16.3. **Emission / XMIR.** The parser emits a base-less `<o>` with two children in this order — the void `<o name='x' base='∅'/>` and the decoratee `<o name='φ' base='x'/>` — which is exactly what the spelled-out `x > [x]` emits.

R-3.16.4. **Outer kind.** A bare `I` line is an `identity-object` (Appendix A) with `vertical-completed` openness: it cannot receive direct deeper-indent children, but a same-indent `.method` may wrap it. A pipe may still apply arguments to a named identity object (R-3.14.2). An `I` carrying a chain takes the outer kind of the underlying application (§3.6).

### 3.17 Alternative — `expr <T`

A line whose expression ends with the `RECOVER` token `<T` (§2.3) is the *alternative* of the expression it stands under: what that expression turns into when it terminates. The line is sugar for the `recovered` object of the runtime, so

```
x.read
  100
  00-11-22 <T
```

is identical in XMIR to

```
Q.recovered
  x.read 100
  00-11-22
```

R-3.17.1. **Lexing.** The marker is the last token of the line (§2.3). Once it is cut off, the rest of the line is classified by §3.1 as usual: a head, a method chain, an application with horizontal arguments, a reversed dispatch, a compact tuple, an anonymous formation or an anonymous only-phi formation, with a deeper-indent block of its own where its shape takes one. A `<T` anywhere else on a line is rejected: with `` a `<T` alternative cannot carry a name `` when a name suffix follows it (`42 <T > x`), and with `` `<T` must stand at the end of a line `` otherwise. The closing `"""` of a text block does not take the marker.

R-3.17.2. **The expression recovered.** The alternative is a deeper-indent line, and it recovers the whole expression it stands under — the parent of §5.2 Step C, or of the sibling it replaces under R-5.2.4 — with its head, its chain and all its arguments, horizontal and vertical. A `<T` line at the top level is rejected (`` a `<T` alternative must stand under the expression it recovers ``), and so is one directly inside a formation body, an atom's included (`` a `<T` alternative cannot stand directly inside a formation ``), since neither has an expression to recover. Under an only-phi formation the expression recovered is the φ, so `foo x > [y] > bar` over `0 <T` is `[y] > bar` whose φ is `Q.recovered (foo x) 0`. Under a vertical method chain the alternative belongs to the last `.method` link, which holds the chain (§9.0.3), so `x`, `.read` and `  42 <T` recover `x.read`. A same-indent `.method` after the block wraps the recovered object: `x.read`, `  42 <T` and `.plus 1` make `(Q.recovered x.read 42).plus 1`.

R-3.17.3. **Openness.** The alternative is not an argument, so it may stand under an expression that R-6.1.1 or R-6.1.3 closes for deeper-indent lines: an application with horizontal arguments, an only-phi formation whose φ has them, a horizontal pipe, a formation in parentheses, or the identity object. This is the one exception to R-5.2.6. It does not reopen the expression for anything else, so a same-indent `.method` after a horizontally completed expression is still rejected by R-5.2.3(b), alternative or not. A void attribute takes no alternative, since it takes no deeper-indent line at all (R-3.4.7).

R-3.17.4. **One, and last.** An expression has one alternative at most (`` an expression may have only one `<T` alternative ``), and the alternative is the last line of the expression's block: a line after it at the same indent is rejected (`` a `<T` alternative must be the last line under the expression it recovers ``). The block under the alternative line belongs to the alternative.

R-3.17.5. **A whole line, with no name.** The alternative line carries no name suffix (`` a `<T` alternative cannot carry a name ``), whether `> name`, `>>`, a test arrow or a named inline-phi; a bare `!` stays legal, as on any argument, since it names nothing. A same-indent `.method` after it is rejected (`` method continuation not allowed after a `<T` alternative ``), and so is a `<T` on a `.method` continuation line (`` a method continuation cannot be a `<T` alternative ``) or on a pipe line (`` a pipe cannot be a `<T` alternative ``): each would make something other than one whole line the alternative.

R-3.17.6. **Not an argument.** The alternative takes no slot among the arguments of the expression it recovers. It carries no binding (`` a `<T` alternative cannot carry a binding ``), joins no argument group of R-6.6.2 and R-6.6.5, is neither counted by a compact tuple's `*N` nor put into its `Φ.tuple` (R-3.9.2), and cannot be the target of a reversed dispatch (`` a `<T` alternative cannot be the target of a reversed dispatch ``).

R-3.17.7. **A name binds the whole recovered object.** The name suffix on the naming line of the expression recovered (§6.2) — `> name`, `>>`, `>> handle` and the `!` const marker — names the recovered object, not the raw expression, and so does a `:label` binding (§3.12) that fills a slot with the expression. So `scope >> value!` over `true <T` gives the handle `value` and the const marker to `Q.recovered scope true`, and `value` is `true` wherever it is read. An only-phi formation keeps its own name, since its φ is what is recovered.

R-3.17.8. **Emission / XMIR.** The parser emits the alternative's `<o>` as a child of the `<o>` of the expression recovered (for a method chain, of its last link, per §9.0.3), after all its arguments but the empty `Φ.tuple` a compact tuple may append when it closes (R-3.9.2), and marks it with `@alternative=''`; for an only-phi alternative the mark sits on the formation rather than on its φ. The `wrap-recoveries` reshape, which runs right after `wrap-method-calls` (§9), rewrites every `<o>` holding a marked child into an application `<o base='Φ.recovered'>` with two positional arguments: the `<o>` without the alternative, then the alternative without the mark. The `@name`, `@local`, `@const`, `@as` and `@float-up` attributes move from the `<o>` to the application (R-3.17.7), which also copies `@line` and `@pos`; all other attributes stay on the `<o>`. The base carries its root `Φ`, so an attribute called `recovered` in scope cannot shadow it, and no `@alternative` is left after the reshape. For example, `x.read > r` over `  1` and `  2 <T`, in a formation with the void `x`, becomes:

```xml
<o name="r" base="Φ.recovered" line="2" pos="3">
  <o base=".read" line="2" pos="3">
    <o base="x" line="2" pos="2"/>
    <o base="Φ.number" line="3" pos="4">…</o>
  </o>
  <o base="Φ.number" line="4" pos="4">…</o>
</o>
```

---

## 4. Multi-line expressions and their outer kinds

Single-line expressions (§3) carry their full meaning on one line. Multi-line expressions span a head line plus deeper children, with their outer kind determined by what follows.

### 4.1 Vertical application — `head` + child block

A line whose outer (after classification) is `head` or `hmethod` (0 args) becomes a **`vapplication`** as soon as at least one deeper-indent child line appears.

```
malloc.for > @                        ← head line: hmethod with 0 args + name
  0                                   ← first vertical arg
  [m] >>                              ← second vertical arg
    body
```

The naming line is the **head line** (the first line).

Outer kind: **`vapplication`**.

### 4.2 Vertical method chain — `head` (or vapp head) + same-indent `.method` continuations

A line whose outer was `head`, `hmethod` (0 args), `bare-formation`, or any kind ending its block in `vertical-completed` state, may be followed by a same-indent line starting with `.method`. The whole chain forms a **`vmethod`**.

```
tmpdir                                ← head line
.tmpfile                              ← continuation 1
.deleted                              ← continuation 2
.open > @                             ← continuation 3, naming line
  "r"                                 ← vapp arg of .open
  f > [f]                             ← vapp arg of .open
```

The naming line is the **last `.method` line** of the chain. If the last `.method` also has vapp args below it, the chain's outer kind becomes **`vapplication` over a `vmethod` head**, and the naming line is still that last `.method` line (which is also the vapp head).

Outer kind: **`vmethod`** (or `vapplication` if vapp args are attached after).

### 4.3 Reversed dispatch — vertical form

See §3.8.3. The target and method args live as deeper-indent children. After the child block ends, the expression's outer kind remains **`bare-reversed`** but its openness transitions to `vertical-completed` (it may be wrapped by a same-indent `.method` per §6.1).

### 4.4 Compact tuple

See §3.9. After its child block, the kind remains **`compact-tuple`** but its openness transitions to `vertical-completed`.

### 4.5 Inline-phi formation

A line whose suffix is `> [params] > name` is an **`inline-phi-formation`**: the LHS of `> [` is the formation's `φ`, and the bracket params are its voids. Whether the line accepts a deeper-indent body depends on the LHS:

- **Bare φ (LHS has no horizontal args)** — the φ is `open`. Deeper-indent lines attach to it as **vertical application arguments**, exactly as they would under a plain `vapplication` head. So `foo > [x] > bar` with a body block is `[x] > bar` whose `φ` is `foo` applied to that block:

  ```
  foo > [x] > bar                     ← φ = foo, param = x, name = bar
    x.plus 42                         ← first vertical arg of foo
  ```

  is identical in XMIR to:

  ```
  [x] > bar
    foo > @
      x.plus 42
  ```

- **φ with horizontal args (LHS is a happlication)** — the φ is already a complete application, so the line is **`horizontal-completed`** and accepts no body (R-6.1.1). So is a φ that is a paren group or the identity object `I` (R-3.16.1) with no method chain behind it.

- The line may freely appear as a vertical arg of an enclosing expression — the rules above apply only to *its own* depth.

The formation binds only `φ`, so its arguments may not introduce a second named attribute: **an only-phi argument may not carry a name suffix** (`> name`, `>>`, `+> name`). The ban follows the argument down through nested applications and resets inside a nested formation argument, where naming resumes as usual (§6.2). This is the one place a vertical-application argument may not be named (contrast C.3).

Legal — a nested formation argument names its own attributes:

```
foo > [] >>
  [y]                                 ← unnamed formation argument
    z > w                             ← attribute of [y], named as usual
```

Illegal — a name suffix on an only-phi argument:

```
foo > [] >>
  bar > x                             ← rejected: only-phi argument cannot be named
```

```
foo > [] >>
  bar
    baz > x                           ← rejected: still in argument position
```

### 4.6 Triple-quoted text block

After the closing `"""`, the line's outer becomes **`text-block`** (single-line semantics, even though body spans many source lines).

---

## 5. The indent stack (cross-line FSM)

The parser maintains a stack of **level records**, one per occupied indent level. The stack is the single source of truth for cross-line rules (§6).

### 5.1 Level record

```
Level {
  indent: int
  kind: OuterKind             // updates as more lines arrive at deeper indents
  openness: { open, vertical-completed, horizontal-completed }
  parent_kind: OuterKind | top-level
  parent_is_atom?: bool       // true if the entry one indent shallower is a formation with /sig suffix
  is_atom?: bool              // true if this entry itself is a formation with /sig suffix
  named?: bool                // true once a name suffix has been seen on the naming line
  start_line: int             // for error messages
  // kind-specific:
  target_consumed?: bool    // for bare-reversed
  compact_tuple_n: int        // for compact-tuple
  child_count: int            // for compact-tuple's count check
  // for cross-sibling validation:
  args_binding_kind: { unknown, unbound, slot-numbers, names } // the one binding kind
                              // R-6.6.2 allows across vertical args of this parent
  args_binding_labels: set<string> // labels those args bound so far (R-6.6.5)
}
```

R-5.1.1. The stack's `indent` values are strictly increasing from bottom to top.
R-5.1.2. The stack always has indent step exactly 2 between adjacent entries.
R-5.1.3. **Atoms.** A formation with `/sig` is structurally a `bare-formation` kind plus the `is_atom?` flag set true. Rules that say `parent_kind = atom` (e.g., R-5.3.4) read `parent_is_atom?` on the new entry, which equals `is_atom?` of the entry below.

### 5.1.1 Global parser state

Beyond the indent stack, the parser maintains a small set of global flags. These are scalars, not per-level, and survive across pops:

```
ParserState {
  first_object_emitted?: bool          // flips true when any non-meta object is parsed; used by R-3.2.2
  pending_blank_count: int             // blank lines seen since the last non-blank line; consumed by R-6.5.3 timing
  trailing_blank_count: int            // blank lines since EOF; checked by R-6.5.6 / R-8.4
  in_text_block?: bool                 // currently inside an open triple-quoted block (§3.11)
  text_block_open_line: int            // for unclosed-text-block error
  pending_comment_block: List<Line>    // top comment lines buffered until the first meta/object flushes them (§6.4)
}
```

### 5.2 Per-line transitions

When a non-blank, non-comment line at indent `N` arrives (after the classifier in §3 emits its LineShape record):

**Step A — Pop deeper levels.**

R-5.2.1. For each stack entry with indent > `N`, pop it. Run its close-time checks (§5.3).
R-5.2.2. When popping an entry at indent `K + 2` (so the new top is at indent `K`): the top's `openness` transitions from `open` to `vertical-completed` (its block has finished, but a same-indent `.method` may still wrap it). If the top is already `horizontal-completed`, leave it unchanged.

**Step B — Same-indent line.** If the top entry now has indent = `N`:

R-5.2.3. **MethodDispatch line dispatch.** If the line's kind is `MethodDispatch` (`.method` continuation):
  - **(a) Extend:** If the top's openness ∈ {`open`, `vertical-completed`} AND the top's kind is **not** in the horizontally-completed set (Appendix A) AND the top's kind is **not** `inline-phi-formation`: extend the top's kind to `vmethod` (or to `vmethod-with-hargs` if the new line carries ≥1 hargs), update `named?` if the line carries a name suffix, leave openness `open` (or transition to `horizontal-completed` if the new kind is `vmethod-with-hargs`).
  - **(b) Reject — horizontally-completed predecessor:** If the top's openness is `horizontal-completed` (equivalently, kind ∈ horizontally-completed set): error `method continuation not allowed after horizontal application, try vertical application instead` (§9.9).
  - **(b′) Reject — only-phi predecessor:** If the top's kind is `inline-phi-formation` (whose bare-φ form is `open` but is not a method-chain host): error `method continuation not allowed after only-phi formation` (§9.9).

R-5.2.4. **Non-MethodDispatch same-indent line.** If the line's kind is **not** MethodDispatch: the top entry is a *completed previous sibling*. Run close-time checks (§5.3) on it, then **replace** it with a new entry built from the new line. The new entry's `parent_kind` is read from the stack entry below.

R-5.2.4a. **PipeApplication same-indent line.** A `PipeApplication` line (§3.14) is a Non-MethodDispatch line and so replaces the top per R-5.2.4, but first the top must satisfy R-3.14.2: its kind must be `bare-formation`, `inline-phi-formation`, `identity-object`, or `pipe-application`, and it must be named. Otherwise error `a pipe must follow a named formation or another pipe` (§9.9). In particular a top whose kind is `vmethod` / `vmethod-with-hargs` (a `.method` was taken off the predecessor) fails this check — R-3.14.4.

**Step C — Deeper line.** If the top entry now has indent < `N`:

R-5.2.5. If the line's kind is `MethodDispatch`: error `method continuation has no expression to attach to`.
R-5.2.5a. If the line's kind is `PipeApplication`: error `a pipe must follow a named formation or another pipe` — a deeper-indent ("descending") pipe has no same-indent predecessor to apply to. A `.method` line at indent `N` requires a previous sibling expression at the same indent; a deeper-than-parent position has no such sibling. **This rule is the authoritative owner of the `.method`-as-deeper-line rejection**, including the bare-reversed-target edge case (a `.method` line as the first deeper child of a bare-reversed parent). R-5.2.9's "must not start with `.`" condition is enforced *via this rule*; R-5.2.9 itself only manages the `target_consumed?` flag.
R-5.2.6. The previous top's openness must be `open`, unless the line is a `<T` alternative (R-3.17.3). If `vertical-completed` or `horizontal-completed`: error `unexpected deeper-indent line — previous expression is closed for children`. For an `identity-object`, report `the identity object takes no arguments` at the offending child's indent, and for a `head` that is a formation in parentheses (R-3.10.10a), report `horizontal formation not allowed as argument` there.
R-5.2.7. `N` must equal `previous_top.indent + 2`. Otherwise: error `indent increased by more than one level`.
R-5.2.7a. **Depth limit.** The stack must hold fewer than 256 entries, so that the pushed entry sits at level 256 at the deepest. Otherwise: error `object nested deeper than 256 levels`, and the block under the offending line is skipped as §7 prescribes. The limit guards the emitted tree, not the stack: the XSL chain behind the parser walks the tree recursively and dies on a few hundred levels with an overflow no caller can report, while the deepest object written in practice sits at level 41.
R-5.2.8. Push a new entry. Its `parent_kind` is the previous top's `kind`.
R-5.2.9. If `parent_kind = bare-reversed` and the previous top's `target_consumed?` is false: this deeper line is the target. (The line-starts-with-`.` rejection has already fired in R-5.2.5 if applicable; this rule only manages the `target_consumed?` flag.) Mark `target_consumed? = true` on the previous top.

**Step D — Top-level line.** If the stack is empty (no entry at indent ≤ `N`):

R-5.2.10. If the line's kind is `MethodDispatch`: error `method continuation has no expression to attach to` (§9.9). A `.method` line requires a previous-sibling expression at the same indent; an empty stack has no such sibling.
R-5.2.11. Otherwise: the line is the program's top-level object. Push a new entry with `parent_kind = top-level`. If the line's kind is `Meta` and a non-meta object has already been emitted: error (R-3.2.2).
R-5.2.11a. If the line's kind is `PipeApplication`: error `a pipe must follow a named formation or another pipe` — an empty stack has no object above to apply to.

### 5.3 Close-time checks

When a level record is popped or replaced:

R-5.3.1. **Naming check.** If `parent_kind = formation` or `parent_kind = top-level`, then `named?` must be true. Otherwise: error "object inside formation must have a name" at `start_line`.
R-5.3.2. **Bare reversed completeness.** If `kind = bare-reversed` and `target_consumed? = false`: error "reversed dispatch missing target."
R-5.3.3. **Compact tuple count.** If `kind = compact-tuple` and `child_count < compact_tuple_n`: error "compact tuple requires at least N children, got `child_count`."
R-5.3.4. **Atom body.** If the popped entry's `parent_is_atom?` is true, the popped entry's kind must be `bare-formation` **AND** its name-suffix form must be a test attribute (`+>` or `->`) (R-6.3.1). Otherwise: error `atom may contain only test attributes`. (`+>` is a name-suffix variant, not a property of the kind itself; this rule checks both fields.) Note: even when this check passes, the `+>` child must additionally satisfy the depth constraint of R-6.3.3 (verified separately by R-5.3.5); a `+>` child of a *nested* atom fails R-5.3.5 because tests are legal only at indent 2 of a top-level object.

R-5.3.4a. **R-5.3.4 and R-5.3.5 are disjoint.** Both rules check the popped entry's suffix and parent, but on disjoint conditions: R-5.3.4 fires *only when* the popped entry is **not** a `+>` test (so it can't have `+>` to feed R-5.3.5); R-5.3.5 fires *only when* the popped entry **is** a `+>` test (so the atom-body check passes vacuously). A single popped entry cannot trigger both rules. Multiple errors per source line are possible only when the line introduces *multiple* level records that each independently fail (e.g., a nested atom *and* a deeply-placed test in the same file), but in that case each error attaches to its own entry's `start_line`.
R-5.3.5. **Test depth.** If the popped entry's name suffix is `+>`, the popped entry's *immediate parent* must itself be a top-level formation (sitting at indent 0). Concretely:
  - the popped entry's `parent_kind` must **not** be `top-level` (otherwise the popped entry is itself at indent 0, which is illegal), AND
  - the popped entry's parent's own `parent_kind` must be `top-level` (otherwise the parent is itself nested, also illegal), AND
  - the parent's own kind must be a formation — `bare-formation` or `inline-phi-formation` (otherwise indent 2 is an argument position of a top-level application, not an attribute position, so the test would be taken as an argument).

  Any of the three failures yields error `test attribute legal only as direct child of top-level object` (R-6.3.3 / §9.9). The first case covers a stray `+>` at indent 0; the second covers `+>` at indent ≥ 4; the third covers `+>` at indent 2 under a top-level object that is an application (`bool > true`, `number > nan`, `string > eol`) rather than a formation.
R-5.3.6. **Inline-phi argument rules.** An `inline-phi-formation` whose φ carries horizontal args is closed for deeper children (caught at child-push time via R-6.1.1). When its φ is bare, deeper children attach as φ's vertical arguments; because the formation binds only φ, such an argument may not be named — at close time an argument entry that carries a name suffix yields error `argument of an only-phi formation cannot carry a name suffix` (§9.9). The ban propagates down through nested applications and resets at a formation boundary (§4.5).

### 5.4 End-of-file (FSM action)

R-5.4.1. At EOF the FSM pops all remaining stack entries, running close-time checks (§5.3) for each. The semantics, error handling, and additional EOF-only validations (unclosed text block, top comment block flush, trailing blank lines, span-checks across siblings) are specified in **§8 — End-of-stream validation**. This subsection exists only to mark the FSM action; §8 is the authoritative validation pass.

---

## 6. Cross-line rules (derived from §5)

These rules state the contract in terms of cross-line behavior. Each rule is mechanically realised by the stack operations in §5; this section gives the language-level reading.

### 6.1 Notation consistency

A horizontally-completed expression cannot be extended. Specifically:

R-6.1.1. An expression whose outer kind is in the horizontally-completed set (defined once in Appendix A — currently `{happlication, reversed-with-hargs, vmethod-with-hargs}`) admits:
- No deeper-indent children, except a `<T` alternative, which is not one of its arguments (R-3.17.3).
- No same-indent `.method` continuation.

R-6.1.2. An expression whose outer kind is one of `head`, `hmethod` (0 hargs), `bare-formation`, `bare-reversed`, `compact-tuple`, `vapplication` (in progress), or `vmethod` (in progress, with 0 hargs on the most recent link) is **open**. The first five are the kinds a line classifies as on its own; `vapplication` and `vmethod` are the *transitional* kinds the FSM (§5.2.3) reaches after extending a `head` / `hmethod` with deeper-indent args or same-indent `.method` continuations. Either way, the openness rule is:
- May receive deeper-indent children (each kind has its own role assignment for those children).
- May not be wrapped by a same-indent `.method` until the child block has closed (transitioning openness from `open` to `vertical-completed`).

R-6.1.3. An expression whose openness is `vertical-completed` — i.e., `vapplication`, `vmethod`, `bare-reversed`, `bare-formation`, or `compact-tuple` whose child block has ended — is:
- May not receive more deeper-indent children (the block is over).
- May be wrapped by a same-indent `.method`, which transitions it back to `vmethod` (still `open`).

A bare `identity-object` starts `vertical-completed`: it has no child block and therefore never receives a direct deeper-indent child. It may be wrapped by a same-indent `.method` under the same rule. A `head` that is a formation in parentheses (R-3.10.10a) starts `vertical-completed` for the same reason, and is the one `head` that R-6.1.2 doesn't cover.

R-6.1.4. An `inline-phi-formation` is governed by its openness rather than a fixed set membership. A φ with horizontal args starts `horizontal-completed` (R-6.1.1), and so does a φ that is a paren group or `I` with no method chain behind it (§4.5). Any other bare φ is `open` and admits deeper-indent children — its φ's vertical arguments (§4.5) — but, unlike the open kinds of R-6.1.2, it may **not** be wrapped by a same-indent `.method` (error `method continuation not allowed after only-phi formation`, §5.2.3(b′)); wrapping the formation would misattribute the method as a second attribute.

Examples:

```
foo                                   ← head, open
  a                                   ← deeper arg: now foo is vapplication-in-progress
  b
.method > result                      ← same-indent .method after block closed: vmethod, naming-line

foo a b                               ← happlication, horizontally-completed
.method > result                      ← rejected: cannot wrap horizontal app

io.stdout                             ← hmethod (0 hargs), open
  string.sprintf                      ← deeper arg, fine

x.put 2                               ← happlication, horizontally-completed
  something                           ← rejected: closed for deeper children
```

### 6.2 Naming inside formations

R-6.2.1. Every expression that is a plain child of a formation **must carry a name suffix** on its naming line.
R-6.2.2. The naming line per outer kind:

| Outer kind | Naming line |
| --- | --- |
| Single-line expression (`head`, `hmethod`, `happlication`, `reversed-with-hargs`, `inline-phi-formation`) | that line |
| `vapplication` | the head line (first) |
| `vmethod` (chain of same-indent `.method` continuations) | the **last** `.method` line |
| `vapplication` whose head is `vmethod` (e.g., `.open > @ / "r" / f`) | the last `.method` line (also the vapp head) |
| `bare-formation` (block follows) | the `[...]` line |
| `bare-reversed` (vertical form) | the `name.` line |
| `compact-tuple` | the head line carrying `*N` |
| `text-block` | the closing-`"""` line |

R-6.2.3. Intermediate lines within a multi-line expression **may** carry their own optional names (binding intermediate sub-expressions); these are independent of the outermost name and are not required.

Examples:

```
[] > foo
  x.y.z > name                        ← single-line: name on its only line

  tmpdir                              ← intermediate, no name (optional)
  .tmpfile > file                     ← intermediate, named (optional)
  .deleted                            ← intermediate, no name
  .open > @                           ← naming line: outer vmethod is named @

  malloc.for > result                 ← vapplication head, naming line
    0
    [m] >>
```

Illegal:

```
[] > foo
  x.y.z                               ← rejected: plain child has no name

  tmpdir                              ← outer vmethod starts here
  .tmpfile
  .open                               ← rejected: vmethod's naming line carries no suffix
```

### 6.3 Atoms and test attributes

R-6.3.1. A formation declared with `/sig` suffix on its name is an **atom**. Besides the `? > name` void declarations every atom carries in its body (R-3.4.10), an atom may contain only test attributes (truthy `+>` or throwing `->`); regular bound or master children are rejected.
R-6.3.2. A non-atom formation may contain any mix of plain children, master children, and test attributes.
R-6.3.3. A test attribute (`+>` truthy or `->` throwing) is legal **only** at indent level 1 (indent 2 spaces) **of a top-level object that is a formation** — i.e., as a direct child of that formation. Test attributes at any other depth are rejected, and so is one at indent 2 of a top-level *application*, where indent 2 is an argument position rather than an attribute position: an object declared as an application (`bool > true`, `number > nan`, `string > eol`, and likewise `false.eo`, `pi.eo`, `pinf.eo`, `ninf.eo`, `e.eo`) can carry no tests at all, which is why `unit-test-missing` excuses it via `not(/object/o/@base)`.
R-6.3.4. Atoms may appear at any nesting depth, with two restrictions:
  - **(a)** A nested atom (one not at indent 0) cannot hold tests (R-6.3.3 — `+>` legal only at indent 2 of top-level) and cannot hold regular children (R-6.3.1 — atoms accept only test children). Therefore a nested atom's body holds nothing but its `? > name` void declarations (R-3.4.10), which every atom declares vertically.
  - **(b)** A nested atom is legal only when the containing formation is **not itself an atom**. Atoms inside atoms are rejected: an atom's body may contain only `+>` test attributes (R-6.3.1), and a master child (formation/atom) of an atom is therefore inadmissible regardless of body shape.
R-6.3.5. A test attribute name (truthy `+>` or throwing `->`) must be a `NAME` token. `+> @` / `-> @` (PHI as test name) is rejected even though the underlying grammar's `tname : tarrow (PHI | NAME)` accepts it. Tests are named identifiers; `@` has no meaning as a test name.
R-6.3.6. **Test-attribute shorthand.** A line whose first non-space characters are `++>` (truthy) or `-->` (throwing) is sugar for a bare parameterless formation with a test suffix: `++> name` ≡ `[] +> name`, `--> name` ≡ `[] -> name`. The two forms are equivalent in every respect after classification — same XMIR emission (§9.4), same depth constraint (R-6.3.3), same name rules (R-6.3.5). There is no ambiguity with meta directives: metas are legal only before the first object (R-3.2.2), start with `+`, and their names never begin with `+>`; a `-`-headed line is never a meta. The same `++>` / `-->` markers are also accepted in the **inline-phi suffix position** (`lhs ++> name` ≡ `lhs > [] +> name`, `lhs --> name` ≡ `lhs > [] -> name`, R-3.10.8), where a space precedes them; there they bind the LHS to the test attribute's sole `φ` decoratee. The throwing shorthand and its expanded `[] -> name` form select `Assertions.assertThrows` at transpile time purely from the `n🌵` marker (§9.4); the truthy forms select `Assertions.assertTrue`.

Examples:

```
[] > foo                              ← top-level formation
  bar > attr1                         ← plain child (regular)
  [] > inner-formation                ← master child (regular)
  [] +> test-foo                      ← test attribute, legal at indent 2

[] > foo /number                      ← top-level atom
  ? > x                               ← its voids, vertical-only (R-3.4.10)

  [] +> test-foo                      ← only test attributes allowed inside

[] > foo
  [] > bar
    [] > baz /number                  ← nested atom at indent 4; legal but body must be empty
```

Illegal:

```
[] > foo /number
  bar > attr                          ← rejected: atom can't have regular children

[] > foo
  [] > inner
    [] +> test-inner                  ← rejected: tests must be at indent 2 of top-level
```

### 6.4 Comment attachment

R-6.4.1. The top comment block documents the whole program. It is flushed into `/object/comments` by the first meta or object (§9.5) and, in a comment-only file, at end-of-stream.
R-6.4.2. A comment that is indented, follows a meta, follows an object, or opens a second block is rejected: "comment is allowed only on top of the file, before metas."

```
# Documents the whole program.

+package foo

[] > foo                                  ← the top block above documents the program
  [] > bar
  # rejected — comments are allowed only on top of the file
  [] > baz
```

### 6.5 Blank-line policy

R-6.5.1. Inside the top comment block: blank lines forbidden.
R-6.5.2. After the top comment block: exactly one blank line separates it from the first meta or object. A block immediately followed by a meta or object, with no blank in between, is rejected: "a blank line must separate the top comment block from the rest of the file".
R-6.5.3. Before a master object (formation, atom, inline-phi formation): zero or one blank line. Before a `+>` test attribute: exactly one blank line; a test attribute sitting directly under the previous non-blank line is rejected: error "missing blank line before a `+>` test attribute (R-6.5.3); exactly one blank line must precede every test attribute".

*Note on validation timing and indent attribution.* A blank line carries no indent or kind of its own. The legality of a blank line is determined by the *next* non-blank line: when that line is classified, the parser checks whether it is a master. If yes, the preceding blank is legal; if no (the next line is a plain child or a non-master continuation), the blank is reported as `blank line not allowed between non-master siblings` (§9.9), with the position of the offending blank line. The blank logically attaches to the indent of the *next non-blank line*, not to whatever was popped during Step A (§5.2.1) when that next line arrives — Step A pops change the stack but not the blank's identity. `pending_blank_count` (§5.1.1) is read at the point the next non-blank line classifies.
R-6.5.4. Between two plain siblings: blank lines forbidden.
R-6.5.5. After the meta header: exactly one blank line separates metas from whatever follows.
R-6.5.6. At end-of-file: zero or one trailing blank line; more than one is an error.
R-6.5.7. Inside the meta header: blank lines forbidden. The metas of a file form a single contiguous block; a blank line between two of them is rejected: error "blank line between meta directives is forbidden (R-6.5.7); the meta header is a single contiguous block".

Examples:

```
# Top-of-file comment.
                                          ← exactly one blank after the comment block
+architect yegor256@gmail.com
+version 0.0.0
                                          ← exactly one blank after metas
[] > foo
  a > attr1
  b > attr2                               ← no blank between bounds
                                          ← blank legal before next master
  [] > inner
    body > x
```

Illegal:

```
[] > foo
  a > attr1
                                          ← rejected: blank between plain siblings
  b > attr2
```

### 6.6 Bindings

R-6.6.1. A binding `:name` (or `:N`) names the attribute slot the argument attaches to. Without a binding, args attach by positional index.
R-6.6.2. **One binding kind per group.** Within a same-indent group of application arguments, the arguments are all unbound (`foo 1 2`), all bound by slot number (`foo 1:0 2:1`), or all bound by name (`foo 1:a 2:b`). A group that mixes bound and unbound arguments is rejected as not all-or-nothing, and a group that mixes slot numbers and names is rejected as well. Every binding label is one of the two bound kinds, since §3.12 rejects any other label and R-3.12.2a rejects `:^`. A vertical argument whose chain goes on in same-indent `.method` lines takes its binding from the last link (R-6.6.4).
R-6.6.3. **Target exclusion.** The first object of a reversed dispatch is the dispatch target, not an argument, and cannot carry a binding. The remaining args of the dispatch form a normal application-arg group governed by R-6.6.2 and R-6.6.5.
R-6.6.4. Inline binding on a method dispatch is legal only when that method is the **last** in its chain.
R-6.6.5. **No label twice.** Within a same-indent group of application arguments, each binding label appears at most once, whether it is a name (`foo 1:a 2:a`) or a slot number (`foo 1:0 2:1 3:0`). The error points at the second occurrence.
R-6.6.6. **Star tuple elements have no bindings.** An element of a `*` tuple cannot carry `:name` or `:N`; its position is determined by its order. `stars-to-tuples` reports `star tuple elements cannot carry argument bindings` at the element's source line. A binding on the tuple itself when passed as an argument, or on an argument of an application inside an element, remains legal.
R-6.6.7. **The alternative is no argument.** A `<T` line under an application (§3.17) is not part of its argument group: it carries no binding and does not count towards R-6.6.2 or R-6.6.5 (R-3.17.6).

Examples:

```
if. true x y                              ← legal: all unbound
if. true x:a y:b                          ← legal: target unbound, args all bound
foo a:1 b:2                               ← legal: all bound by slot number
foo a:x b:y                               ← legal: all bound by name
foo a b                                   ← legal: all unbound
```

Illegal:

```
foo a:1 b                                 ← rejected: mixed binding
if. true:a x y                            ← rejected: target carries binding
if. true x:a y                            ← rejected: args mixed
foo a:0 b:y                               ← rejected: slot number beside a name
foo a:x b:x                               ← rejected: label x bound twice
foo a:0 b:1 c:0                           ← rejected: slot 0 bound twice
```

---

## 7. Error recovery

R-7.1. A parsing error throws at the cursor's failing position; the loop catches it and appends to `/object/errors/error` (§9.6).
R-7.2. The XMIR cursor is rolled back to a savepoint taken at the start of each line, so any dangling open elements from the half-parsed line are balanced.
R-7.3. **Stack recovery semantics.** Transitions that **completed** before the error stand — including any close-time checks already executed. Only the failing line's *half-built* additions are discarded: the line's XMIR (rolled back to the savepoint) and any partially-pushed level record. The stack as committed by prior lines is unchanged.

R-7.3.1. **Step A pops are not rolled back.** If Step A (§5.2 — popping deeper levels and running their close-time checks) ran successfully at the start of the failing line, those pops stay popped. Step A only acts on indent transitions, which are determined by the line's leading whitespace alone; that determination cannot fail. Any close-time check errors raised during Step A become separate `<error>` entries; the failing line's own error is independent.

R-7.3.2. The half-built additions discarded by R-7.3 are specifically: any extension to the top entry (R-5.2.3), any sibling replacement (R-5.2.4), any new push (R-5.2.7, R-5.2.11), and any updates to global parser state (§5.1.1).
R-7.4. The next non-blank line is processed against the post-recovery stack as if the failing line had not existed. Step A (§5.2) runs normally on it.
R-7.5. The parser continues processing subsequent lines.

**Example.** Source:

```
[] > foo
  bar > a
  ???                                ← rejected: unrecognised line shape
  baz > b
```

When line 3 fails, line 2's transitions (push, close `bar > a`'s slot, etc.) have already committed. Only line 3's partial work is discarded. Line 4 `baz > b` is then processed as a normal new sibling of `foo` — no cascade error, no double-reporting of `bar > a`.

---

## 8. End-of-stream validation

After the main loop completes:

R-8.1. Pop all stack entries and run close-time checks (§5.3). **If any close-time check fails**, emit an `<error>` element per R-9.6 and continue popping the remaining entries — one failure does not abort the EOF sweep. This is where `reversed dispatch missing target` (R-5.3.2), `object inside formation must have a name` (R-5.3.1), `atom may contain only test attributes` (R-5.3.4), and `compact tuple requires at least N children` (R-5.3.3) typically surface for the outermost open expressions.
R-8.2. Report any unclosed text block.
R-8.3. Flush a top comment block still pending in a comment-only file into `/object/comments` (§9.5).
R-8.4. Report excessive trailing blank lines (>1).
R-8.5. Run the argument-group binding checks (R-6.6.2, R-6.6.5) that span the popped entries.
R-8.6. After all popping and end-of-stream checks complete, the parser emits the closing tags for the `<object>` document. Errors emitted during EOF do not prevent emission of valid XMIR for the rest of the file.

---

## 9. XMIR emission

This section pins the concrete output decisions a parser must make so two conforming implementations produce the same XMIR for the same source.

### 9.0 Emission conventions

R-9.0.1. **There is no separate wrapper element.** `<o>` is the only element kind used for objects (plus auxiliary `<comment>`, `<comments>`, `<error>`, `<errors>` containers per §9.5–9.6 and `<part>` per §3.2). An expression's outermost `<o>` *is* the expression's container — its arguments and sub-expressions appear as direct children of that same `<o>`, not under a wrapper. (Two synthesised `<o>`s are injected as body children, not as wrappers around an expression: the `<o name='λ' atom='<sig>'/>` marker for atoms (§9.4) and the `<o base='Φ.tuple' star=''>` wrapper for compact tuples (§9.4 / R-3.9.2). Neither contradicts this rule.)

R-9.0.2. **Head-with-args constructs** (`happlication`, `vapplication`, `bare-reversed`, `reversed-with-hargs`, `compact-tuple`) emit a single `<o>` whose `@base` is the head's reference (or, when the head is itself a method-dispatch chain, the `<o>` of the *last link* of that chain — see R-9.0.3 below). Arguments appear as direct children of that `<o>` in source order. The head is NOT an additional sibling under some outer wrapper — it IS the outer `<o>` (modulo the chain-head case).

R-9.0.3. **Method-dispatch chains** (`hmethod` and `vmethod`/`vmethod-with-hargs`) are emitted **flat**: each chain link is a *separate* `<o>` carrying `@method=""` (empty value) and `@base='.<methodname>'`. The target of the chain emits as a preceding sibling under the same parent; the method links follow as siblings, in source order. The chain's outermost user-given name attaches to the **last** link's `<o>`. For **vmethod** chains specifically, R-6.2.3 also allows optional intermediate names: when an intermediate `.method` line carries its own `> name` suffix, that name attaches to the corresponding link's `<o>`. For **hmethod** (single-line) chains, intermediate names are not syntactically available — only the trailing link of the line can carry the line's name suffix. The flat-siblings form is the parser's output; the downstream XSL pass `wrap-method-calls.xsl` folds these flat siblings into a nested form for canonical XMIR. *That folding is outside the parser's contract* — this spec describes only the parser's flat output. R-9.4.1 reiterates that `@method` is the intermediate marker carrying this contract.

R-9.0.3.1. **Chained head with horizontal args.** When an `happlication` (or `vapplication`, etc.) has a method-dispatch chain as its head (e.g., `foo.bar 42 "x"`), the head's chain links expand per R-9.0.3 as flat siblings. The horizontal args of the happlication become **children of the chain's last link `<o>`**, in source order — *not* further flat siblings. This matches the `vmethod-with-hargs` emission shape (R-9.4.2), so the same logical construct (chain + hargs) has one canonical pre-fold form regardless of whether the chain is horizontal or vertical. The user-given name of the whole happlication attaches to the chain's last link `<o>`.

R-9.0.3.2. **Top-level hmethod expression.** A top-level `hmethod` expression (e.g., `foo.bar > x` as the entire program — `foo` is the target, `.bar` is the method link) emits multiple top-level sibling `<o>`s under the program root, one per chain segment, per R-9.0.3. The source-level "one expression" maps to multiple flat XMIR elements until `wrap-method-calls.xsl` folds them. (A line *starting* with `.method` at top level is forbidden by R-5.2.10; this rule covers only chains whose lead segment is an identifier.)

**Naming-check note for top-level chains.** R-5.3.1 requires top-level objects (parent_kind = top-level) to be named. The naming check operates on the **level record** (one per source line, §5.1), not on every emitted `<o>`. A top-level hmethod line has *one* level record with `named?=true` if the line carries `> name` (or `>>`). The fact that emission produces multiple flat sibling `<o>`s — only the last of which carries the `@name` attribute — does not multiply the naming requirement. R-5.3.1 is satisfied by the single level record's `named?` flag.

Example (`bar > x` containing `baz.m > y`):

```xml
<o name="x" base="bar" line="2" pos="2">
  <o base="baz" line="3" pos="4"/>                     <- target, flat sibling
  <o name="y" base=".m" method="" line="3" pos="7"/>   <- method link, flat sibling, carries the name
</o>
```

The two `<o>`s under `bar > x` are the parser's intermediate emission for the single hmethod argument `baz.m`. After `wrap-method-calls.xsl`, the same source becomes `<o name="x" base="bar"><o name="y" base=".m"><o base="baz"/></o></o>` — but that is post-parse XMIR, not what the spec demands the parser emit.

### 9.1 Position model

R-9.1.1. **Line numbers are 1-indexed.** The first source line is `line=1`.
R-9.1.2. **Column positions (`pos`) are 0-indexed.** The leftmost character of a line is `pos=0`. The `pos` attribute records the column where the first character of the object's source text begins.
R-9.1.3. For a `.method` line continuation, the position recorded is the column of the leading `.` (not the method name that follows).
R-9.1.4. For a multi-line expression, the position recorded on the top-level `<o>` is from the **head line** (the line where the expression starts), not the naming line if those differ.

Example:

```
[] > foo                       (line 1)
  bar > x                      (line 2, indent 2)
    baz.m > y                  (line 3, indent 4)
```

Emits:

```xml
<o name="foo" line="1" pos="0">
  <o name="x" base="bar" line="2" pos="2">
    <o base="baz" line="3" pos="4"/>
    <o name="y" base=".m" method="" line="3" pos="7"/>
  </o>
</o>
```

(`pos=7` for `.m` is the column of the dot: indent 4 + 3-char `baz` = column 7.)

### 9.1.5 Graph locator (`@loc`)

R-9.1.5. Every `<o>` in canonical parser output carries a `@loc` **graph locator** — the object's address in the global object graph, anchored at the program root `Φ`. Unlike `@line`/`@pos`, which move whenever the source is reformatted, the locator is stable across edits that preserve graph shape, so external tooling (type-inference sidecars, coverage, IDE indexes) can key on it by identity (#5742). It is produced by the `set-locators` canonical pass, the final step of the parse pipeline, which walks each object up to the root. It runs after `hide-voids` (R-9.2.5), so a hidden void and a named binding carry the `v🌵` name in their locators (`Φ.foo.v🌵x`), the same as the φ path to them.

R-9.1.6. The locator is `Φ`, then the `+package` tail if present, then one dot-separated segment per graph level, chosen as: a named attribute contributes its `@name`, which for a hidden void is its `v🌵` name (R-9.2.5); the `@` decoratee contributes `φ`; the dispatch target of a reversed dispatch (enclosing `@base` starting with `.`, and no preceding sibling) contributes `ρ`; any other anonymous child contributes `αN`, where `N` is its argument index among its siblings. The grammar is the `locator` simple type of `XMIR.xsd` (`Φ(\.(ρ|φ|α[0-9]+|[a-z]\S*))*`). Name uniqueness within a scope guarantees locator uniqueness; only the positional `αN` segments shift under structural edits.

Example: for `[] > foo` with body `42 > @`, `foo` emits `@loc="Φ.foo"`, its `@` decoratee `@loc="Φ.foo.φ"`, and the number's argument `@loc="Φ.foo.φ.α0"`.

### 9.2 Auto-name format

R-9.2.1. For an object whose name suffix is `>>`, the emitted `@name` is computed as:

```
auto_name(line, indent)  =  "a" + U+1F335 + line + "-" + indent
```

where U+1F335 is the cactus emoji 🌵. The cactus is the prefix marker; the hyphen `-` separates `line` from `indent` to prevent identity collisions (e.g., distinguishing `(line=1, indent=25)` from `(line=12, indent=5)`).

R-9.2.2. The cactus 🌵 is reserved — it is excluded from the `NAME` token (§2.3), so auto-names cannot collide with user-defined names. (The hyphen `-` is permitted inside `NAME` tokens; it does not need exclusion because the cactus prefix already disambiguates auto-names from user names.)

Example: a `>>` suffix on a line indented 5 columns at `line=12` emits `@name="a🌵12-5"`.

R-9.2.3. **File-local handles (R-3.10.12).** A `>> name` suffix emits the object with its cactus `@name` **and** a `@local="name"` marker; references stay as plain `<o base='name'>`. The first-pass `resolve-local-names` reshape (right after `wrap-applications`, before `build-fqns`) collects the per-file `@local → @name` table and rewrites every `@base` equal to a handle into the matching cactus `@name`; a handle declared twice is reported there as a `resolve-local-names` check error. A reference may also name the scope of the handle instead of leaving it to that search: `$.name` binds to the handle of the innermost formation, `^.name` (one more `^` per level) to a formation further out, and `bar.name` to the enclosing formation called `bar`, which is how a helper reaches its own handle through the object that declares it. The `@local` marker is **kept** on the declaring object so that the readable handle can be recovered from the otherwise-synthetic cactus name — in particular by the printer, which prints an object that survives to the output, such as a recursive helper or a pipe, back under its handle rather than a `vL_P` placeholder (#5563). Downstream compilation passes reference the reserved cactus name and ignore the marker. A parent written `^name` (R-3.4.13) puts the same marker on its `ρ` void, which keeps the name `ρ`: the rewrite turns `name` into `ρ`, behind the `ρ` hops that reach the declaring formation from a nested one, and the printer turns the hop that leaves the declaring formation back into `name`.

R-9.2.4. **Scope resolution adds no hops.** The `build-fqns` reshape that follows resolves a bare `<o base='name'>` against the formation it sits in: a name that formation owns becomes `ξ.name`, a name the file's own package owns becomes `Φ.<package>.name`, and a name nothing in scope owns is left for `add-default-package` to home into `Φ`. A name owned by an *enclosing* formation is none of those — it is reported (`The "name" object is declared in an enclosing scope, write it as "^.name"`), because the `^.` hops that reach it are the author's to write. The one name this does not apply to is a cactus one, which no author writes: it is what a `>>` handle resolves to (R-9.2.3), and the handle is spelled bare wherever the file reads it, so the hops that reach it are still inserted here.

R-9.2.5. **Hidden voids (`v🌵`).** A void can be filled by name from outside its formation but never read from outside (#9788). The `hide-voids` canonical pass, which runs right before `set-locators` (R-9.1.5), puts the `v🌵` prefix in front of three kinds of names, so the locators are built from the hidden names:

| What | Before | After |
| --- | --- | --- |
| A void of a formation | `<o name='x' base='∅'/>` | `<o name='v🌵x' base='∅'/>` |
| An own read of that void | `@base='ξ.x'`, `'ξ.ρ.x'`, `'ξ.ρ.ρ.x.plus'`, or `'.x'` on a target made of `ξ` and `.ρ` hops | `@base='ξ.v🌵x'`, `'ξ.ρ.v🌵x'`, `'ξ.ρ.ρ.v🌵x.plus'`, or `'.v🌵x'` |
| A named binding | `@as='x'` | `@as='v🌵x'` |

An own read is a path that starts at `ξ` and goes only through `ρ` hops, so `x`, `$.x`, `^.x` and `^.^.x` are all own reads, and so is `me.x` under a parent written `^me` (R-3.4.13), since `resolve-local-names` has already turned `me` into a `ρ` hop (R-9.2.3). Each `ρ` hop climbs to the nearest enclosing formation, and the path's first name is renamed only when it is a void of the formation the path lands in; a path that climbs above the top of the file is left alone. Only that first name is renamed: in `ξ.v🌵x.plus` the `plus` is read from the value of `x`. A named binding only ever fills a void, so its label is renamed without looking up the void it fills, while a positional `αN` label stays as it is.

An outside read (`bar.x`, `y.x`, `(foo 5).x`) is not renamed. It finds no attribute `x` and fails at run time the way a typo does, and since the cactus is excluded from `NAME` (R-9.2.2), no source can spell `bar.v🌵x` either. Two names are never renamed: the `φ` void (`[@] > number`), because reads go through it on purpose, and the `ρ` parent (R-3.4.11), which a dispatch looks up by name. The prefix goes in front of the name because passes spot compiler-made names by their first two characters (`a🌵`, `p🌵`, `n🌵`), and a void `p` marked at its end would pass for a test.

What the pass writes is final: nothing renames a name after the parser, so every name stays the last segment of its locator. A void can be read only in the file that declares it. A member of a package, like `range/naturals.eo` of `range`, is a file of its own, so it reads its object from outside, through getters: `range` declares the voids `origin` and `limit` and gives them out as `start` and `end`, and `naturals` reads them as `span.start` and `span.end`. When a member reads through its parent, the read climbs above the top of the member's file, so the pass leaves it as written. The build later puts the members inside their object (the `merge` step) and renames nothing there, so a member that reads a void `x` of its object finds no attribute `x` and fails at run time, like any read from outside. The printer takes the prefix off again before anything else (R-9.2.6).

R-9.2.6. **Printing hidden voids.** The printer's `show-voids` pass strips `v🌵` from void names, from own reads and from named bindings, so a parsed program prints back the way it was written. A formation that holds a filled hidden void, like the simplified `⟦ v🌵x ↦ 5, value ↦ ξ.v🌵x ⟧`, prints as a formation with the void `x` and the named fill `5:x`. Any other read of a `v🌵` name reads a void from outside, which EO cannot express, so the printer stops with an error that names the reference and its locator.

### 9.3 Source-token to XMIR-character mapping

| Source token | XMIR character | Used as |
| --- | --- | --- |
| `@` (PHI) | `φ` | `@name='φ'` for the @-attribute |
| `^` (RHO) | `ρ` | `@base='ρ'` for parent reference; `@name='ρ'` for the parent void (R-3.4.11), with `@local='name'` when written `^name` (R-3.4.13); `:^` argument bindings are forbidden (R-3.12.2a) |
| `Q` (ROOT) | `Φ` | `@base='Φ...'` for root-rooted FQNs |
| `$` (XI) | `ξ` | `@base='ξ'` for self reference |
| `T` (TERM) | `⊥` | `@base='⊥'` for the terminator term |
| `I` (IDENTITY) | — | base-less `<o>` with a single void `<o name='x' base='∅'/>` and the decoratee `<o name='φ' base='x'/>` — the identity object (§3.16) |
| `Q` root of every name in a type (R-3.4.8) | `Φ` | `@atom`, `@type`, `@args`: `/Q.a(Q.b)` emits `Φ.a(Φ.b)` |
| generic type variable `A`–`F` | (verbatim) | `@atom`, `@type`, `@args` member — never `Φ`-promoted or alias-expanded (§3.10.11) |

R-9.3.1. **Name suffix.** The table above also governs the `> name` suffix (§3.10): the name reaches `@name` verbatim, with `@` as the single exception — it reaches it as `φ`. So `42 > @` binds the decoratee of the formation it sits in, not an attribute spelled `@`. The `^` parent has no suffix form at all, since only a void may declare it (R-3.4.11), and the `>>` cactus auto-name (§9.2), the `v🌵` prefix of a hidden void (R-9.2.5) and the `p🌵` and `n🌵` test prefixes (§9.4) are generated rather than mapped.

### 9.4 Per-construct attribute emission

| Source construct | XMIR effect |
| --- | --- |
| Void parameter `[a b c]` | Each param emits `<o name='<param>' base='∅'/>` as a void child; the canonical `hide-voids` pass renames it to `v🌵<param>` (R-9.2.5) |
| Const-marker `> name!` | `@const` attribute (empty value: `@const=""`) |
| Truthy test attribute `[] +> name` | `@name='p🌵<name>'` (the `p🌵` prefix marks it as a truthy test; transpiles to `Assertions.assertTrue`) |
| Throwing test attribute `[] -> name` | `@name='n🌵<name>'` (the `n🌵` prefix marks it as a throwing test; transpiles to `Assertions.assertThrows`) |
| Atom signature `> name /sig` | A wrapper `<o>` carries the user-given `@name='<name>'`. Children, in order: (1) the atom's voids, in source order — always vertical ones, per R-3.4.10; (2) the marker `<o name='λ' atom='<sig>'/>` immediately after the voids; (3) any test attributes (`+>`) that follow. `<sig>` is the whole type tree as one string (R-3.4.8): every `Q.` root promoted to `Φ.`, every type variable A–F verbatim. Example: `[] > foo /bar` with body lines `? > a` and `? > b` emits `<o name='foo'><o name='a' base='∅'/><o name='b' base='∅'/><o name='λ' atom='bar'/>...</o>` |
| Void own-type `? > name /type` | `@type='<type>'` on the void's `<o>`: the whole type tree as one string, every `Q.` root promoted to `Φ.` and every variable A–F verbatim, with any trailing `?` kept (R-3.4.8) |
| Void callback types `? > name /{type …}` | `@args='<type> …'` on the void's `<o>`: space-separated members, each a whole type tree written as in `@type`; no `?` (R-3.4.8) |
| Compact tuple `*N` | A synthetic wrapper `<o base='Φ.tuple' star=''>` is emitted as the *last* child of the head, containing the tupled portion of the children. The first `N` children stay as direct positional args; the remaining children go inside this wrapper. The `@star` attribute lives on the wrapper, never on the head. See R-3.9.2 for the partition. |
| Inline binding `:label` | `@as='label'` on the argument `<o>`; the canonical `hide-voids` pass renames it to `v🌵label` (R-9.2.5) |
| Inline binding `:N` | `@as='αN'` |
| `.method` line | `@method` attribute (empty); `@base` is prefixed with `.`; `@pos` records the dot column (R-9.1.3) |
| `?.` fragile dispatch (R-3.5.3a) | `@fragile` attribute (empty) added to the dispatch link's `<o>`, alongside its usual emission: a method link keeps `@method=''` and gains `@fragile=''`; a reversed dispatch carries `@fragile=''` without `@method`. `@base` is unchanged (still `.<name>`, not `?.<name>`), so passes matching `starts-with(@base, '.')` are unaffected. `@pos` records the dot column, not the `?` (R-9.1.3, #5359). |
| `<T` alternative (§3.17) | `@alternative` attribute (empty) on the alternative's `<o>`, a child of the expression it recovers; the `wrap-recoveries` reshape turns that expression into `<o base='Φ.recovered'>` over the expression and the alternative, and drops the marker (R-3.17.8) |
| Unbound positional arg | `@as` is **not** emitted at parse time. It is added by a later post-parse pass |

R-9.4.1. `@method` and `@as='αN'` are intermediate attributes; they may be transformed or removed by downstream XSL passes (`wrap-method-calls.xsl` and equivalents). The parser emits them; what happens after is out of scope.

### 9.4.2 Per-outer-kind child emission order

For each outer kind, this table fixes the order of `<o>` children inside its emitted element. Two implementations must produce identical sibling ordering.

| Outer kind | Children in this order |
| --- | --- |
| `head` | none (single self-contained `<o>` carrying `@base`). |
| `hmethod` (single line, 0 hargs) | Emits a **sequence of sibling `<o>`s** under the enclosing parent: (1) the target of the chain as the first sibling; (2) one `<o base='.<methodname>' method=''>` per `.method` segment, in source order. Because the whole chain lives on **one source line**, only the last `.method` segment can carry a name suffix (the line's `> name`); intermediate segments on the same line have no syntactic place for their own name. (The intermediate-names provision of R-6.2.3 applies only to `vmethod` chains, where each `.method` is on its own line.) See R-9.0.3 for the convention. |
| `happlication`, `vapplication` | The outer `<o>` carries `@base = head reference` (or, for chained heads, the last link's `<o>` is the outer one — R-9.0.3.1). Arguments emit as direct children of that `<o>` in source order. |
| `bare-formation` | (1) void params from the `[...]` head, in source order; (2) all body children — plain, master, and `+>` / `->` test attributes — in source order as they appear in the body. The parser does **not** reorder children by category; the category distinction in §1.3 is about role and naming requirements, not emission order. |
| `inline-phi-formation` | (1) void params from `> [params]` in source order; (2) the LHS expression as a single child with `@name='φ'`. When the LHS has no horizontal args this `φ` `<o>` stays open, and deeper-indent lines emit inside it as its vertical arguments (`@as='αN'`, per `vapplication`); at close time the φ `<o>` and the formation `<o>` are both closed. When the LHS has horizontal args the φ is closed at emit time and the line accepts no children (R-6.1.1). The formation's other attribute slots stay empty — its only bound attribute is `φ` — so an argument may not carry a name suffix (R-5.3.6). |
| Atom (formation + `/sig`) | (1) void params in source order; (2) `<o name='λ' atom='<sig>'/>` marker; (3) test attributes (`+>` / `->`) in source order |
| `bare-reversed` (vertical) | (1) the target's `<o>` first; (2) each method-arg `<o>` in source order |
| `reversed-with-hargs` | same as `bare-reversed` — target first, args in source order |
| `vmethod`, `vmethod-with-hargs` | Same shape as `hmethod` (R-9.0.3): the chain emits as **flat siblings** under the enclosing parent — the target first, then one `<o base='.<methodname>' method=''>` per `.method` continuation line in source order. The chain's outermost user-given name attaches to the last link. For `vmethod-with-hargs`, any horizontal args on the final `.method` line appear as children of that final link's `<o>`, in source order. Intermediate optional names (R-6.2.3) attach to their respective link `<o>`s. (Downstream `wrap-method-calls.xsl` folds the flat siblings into nested form — outside the parser's contract.) |
| `compact-tuple` | The outer `<o>` carries `@base = head reference`. Children, in order: (1) the first `N` partitioned children as direct positional args in source order; (2) a synthesised `<o base='Φ.tuple' star=''>` as the **last** child, containing the remaining children in source order (R-3.9.2). |
| `*` (STAR) as head of any kind (`head`, `happlication`, `vapplication`) | When `*` is the head token, the outer `<o>` carries `@base='Φ.tuple'` and `@star=''` regardless of which outer kind the line forms (head alone, happlication with hargs, vapplication with deeper-indent args). The arguments — whether horizontal (`* x y z`) or vertical (the line `*` followed by deeper children) — become direct children of that `<o>` in source order. This emission shape **overrides** the default head emission for `*`-headed lines; the kind classification (head / happlication / vapplication) governs cross-line behaviour but not the head's `@base`. |
| `text-block` | none (the literal text is the `<o>`'s value) |

R-9.4.2. The "source order" of vertical children is the order their head lines appear in the source. Comments interleaved between siblings do not affect arg ordering.

### 9.5 Comment emission

R-9.5.1. The top comment block emits one `<comment>` element inside `/object/comments`, documenting the program. At most one block exists per program.
R-9.5.2. The comment's body is the concatenation of the comment lines with the leading `#` removed from each. Per the `COMMENTARY` token rule (§2.3), a comment line ends on a non-whitespace character — trailing whitespace is already excluded at the token level. The body text is preserved verbatim after the `#`; leading whitespace immediately after the `#` is implementation-defined (typical: strip exactly one space if present).
R-9.5.3. The `<comment>` carries a `line` attribute pointing at the comment block's own last line, matching the line reported when the same block is flushed at end of file with no meta or object following it.

### 9.6 Errors

R-9.6.1. A parse error emits one `<error>` element inside `/object/errors`. The element carries `@line`, `@pos`, `@severity` attributes and a text body with the canonical message (§9.9).
R-9.6.2. **`@severity` values.** The parser emits exactly one value: `error` (the parser cannot accept the construct; recovery applies per §7). Every rule violation in this spec carries `@severity='error'`. The `<error>` element schema permits additional values (`warning`, `info`) for use by downstream layers (lints, type-checking, semantic passes), but those are out of the parser's scope — the parser produces only `error`. Implementations parsing this spec need not generate `warning`/`info`; readers of XMIR from any source should accept those values without surprise.
R-9.6.3. Recovery proceeds per §7.

### 9.7 String and text literals

R-9.7.1. The `STRING` token is delimited by `"` and may contain:
- Any character except an unescaped `"`, backslash, carriage return, or newline.
- The escape sequences in §9.7.3.

R-9.7.2. The `TEXT` token is delimited by `"""` markers (the opening `"""` must be at the end of a line; the closing `"""` must be on its own line at the opening indent). Body characters: any character except an unescaped backslash, plus the escape sequences in §9.7.3.

R-9.7.3. **Escape sequence table.** Recognised in both `STRING` and `TEXT`:

| Sequence | Meaning |
| --- | --- |
| `\b` | U+0008 (backspace) |
| `\t` | U+0009 (tab) |
| `\n` | U+000A (newline) |
| `\f` | U+000C (form feed) |
| `\r` | U+000D (carriage return) |
| `\"` | `"` |
| `\'` | `'` |
| `\\` | `\` |
| `\NNN` | Octal byte. `N` ∈ `[0-7]`, length 1–3 digits, value ≤ 0o377 (= 255 decimal). Pattern: `\\` followed by an optional `[0-3]`, an optional `[0-7]`, and a required `[0-7]` |
| `\uXXXX` | Unicode codepoint, 4 hex digits, each one of `0`-`9`, `a`-`f`, `A`-`F` and nothing else: a character another alphabet counts as a digit, such as the fullwidth `Ｆ`, makes the escape `unicode escape \u… is not exactly four hexadecimal digits`. Exactly one `u` opens the escape: a second one, as in `\uu0041`, is not a legacy form but the same error, since `u` is not a hexadecimal digit. |

R-9.7.4. **Escape decoding happens at parse time.** Every recognised escape — single-character, octal, and unicode — is decoded into its target codepoint(s) by the parser before the string body is fed into the `<o base='Φ.bytes'>` UTF-8 carrier (R-9.4 data carrier emission). The XMIR text body therefore contains decoded characters, never the source-level escape sequence; this applies equally to `STRING` and `TEXT` tokens (R-9.7.1 / R-9.7.2). Downstream consumers see the canonical UTF-8 bytes, not the literal `\uXXXX` / `\NNN` form.

Any other backslash sequence is a lexical error.

### 9.8 Numeric literals

R-9.8.1. `INT`: optional sign (`+` or `-`), then either `0` alone (the literal zero) or a digit in `[1-9]` followed by any number of digits in `[0-9]`. **Any leading zero on a multi-digit literal is forbidden** — `07`, `007`, `+07`, and `-07` are all lexical errors. The new parser narrows the underlying grammar here: the grammar (`INT : (PLUS | MINUS)? (ZERO | ZERO?[1-9][0-9]*)`) permits one optional leading zero before a non-zero digit-run; the new parser does not. Implementations must check explicitly after lexing.
R-9.8.2. `FLOAT`: optional sign, one or more digits, `.`, one or more digits, optional exponent `(e|E)(+|-)?digits`.
R-9.8.3. `HEX`: literal `0x` (lowercase only) followed by one or more hex digits (case-insensitive). A hex digit is one of `0`-`9`, `a`-`f`, `A`-`F` and nothing else: a character another alphabet counts as a digit, such as the fullwidth `Ｆ` or the fullwidth `１`, ends the literal where it stands, so `0xＦＦ` is `hexadecimal literal requires at least one digit` rather than 255.
R-9.8.4. A digit-run glued to an identifier-letter with no intervening separator is a lexical error, whatever its sign, reported at the column where the digit-run starts. When the letter is `e` or `E`, the error says that a float needs a dot before the exponent, since `1e5` is written `1.0e5` in EO.

### 9.9 Error messages — canonical texts

Two parsers should report the same condition with identical message strings for deterministic golden-file testing.

R-9.9.1. Every error condition in this spec has a single canonical text — **including lexical and indent-related errors** (e.g., `unexpected odd indent`, `tab character in leading whitespace`, `invalid number literal`), not only parse-phase errors. The table below assigns one to each. Implementations must use the exact string (with the position prefix as the only variable part).

| Condition | Canonical message |
| --- | --- |
| Odd indent | `unexpected odd indent` |
| Indent jump > 1 level | `indent increased by more than one level` |
| Nesting past 256 levels, by indentation (R-5.2.7a), by a dispatch chain (R-3.5.3c), by paren groups (R-3.6.6a) or by the elements of a tuple (R-3.9.4a) | `object nested deeper than 256 levels` |
| Tab in leading whitespace | `tab character in leading whitespace` |
| Leading whitespace other than a space or a tab, a no-break space among them (R-2.2.6) | `invalid character in leading whitespace` |
| Carriage return that no line feed follows (R-2.1.2) | `standalone carriage return is not a line ending` |
| Trailing space or tab at end of a non-blank line | `trailing whitespace at end of line` |
| Deeper-indent under horizontally-completed line | `unexpected deeper-indent line — previous expression is closed for children` |
| `.method` continuation on horizontally-completed previous | `method continuation not allowed after horizontal application, try vertical application instead` |
| `.method` continuation on an only-phi formation | `method continuation not allowed after only-phi formation` |
| Name suffix on an only-phi φ's argument | `<name> cannot be a named attribute of only-phi formation <formation>, which binds only its φ decoratee` (the formation is described generically as `an only-phi formation` when anonymous) |
| `.method` line at top level, deeper than parent, or with no same-indent sibling | `method continuation has no expression to attach to` |
| Chained inline-phi suffix `expr > [a] > [b] > name` | `chained inline-phi suffixes are not allowed` |
| Inline-phi without a name on the right (`expr > [params]` alone) | `inline-phi formation must carry a name on the right` |
| Wrong number of blank lines after meta header (expected exactly one) | `meta header must be followed by exactly one blank line` |
| Blank line(s) before the meta header (file must start with metas, no leading blanks) | `meta header must appear at the top of the file` |
| Leading or trailing space inside `[ ]` (R-3.4.4) | `formation brackets must not contain leading or trailing space` |
| Formation head `[` with no closing `]` (R-3.4.12) | `formation is missing its closing bracket` |
| Double space between parameter names in voids (R-3.4.5) | `parameter names in voids must be separated by exactly one space` |
| Bracket-parameter name that is neither NAME, `@`, `^` nor `^NAME` (§4.5, R-3.4.13) | `parameter names in voids must be NAME, @, ^ or ^NAME` |
| `@` among the bracket parameters of an only-phi formation, which binds its φ from the left-hand side | `an only-phi formation binds φ from its left-hand side, so @ is not allowed among its voids` |
| Bracket parameters on an atom head (R-3.4.10) | `an atom must declare its void attributes vertically, as ? > name lines` |
| Test attribute name is `@` (PHI) instead of NAME (R-6.3.5) | `test attribute name must be an identifier, not @` |
| Leading-zero in integer literal (R-9.8.1, e.g., `007`) | `integer literal must not have leading zeros` |
| Decimal `INT`/`FLOAT` literal whose exact decimal value differs from the IEEE-754 double it parses to (dead digits; e.g., `2.7182818284590452354`). Alternate spellings of the same value (`+42`, `1.50`) are accepted. | `<literal> is over-precise, write <canonical> instead` (literal and canonical substituted) |
| A digit-run that forms an invalid `INT`/`FLOAT`, signed or not (R-3.2.5, R-9.8.4, e.g., `+1foo`, `1foo`, `0X1F`, `1.5e`) | `invalid number literal` |
| A digit-run glued to an exponent with no dot in front of it (R-9.8.4, e.g., `1e5`) | `invalid number literal, a float needs a dot before the exponent, as in 1.0e5` |
| Nested atom inside another atom (R-6.3.4 (b)) | `atom may not contain a nested atom` |
| `[x]` as a bare argument (horizontal anonym in arg position), or an argument on a formation in parentheses, `*N` marker included (R-3.10.10a) | `horizontal formation not allowed as argument` |
| Malformed BYTES literal (R-3.13.1, R-3.13.1b, R-3.13.1c — invalid byte form, e.g., `Z9-`, `A-`, `0AB-`, `0A-B`, `0a-`, `0A--`, `0A-0B--0C`) | `invalid bytes literal` |
| Multi-byte BYTES literal whose token ends in a continuation dash with no following chunk (R-3.13.1, R-3.13.1c) | `bytes literal ends with a dangling continuation dash` |
| Meta after first non-meta object | `meta directive must precede all other objects` |
| Meta at indent other than 0 (R-3.2.1) | `meta directive must sit at indent 0, found indent <n>` (indent substituted) |
| Plain child without name in formation | `object inside formation must have a name` |
| Nameless formation that declares its parent as `^`, `^name` or `? > ^` (R-3.4.14) | `a formation that declares ^ must have a name` |
| Root identifier glued to a letter or a digit (e.g. the legacy `QQ.io.stdout`) | `<token> is not a valid object name, root <root> must be followed by a dot` (token and root substituted) |
| Control character inside an identifier or a name suffix | `control character is not allowed in an identifier` |
| Control character inside a meta part (R-3.2.4) | `control character is not allowed in a meta` |
| Atom containing non-test child | `atom may contain only test attributes` |
| `+>` outside indent 2 of top level | `test attribute legal only as direct child of top-level object` |
| Bare reversed dispatch missing target | `reversed dispatch missing target` |
| Bare reversed dispatch target starts with `.` | `reversed dispatch target must not begin with dot` |
| Compact tuple `*N` with N > children | `compact tuple requires at least N children, got K` (N and K substituted) |
| Bound and unbound args mixed in arg group (R-6.6.2) | `argument bindings must be all-or-nothing` |
| Slot numbers and names mixed in arg group (R-6.6.2) | `argument bindings must not mix slot numbers and names` |
| Binding label repeated in arg group (R-6.6.5) | `duplicate argument binding '<label>'` (label substituted) |
| Binding on a star tuple element (R-6.6.6) | `star tuple elements cannot carry argument bindings` |
| Binding on a plain child of a formation or top level (R-3.12.3) | `binding allowed only in argument position` |
| Target carrying binding | `reversed-dispatch target cannot carry a binding` |
| Inline binding on non-last method in chain | `inline binding allowed only on the last method in a chain` |
| Binding label (§3.12) that is neither a NAME-initial label nor a plain slot number | `binding label "<label>" must be a name or a slot number` (label substituted) |
| Comment not on top of the file | `comment is allowed only on top of the file, before metas` |
| Blank line inside the top comment block | `blank line inside the top comment block is not allowed` |
| No blank line after the top comment block | `a blank line must separate the top comment block from the rest of the file` |
| Blank line between non-master siblings | `blank line not allowed between non-master siblings` |
| Unclosed text block | `unclosed text block opened at line N` (N substituted) |
| Multi-line BYTES continuation indent shallower than opener | `multi-line bytes continuation must not de-indent` |
| Multi-line BYTES interrupted by non-bytes content | `multi-line bytes interrupted by non-byte content` |
| Const + atom | `const and atom signature cannot be combined` |
| `>>` with `/sig` | `auto-named atom is forbidden` |
| Type variable outside A–F | `type variable must be one of A-F` |
| `?` optional marker on an atom return signature | `optional marker ? is allowed only on a void attribute` |
| `?` inside a `/{…}` argument list | `? is not allowed inside a /{…} argument list` |
| `\|` anywhere in a type (R-3.4.8) | `a type must not contain \|` |
| `(` in a type that does not follow a name (R-3.4.8) | `brackets in a type must follow a name` |
| Empty brackets `()` in a type (R-3.4.8) | `brackets in a type must hold at least one type` |
| Brackets after a type variable (R-3.4.8) | `a type variable takes no brackets` |
| `?` inside the brackets of a type (R-3.4.8) | `optional marker ? is not allowed inside brackets` |
| `?` before the end of a void's own type (R-3.4.8) | `optional marker ? may stand only at the end of a void type` |
| `(` in a type with no closing `)` (R-3.4.8) | `unclosed bracket in a type` |
| `)` in a type with no opening `(` (R-3.4.8) | `unmatched closing bracket in a type` |
| A name right after a `)` in a type (R-3.4.8) | `unexpected name after a closing bracket in a type` |
| `,` in a type outside brackets or with no type on one side (R-3.4.8) | `a comma in a type must stand between two types inside brackets` |
| Space inside a type (R-3.4.8) | `a type must not contain spaces` |
| Empty member in a `/{…}` argument list: a double space, or a separator with no type after it (e.g. `/{string }`) | `types in a /{…} list must be separated by exactly one space` |
| Type annotation on a void outside an atom | `a void type annotation is allowed only inside an atom` |
| Two type annotations on one void | `a void attribute may carry at most one type annotation` |
| Unexpected odd character after a name suffix | `unexpected content after name suffix` |
| Excessive trailing blank lines | `more than one trailing blank line` |
| Line head matching no shape of §3 | `line head does not start any known object shape` |
| Value expected at the cursor but the line ends there | `expected value` |
| Paren group expected but the cursor is not on `(` | `` expected `(` `` |
| Parentheses wrapping a single token (`(x)`) | `` redundant parentheses around a single token — `(<token>)` should be written as `<token>` `` (token substituted) |
| Parentheses wrapping a whole top-level expression | `` redundant parentheses around a top-level expression — drop the outer `(` and `)` `` |
| Identifier expected, absent or not opening with a lowercase letter (§2.3) | `expected identifier` |
| Cactus emoji inside an identifier, a binding label or a name suffix (§9.2) | `cactus emoji is reserved for auto-names; not allowed in identifiers` |
| Root identifier expected — `Q`, `@`, `^` or `$` (§9.3) | `expected root identifier` |
| String literal expected but the cursor is not on `"` (§9.7) | `expected string literal` |
| String literal closed by neither a quote nor the end of the line (§9.7) | `unterminated string literal` |
| String opened inside a paren group and never closed | `unterminated string inside paren group` |
| Paren group with no matching `)` | `unterminated paren group` |
| Trailing tokens inside a parenthesised expression (R-3.6.6) | `unexpected content inside a parenthesised expression` |
| `:` with no binding label after it (§3.12) | `` expected binding label after `:` `` |
| Hexadecimal literal expected but the text does not open with `0x` (R-9.8.3) | `expected hexadecimal literal` |
| `0x` with no hex digit after it (R-9.8.3) | `hexadecimal literal requires at least one digit` |
| Hexadecimal literal wider than a signed 64-bit value (R-9.8.3) | `hexadecimal literal is out of range` |
| Name suffix with no name after it (§3.10) | `name suffix requires a name` |
| Name that does not open with a lowercase letter (§3.10) | `name must start with a lowercase letter` |
| Test attribute `+>` or `->` with no name after it (§3.10) | `test attribute requires a name` |
| Atom signature `/` with no sig after it, or a bare `/Q` (R-3.10.10) | `atom signature requires a name` |
| Atom signature on a line shape that is not a formation (R-3.10.10) | `only a formation can declare an atom signature` |
| Type with a leading, trailing or empty dotted segment (R-3.10.10) | `type must be a dotted name with no leading, trailing, or empty segment` |
| File-local handle after `>>` that is a scope token rather than an identifier (R-3.10.12) | `file-local handle must be an identifier, not <token>` (token substituted) |
| File-local handle with the same name as a void or bound attribute in its declaring formation (R-3.10.12) | `local name 'name' hides the attribute 'name'` (name substituted) |
| `+` with no meta name after it (§3.2) | `meta directive requires a name` |
| Meta name that is not lowercase letters and digits opening with a letter (§3.2) | `meta name must be lowercase letters and digits, starting with a letter` |
| Anything but a single plain space between meta parts — a second space, a tab, an ideographic space (R-3.2.4) | `meta parts must be separated by a single ASCII space` |
| `+package` carrying a number of parts other than one (§3.2) | `'+package' directive requires exactly one argument` |
| `+package` path with an empty dotted segment (§3.2) | `'+package' path must not have an empty segment` |
| `+package` path with a segment that is a scope token rather than an object name (§3.2) | `'+package' path must be made of object names, not a scope token` |
| `+package` path with a segment that is not a `NAME` token (§3.2) | `'+package' path must be made of object names` |
| `+alias` carrying no part (R-3.2.3) | `'+alias' directive requires at least one argument` |
| `+alias` renaming the root token `Q` (R-3.2.3) | `'+alias' cannot rename the root token Q` |
| `+alias` target with an empty dotted segment (R-3.2.3) | `'+alias' target must not have an empty segment` |
| `+alias` target that is a scope token rather than an object name (R-3.2.3) | `'+alias' target must be an object name, not a scope token` |
| `+alias` target with a segment that is not a `NAME` token (R-3.2.3) | `'+alias' target must be made of object names` |
| `?` line whose suffix is not a name, such as an auto-name `>>` or a test arrow, or carries `!` (R-3.4.7) | `` a void attribute must be written as `? > name` `` |
| `?` line whose parent is not a formation (R-3.4.7) | `a void attribute is legal only as a direct child of a formation` |
| `> ^` written on a line that is not a `?` void attribute (R-3.4.11) | `only a void attribute can declare the parent ^` |
| `?` void attribute declared below a non-void attribute (R-3.4.9) | `a void attribute must be declared above all other attributes` |
| Void type annotation `/` with no type after it (R-3.4.8) | `a void type annotation requires a type` |
| Void type annotation whose type is not a dotted path of `NAME` tokens (R-3.4.8) | `type must be a dotted path of NAME tokens` |
| `/{…}` argument list with no closing `}` (R-3.4.8) | `` a `/{…}` argument list must end with `}` `` |
| Empty `/{…}` argument list (R-3.4.8) | `` a `/{…}` argument list must name at least one type `` |
| Only-phi parameter list `> [` with no closing `]` (R-3.10.1) | `` only-phi parameter list missing closing `]` `` |
| Only-phi line carrying none of the arrows that introduce one (R-3.10.8) | `` only-phi formation must contain `> [`, `++>` or `-->` `` |
| Only-phi formation carrying an atom signature (R-3.10.8) | `an only-phi formation cannot be an atom` |
| Only-phi line with an empty body before its arrow (R-3.10.6) | `` only-phi formation requires a non-empty body before `> [` or `++>` `` |
| Trailing text after the φ expression of an only-phi formation (R-3.10.1) | `unexpected content in the body of an only-phi formation` |
| Only-phi body that is a reversed dispatch carrying horizontal arguments (R-3.10.6) | `only-phi formation body cannot be a reversed dispatch with horizontal arguments` |
| Paren-grouped inline-phi carrying a name or a test attribute (R-3.10.10a) | `inline-phi inside parentheses must be anonymous` |
| Compact tuple marker not preceded by a space (§3.9) | `compact tuple marker must follow a space` |
| Compact tuple marker that is not `*` (§3.9) | `` compact tuple marker must start with `*` `` |
| Compact tuple count wider than a signed 32-bit value (§3.9) | `compact tuple count is too large` |
| `.method` line whose body does not open with a dot (§3.5) | `method continuation must start with a dot` |
| Reversed dispatch whose target is not followed by a dot (§3.8) | `reversed dispatch must end with a dot` |
| Pipe line whose `\|` is glued to the argument list or suffix that follows it (§3.14) | `` a pipe `\|` must be followed by a space before its arguments `` |
| Test attribute on a pipe application (§3.14) | `a pipe application cannot declare a test attribute` |
| Pipe whose predecessor is missing, unnamed, or not a formation or pipe (§3.14) | `a pipe must follow a named formation or another pipe` |
| Text block body line shallower than its opener (R-3.11.2) | `text block body line indented less than opener` |
| Test attribute `+>` with no blank line above it (R-6.5.3) | `` missing blank line before a `+>` test attribute (R-6.5.3); exactly one blank line must precede every test attribute `` |
| Two or more consecutive blank lines (R-6.5.3) | `consecutive blank lines forbidden — at most one blank may separate two non-blank lines (R-6.5.3)` |
| First object of the file at an indent other than 0 (§5.2) | `unexpected indentation, the first object must start at indent 0` |
| Blank line between two meta directives (R-6.5.7) | `blank line between meta directives is forbidden (R-6.5.7); the meta header is a single contiguous block` |
| Cactus emoji at the head of a line (§9.2) | `cactus emoji is reserved for auto-names; not allowed as a line head` |
| Compact tuple marker inside a paren-grouped inline-phi (R-3.10.10a) | `compact tuple marker is not allowed inside a parenthesised inline-phi` |
| `.method` continuation on a test attribute (§6.3) | `method continuation not allowed on a test attribute` |
| Argument on the identity object `I`, `*N` marker included (R-3.16.1) | `the identity object takes no arguments` |
| Trailing tokens after a void type annotation (R-3.4.8) | `trailing garbage after a void type annotation` |
| Backslash at the very end of a literal (§9.7) | `backslash at the end of the text has nothing to escape` |
| Escape sequence that names no known escape (§9.7) | `unrecognised escape sequence '<seq>'` (sequence substituted) |
| Octal escape above `0o377` (§9.7) | `octal escape \<digits> is out of range: value <n> exceeds the 1-byte limit of 0o377 (255)` (digits and value substituted) |
| Unicode escape that is not exactly four hexadecimal digits (§9.7) | `unicode escape \<digits> is not exactly four hexadecimal digits` (digits substituted) |
| `<T` at the top level (R-3.17.2) | `` a `<T` alternative must stand under the expression it recovers `` |
| `<T` line directly inside a formation body (R-3.17.2) | `` a `<T` alternative cannot stand directly inside a formation `` |
| Second `<T` line under one expression (R-3.17.4) | `` an expression may have only one `<T` alternative `` |
| Line after a `<T` line under the same expression (R-3.17.4) | `` a `<T` alternative must be the last line under the expression it recovers `` |
| `<T` line carrying a name suffix, before or after the marker (R-3.17.1, R-3.17.5) | `` a `<T` alternative cannot carry a name `` |
| `<T` that does not end its line (R-3.17.1) | `` `<T` must stand at the end of a line `` |
| Same-indent `.method` after a `<T` line (R-3.17.5) | `` method continuation not allowed after a `<T` alternative `` |
| `<T` on a `.method` continuation line (R-3.17.5) | `` a method continuation cannot be a `<T` alternative `` |
| `<T` on a pipe line (R-3.17.5) | `` a pipe cannot be a `<T` alternative `` |
| Binding on a `<T` line (R-3.17.6) | `` a `<T` alternative cannot carry a binding `` |
| `<T` line as the target of a reversed dispatch (R-3.17.6) | `` a `<T` alternative cannot be the target of a reversed dispatch `` |
| Unicode escape naming a lone surrogate (§9.7) | `unicode escape \u<XXXX> is a lone surrogate, not a valid standalone codepoint` (codepoint substituted) |

R-9.9.2. The position prefix `[L:P]` (with L = line, P = pos) is prepended to every error message before insertion into the `<error>` element body. Conventions: 1-indexed line, 0-indexed pos.

R-9.9.3. New error conditions added to the spec must extend this table with a canonical text.

---

## Appendix A — Outer kinds reference

**Notation:** a kind's *openness* (open / vertical-completed / horizontal-completed) is a separate dimension from its kind name. The same kind progresses through openness states as more lines arrive; the kind name itself does not change. Below, "after block closes" means the kind's openness has transitioned to `vertical-completed`.

| Outer kind | Cardinality | Open for deeper children? | Wrappable by same-indent `.method`? | Notes |
| --- | --- | --- | --- | --- |
| `head` | 1 line | yes; **no** for a formation in parentheses (R-3.10.10a) | yes (after) | bare identifier / literal / group, no chain, no hargs |
| `hmethod` | 1 line | yes (if 0 hargs) | yes (after) | `x.y.z` chained dispatch with 0 hargs only |
| `happlication` | 1 line | **no** | **no** | head + ≥1 horizontal args. Subsumes "hmethod with hargs" (the chained head doesn't change the outer kind). |
| `bare-formation` | 1 line + body | yes (body) | yes (after) | `[params] [> name]` |
| `bare-reversed` | 1 line + body | yes (target+args) | yes (after) | `name.` vertical form |
| `reversed-with-hargs` | 1 line | **no** | **no** | `name. arg1 arg2…` |
| `compact-tuple` | 1 line + body | yes (tuple+direct args) | yes (after) | `head *N` |
| `inline-phi-formation` | 1 line (+ body if bare φ) | yes if φ has 0 hargs (φ's vertical args); **no** if φ has hargs, or is a paren group or `I` with no chain (§4.5) | **no** | `expr > [params] > name`; a bare φ opens for a vertical-argument block (§4.5), and its arguments may not be named (R-5.3.6) |
| `vapplication` | multi-line | yes while in progress | yes after block closes | head + vertical block |
| `vmethod` | multi-line | yes while in progress (only if last `.method` has 0 hargs) | yes (more `.method`s extend the chain; same-indent `.method` after block closes wraps it) | chain of `.method` continuations |
| `vmethod-with-hargs` | multi-line | **no** | **no** | a `.method` continuation line that itself carries ≥1 horizontal args — closes the chain immediately |
| `pipe-application` | 1 line (+ body if 0 hargs) | yes if 0 hargs (vertical form's args) | yes (after) | `\| [args] [> name]`; applies args to the same-indent named formation/pipe above (§3.14) |
| `identity-object` | 1 line | **no** | yes (after) | a bare `I` (§3.16); vertically completed, with no direct children; a named identity object remains a pipe predecessor |
| `text-block` | multi-line | n/a | yes (after closing `"""`) | `"""…"""` |

**Horizontally-completed kinds (the single source of truth)** — these never receive deeper children and cannot be wrapped by same-indent `.method`:

```
{ happlication, reversed-with-hargs, vmethod-with-hargs }
```

R-5.2.3 and R-6.1.1 reference this set; if the set changes, change it here, not in those rules. An `inline-phi-formation` is **not** a member: its openness depends on its φ (R-6.1.4) — a bare φ is `open` (but still not wrappable by `.method`, §5.2.3(b′)), a φ with hargs is `horizontal-completed`.

## Appendix B — Per-line shape decision table

Reproduced from §3.1 for convenience:

| First non-space char | Lookahead | Shape |
| --- | --- | --- |
| not a meta or a comment | line ends with ` <T` | alternative (§3.17) |
| `+` digit | — | signed-number app (§3.6) |
| `+` | otherwise | meta (§3.2) |
| `#` | — | comment (§3.3) |
| `.` | — | method-dispatch line (§3.5) |
| `\|` | — | pipe-application line (§3.14) |
| `[` | — | formation (§3.4) |
| `"""` alone | — | text-block opener (§3.11) |
| identifier | `.` followed by space/EOL | reversed dispatch (§3.8) |
| identifier | otherwise | application or just-an-identifier (§3.6) |
| literal | — | application (§3.6) |
| `*` | — | star tuple (§3.6) |
| `I` | — | identity object (§3.16) |
| `(` | — | group application (§3.6) |

## Appendix C — Worked examples

### C.1 Mixed-construct walkthrough

```
# A program demonstrating most constructs.        ← R-3.3: top comment block, before metas
# Comment block of two lines.
                                      ← R-6.5.2: required blank after the comment block
+author someone@example.com           ← R-3.2: meta at indent 0
+version 1.0                          ← meta
                                      ← R-6.5.5: required blank after metas
[args] > main                         ← R-3.4: top-level formation
  mem.alloc > @                       ← R-3.6: hmethod head (0 hargs), named @; becomes vapplication when children push
    0                                 ← R-5.2.7: deeper child at indent 4, parent=hmethod (not formation), no name required
    [x] >>                            ← R-3.4: nested formation with auto name >>
      run > @                         ← R-3.6: head, named @; vapplication
        *                             ← R-3.6: star tuple as head; becomes vapplication
          x.put 2                     ← R-3.6: happlication, horizontally-completed (R-6.1.1)
          loop                        ← R-3.6: bare head
            ^.x.lt 6 > [i] >>         ← R-3.10 inline-phi: outer = inline-phi-formation; φ `^.x.lt 6` has a harg, so closed for deeper children (§4.5); `x` belongs to `[x]`, so R-9.2.4 wants `^.x`
            [i] >>                    ← R-3.4: formation
              true > @                ← R-6.2.1: plain child of a formation must carry a name
```

### C.2 Stack trace for a vmethod naming check

Source:

```
[] > foo
  tmpdir
  .tmpfile
  .open > @
```

Stack evolution:

| After line | Stack (bottom→top) | Notes |
| --- | --- | --- |
| `[] > foo` | `[formation@0{kind=formation, parent=top-level, named?=true, open}]` | bare-formation pushed at indent 0 |
| `  tmpdir` | `[formation@0, head@2{parent=formation, named?=false, open}]` | head pushed at indent 2; parent kind = formation, so naming will be required at close |
| `  .tmpfile` | `[formation@0, vmethod@2{parent=formation, named?=false, open}]` | same-indent `.method`, top kind extends to vmethod; still no name |
| `  .open > @` | `[formation@0, vmethod@2{parent=formation, named?=true, open}]` | another `.method` continuation; `named?` flips true (suffix `> @`) |
| EOF | pop indent-2 entry: parent=formation, named?=true → OK; pop indent-0 entry: parent=top-level, named?=true → OK | Program accepts |

If `> @` were absent on `.open`, the close-time check (R-5.3.1) at the second pop would error "object inside formation must have a name" at the start line of the vmethod chain.

### C.3 Stack trace for atom-body restriction

Source:

```
[] > foo /number
  a > bad-child
```

| After line | Stack | Notes |
| --- | --- | --- |
| `[] > foo /number` | `[atom@0{kind=formation+atom, parent=top-level, named?=true, open}]` | atom pushed at indent 0 |
| `  a > bad-child` | `[atom@0, head@2{parent=atom, named?=true, open}]` | plain child pushed under atom |
| EOF | pop indent-2: R-5.3.4 fires — `parent=atom`, but the popped kind is not `formation + +> suffix` → error "atom may contain only test attributes." | |

### C.4 Reversed dispatch with horizontal args

```
[args] > main
  [y] > leap
    or. > @
      and.
        eq. (mod. y 4) 0
        not. (eq. (mod. y 100) 0)
      eq. (mod. y 400) 0
  out. > @
    format
      "%d is %sa leap year!"
      (args.at 0).as-int > year!
      if (leap year:y) "" "not "
```

Line-by-line classification highlights:

| Line | Kind | Outer | Notes |
| --- | --- | --- | --- |
| `[args] > main` | Formation | bare-formation | top-level master |
| `  [y] > leap` | Formation | bare-formation | master child of `main`, named `leap` (R-1.3) |
| `    or. > @` | ReversedDispatch | bare-reversed | vertical form, named `@`; opens block awaiting target + args |
| `      and.` | ReversedDispatch | bare-reversed | first deeper child = target of `or.`'s outer arg (R-5.2.8); itself opens nested target block |
| `        eq. (mod. y 4) 0` | ReversedDispatch | reversed-with-hargs | **horizontal** form: target = `(mod. y 4)` (paren group), method arg = `0`. Line is horizontally-completed (R-6.1.1) |
| `        not. (eq. (mod. y 100) 0)` | ReversedDispatch | reversed-with-hargs | horizontal form, single arg (the target) — `.not` is a unary method |
| `      eq. (mod. y 400) 0` | ReversedDispatch | reversed-with-hargs | second arg of `or.`'s vertical block |
| `  out. > @` | ReversedDispatch | bare-reversed | vertical form, named `@` |
| `    format` | Application | head | bare head, becomes vapplication once children push |
| `      "%d is %sa leap year!"` | Application | head | string literal as first vapp arg of `format` |
| `      (args.at 0).as-int > year!` | Application | hmethod | paren group is the head, `.as-int` chains; name `year!` (const-marked) |
| `      if (leap year:y) "" "not "` | Application | happlication | head `if`, three horizontal args: `(leap year:y)` (paren group with binding `:y` inside), `""`, `"not "` |

Notable points:

- **Horizontal reversed dispatch (`eq. (mod. y 4) 0`)** appears 4× in this snippet. R-3.8.2 and R-6.6.3 govern it.
- **Target as paren group**: `(mod. y 4)` is the target of `.eq`. Per R-3.8.2, the first horizontal arg is always the target.
- **`mod. y 4`**: target = `y` (just an identifier — targets don't have to be paren groups), method arg = `4`. Same as `y.mod 4` in regular notation.
- **`year!` on a vapp arg**: a vapplication's vertical args may each carry an independent name suffix. This is orthogonal to the binding rules of §6.6 (R-6.6.2 and R-6.6.5 govern `:label` bindings, not `> name` suffixes). The sole exception is an argument of an only-phi formation's φ, which may not be named (§4.5 / R-5.3.6), since that formation binds only `φ`.
- **`:y` binding on `leap year:y`**: inside the paren group, `leap` is applied to `year` with binding `:y`. Single-arg application, so R-6.6.2 and R-6.6.5 hold trivially.

This snippet exercises hmethod chains, horizontal reversed dispatch, paren groups, vapplication, name suffixes with `!`, and `:label` bindings — every major construct except text blocks and compact tuples.

---

## End

This spec is complete in the sense that every cross-line predicate reduces to operations on the indent stack (§5), and every per-line shape produces a LineShape record (§3) that feeds those operations. Implementation skeleton (the three-method classify / validate / emit shape) is the next artefact.
