<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="restore-local-names" version="3.0">
  <!--
  Inverse of the parser's "resolve-local-names" pass, applied before
  printing (#5563). An object declared with a file-local handle
  ("&gt;&gt; name", R-3.10.12) keeps a synthetic cactus @name plus a
  "@local='name'" marker; the parser resolves references to the cactus name
  but the readable handle is preserved on the object. Here we put the
  handle back where the object survives to "to-eo-tree", so references read
  under the handle instead of a synthetic "vL_P" placeholder.

  A "&gt;&gt;" handle sits on an anonymous formation. Usually the
  "inline-cactoos" pass inlines that formation away, so its handle is
  irrelevant and the "@local" marker is simply dropped. A self-referential
  (recursive) formation is the exception: since #5677 "inline-cactoos"
  correctly keeps it in place, so it reaches "to-eo-tree" and must carry a
  readable name. Using the same self-reference test as that guard, such a
  formation gets its handle back here — its "@local" is promoted to the
  visible "@name", its self-references are rewritten back to the handle,
  and the marker is KEPT so "to-eo-tree" prints "&gt;&gt; name" rather than
  an anonymous "&gt;&gt;" bound to references to a synthetic "vL_P"
  placeholder.

  A const "&gt;&gt;" handle (`a &gt;&gt; b!`, R-3.10.12) is a third case. Its
  value is dataized once and cached in a single binding, so a handle referenced
  more than once must stay one shared object rather than be inlined per use
  (which would mint an independent const at each site and drop the shared name,
  #5828). Such a handle keeps its "@local" marker here — the parser leaves it on
  the wrapped value inside the "const-to-dataized" `.as-bytes`/`Φ.dataized`
  shell — so the handle survives to "to-eo-tree" and prints as `a &gt;&gt; b!`.
  Unlike a recursive formation, its cactus "@name" is NOT promoted and its
  references are NOT rewritten: the binding stays obfuscated so "inline-cactoos" leaves it whole
  and "merge-monikers" folds it onto its first reference as a moniker, the other
  references reading back as the bare handle. A single-use const still inlines
  to `a!` (#5821).

  A pipe-application handle (`| args &gt;&gt; name`, §3.14 / #6015) is a fourth
  case. A pipe object carries the "@pipe" marker so that both later passes leave
  it standing — "inline-cactoos" never inlines it and "merge-monikers" never
  folds it or rewrites its references. Its readable handle therefore lives or
  dies entirely in this sheet: like a recursive formation, its "@local" marker
  is KEPT (at any use count) and its references are rewritten back to the
  handle, so it prints as `| args &gt;&gt; name` with references reading
  `name`. Unlike a recursive formation, its cactus "@name" is NOT promoted — the pipe reads its "&gt;&gt; name" from
  "@local" — so it stays a bare-named "@pipe" object all the way to
  "to-eo-tree".
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:variable name="auto" select="concat('a', $eo:cactoos)"/>
  <!--
  The dotted cactus prefix, hoisted out of the hot functions below: "$auto"
  is a global variable rather than a literal, so Saxon rebuilds the same
  concatenation at every call instead of folding it (#8529).
  -->
  <xsl:variable name="auto-dot" select="concat('.', $auto)"/>
  <!--
  Every reference to a cactus name, by the name it resolves to, and by the
  head segment of that name, which is the same thing for a bare reference
  ("ξ.ρ.a🌵4-2") and the receiver for a method dispatch ("ξ.ρ.a🌵4-2.seg").
  The functions below used to answer "which references name this binding?"
  with a "$target/..//o[...]" subtree scan, from template patterns Saxon
  evaluates against every "o" node, which made a print quadratic in the size
  of the largest formation (#8529). An index answers the same question
  without walking anything, the way "merge-monikers" (#6511) and
  "resolve-local-names" (#6502) already do; the scoping each function
  enforced by hand stays where it was, as a predicate on what comes back,
  and keys return nodes in document order, so "the first reference" and
  "the second one" keep their meaning.
  -->
  <xsl:key name="local-ref" match="o[contains(@base, $auto)]" use="eo:resolved-name(@base)"/>
  <xsl:key name="local-head" match="o[contains(@base, $auto)]" use="substring-before(concat(eo:resolved-name(@base), '.'), '.')"/>
  <!--
  A reference resolves to its own auto-name: given a base such as
  "ξ.ρ.a🌵4-2", everything up to the cactus prefix is stripped, so the
  resolved name is the trailing "a🌵4-2". Mirrors "inline-cactoos".

  The "@base" attribute node is turned into a string here rather than declared as
  "xs:string" and left to the function conversion rules, for the reason spelled
  out on the twin function in "inline-cactoos" (#6669): a node that reaches an
  atomically typed parameter through a lazily bound argument is cast straight to
  an atomic value by whatever the body compiled around it, and the sheet dies
  with "DOMNodeWrapper cannot be cast to AtomicValue". Every "@name" handed to
  the functions below is atomised at its call site for the same reason, spelled
  "@name/string()" rather than "string(@name)" so that a missing handle stays the
  empty sequence those parameters are declared to accept.
  -->
  <xsl:function name="eo:resolved-name" as="xs:string">
    <xsl:param name="base" as="item()?"/>
    <xsl:variable name="text" as="xs:string" select="string($base)"/>
    <xsl:sequence select="substring-after($text, substring-before($text, $auto))"/>
  </xsl:function>
  <!--
  Whether the auto-named abstract "$target" transitively references its
  own name "$name", i.e. its subtree holds a reference that resolves back
  to "$name". Such an abstract is recursive and is never inlined by
  "inline-cactoos" (#5677), so its handle must be restored here.
  -->
  <xsl:function name="eo:recursive" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="exists(key('local-ref', $name, root($target))[contains(@base, $auto-dot)][ancestor::*[. is $target]][eo:owned-by(., $target/..)])"/>
  </xsl:function>
  <xsl:function name="eo:owned-by" as="xs:boolean">
    <xsl:param name="ref" as="element(o)"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:sequence select="empty(eo:own-formation($ref)) or eo:own-formation($ref) is $scope"/>
  </xsl:function>
  <!--
  The references in the binding's owner that resolve to the auto-name "$name"
  (references inside the binding's own subtree excluded). Mirrors
  "inline-cactoos".
  -->
  <xsl:function name="eo:references" as="element()*">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="key('local-head', $name, root($target))[contains(@base, $auto-dot)][ancestor::*[. is $target/..]][not(ancestor-or-self::o[. is $target])][eo:owned-by(., $target/..)]"/>
  </xsl:function>
  <!--
  Whether more than one reference in the binding's owner resolves to the
  auto-name "$name". A multi-referenced non-const abstract formation
  ("[] &gt;&gt; name", #5876) is never inlined by "inline-cactoos" (folding
  the whole formation into every use drops its shared handle name), so like a
  multi-referenced const handle its "@local" marker is kept here (below) and
  "merge-monikers" folds the surviving binding onto its first reference. A
  based handle ("a.b &gt;&gt; name", R-3.10.12) reached from more than one
  site is kept for the same reason (#5944): "inline-cactoos" never folds a
  reference spelled as a method dispatch ("name.seg"), nor any reference to a
  shared application, since each fold would build the application anew and
  print one object twice (#5956). The binding therefore outlives that sheet and
  only the hosting reference is merged into it — the others read the handle by
  name and would otherwise print a synthetic "vL_P".

  The second item is asked for instead of the size, for the reason spelled out
  on the twin function in "inline-cactoos" (#6638).
  -->
  <xsl:function name="eo:multi-referenced" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="exists(eo:references($target, $name)[2])"/>
  </xsl:function>
  <!--
  Whether no reference in the binding's owner resolves to the auto-name
  "$name". "inline-cactoos" keeps such a binding where it stands, having no use
  site to fold it into (#5914), so it reaches "to-eo-tree" and must carry a
  readable handle rather than print as an anonymous "&gt;&gt;".
  -->
  <xsl:function name="eo:unreferenced" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="empty(eo:references($target, $name))"/>
  </xsl:function>
  <!--
  Whether the auto-name "$name" is reached only from nested formation scopes: it
  is referenced (so not the "eo:unreferenced" case) yet no reference sits in the
  binding's own owner scope, every one climbing out of a formation nested inside
  it. A reference written in the owner's own body has that owner as its nearest
  formation ancestor; one inside a nested "&gt;&gt;" body has the nested formation
  instead, so it is excluded. Neither later pass folds such a reference:
  "inline-cactoos" computes an inline target straight off the base, so a nested
  method dispatch ("ξ.ρ.&lt;name&gt;.&lt;seg&gt;") resolves to
  "&lt;name&gt;.&lt;seg&gt;" and finds no target, and "merge-monikers" only hosts
  a reference whose nearest formation ancestor is the binding's own owner. The
  binding therefore reaches "to-eo-tree" and its "@local" is kept here (below), so
  "merge-monikers" rewrites the surviving reference back to the readable handle
  ("eo:kept-local-ref") — exactly as the multi-referenced spelling of the same
  shape is — rather than strand it on a synthetic "vL_P" placeholder (#5995).
  A reference counts as nested also when it sits in another handle of the same
  owner that "inline-cactoos" folds into a nested formation, carrying the
  reference there with it (see "eo:carried", #10178).
  -->
  <xsl:function name="eo:nested-referenced" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="exists(eo:references($target, $name)) and empty(eo:references($target, $name)[not(eo:carried(., $target/.., $target))])"/>
  </xsl:function>
  <!--
  Whether the reference "$ref" ends up inside a formation nested in "$scope":
  either it already sits in one, or it sits in a "&gt;&gt;" handle of "$scope"
  whose only reference is a bare one, with no arguments, that ends up there
  too, so "inline-cactoos" folds that handle, and "$ref" with it, into the
  nested formation (#10178). A handle reached through a method dispatch or
  applied to arguments is never folded, so it keeps "$ref" in "$scope". The
  handles passed so far come along in "$seen", since two handles may read each
  other.
  -->
  <xsl:function name="eo:carried" as="xs:boolean">
    <xsl:param name="ref" as="element()"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:param name="seen" as="element()*"/>
    <xsl:variable name="holder" select="$ref/ancestor::o[parent::o is $scope][@local][empty(. intersect $seen)]"/>
    <xsl:variable name="uses" select="if (exists($holder)) then eo:references($holder, $holder/@name/string()) else ()"/>
    <xsl:sequence select="not($ref/ancestor::o[eo:abstract(.)][1] is $scope) or (count($uses) = 1 and empty($uses/o) and eo:resolved-name($uses/@base) = $holder/@name and eo:carried($uses, $scope, ($seen, $holder)))"/>
  </xsl:function>
  <!--
  Whether the auto-named abstract formation "$target" is applied by a reference
  that stands as a dispatch receiver rather than a following sibling. Such a
  reference resolves to "$name", carries its own argument children or a
  result-binding "@name" (so a fresh bare-reference inline would drop them,
  #5834), yet does not sit as a following sibling of the formation, the one
  shape a "| args &gt; name" pipe (#5834) or its adjacent relocation (#5840)
  already covers. A dispatch receiver "(bar 55).a" is exactly this: its
  "bar 55" receiver is buried as the "ρ" of the ".a" node. "inline-cactoos"
  relocates a copy of the formation into the receiver slot and turns the "ρ"
  into a "| 55" pipe (#5844); unlike the sibling pipe, that relocated
  predecessor sits inside the dispatch block, so its readable "&gt;&gt; name"
  handle is kept here — its "@local" marker survives, though (unlike a
  recursive formation) its cactus "@name" is left obfuscated so "inline-cactoos" still recognises
  the reference and pipes it. References inside the formation itself are
  excluded, so a self-referential (recursive) helper is not mistaken for an
  external use.
  -->
  <xsl:function name="eo:applied-receiver" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="eo:abstract($target) and exists(key('local-ref', $name, root($target))[contains(@base, $auto-dot)][ancestor::*[. is $target/..]][o or @name][not(ancestor-or-self::o[. is $target])][not(preceding-sibling::o[. is $target])][eo:owned-by(., $target/..)])"/>
  </xsl:function>
  <!--
  Whether the based "&gt;&gt; name" handle "$target" is itself an application
  carrying its own argument children (`a.plus 1 &gt;&gt; b`) and is reached by a
  reference that applies it further (`b 42`). Such a target has no inline
  spelling as the head of another application — folding it would hand the inner
  application a second argument rather than apply its result — so "inline-cactoos"
  leaves the binding standing (see its "eo:reapplied") rather than folding it.
  The binding therefore reaches "to-eo-tree" and must keep its readable "@local"
  handle: "merge-monikers" rewrites the surviving reference back to it
  ("eo:kept-local-ref"), so it reads as `b 42` rather than a synthetic "vL_P"
  placeholder (#5952). A const handle (`@const`) and the dataized-const shell
  (`.as-bytes`) are excluded — they carry their name through a bare inline
  already (#5828) — and an abstract formation, handled by "eo:applied-receiver".
  -->
  <xsl:function name="eo:reapplied" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="not(eo:abstract($target)) and not(exists($target/@const)) and not($target/@base = '.as-bytes') and exists($target/o) and exists(key('local-ref', $name, root($target))[contains(@base, $auto-dot)][ancestor::*[. is $target/..]][o][not(ancestor-or-self::o[. is $target])][eo:owned-by(., $target/..)])"/>
  </xsl:function>
  <!--
  Whether a reference in the auto-named binding's owner reaches it through a
  method dispatch "ξ.&lt;name&gt;.&lt;seg&gt;" — its base carries the binding's name
  followed by a further segment. "inline-cactoos" refuses to inline such a
  reference (its receiver is not a bare cactus name) and keeps the binding
  for "merge-monikers" instead (see "eo:dispatched" there, #6015); this sheet
  must agree, or the binding survives with its readable "@local" handle
  dropped and "to-eo-tree" prints the bare cactus reference with no
  declaration to back it (#7300).
  -->
  <xsl:function name="eo:dispatched" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="exists(key('local-head', $name, root($target))[contains(@base, concat($name, '.'))][.. is $target/..][not(. is $target)][eo:owned-by(., $target/..)])"/>
  </xsl:function>
  <!--
  Whether "$wrapper" is a dataized-const file-local handle (`a &gt;&gt; b!`,
  R-3.10.12) that is referenced more than once. "const-to-dataized" wraps such
  a const in a `.as-bytes` over `Φ.dataized` node carrying the obfuscated
  cactus @name, with the readable handle kept as "@local" on the wrapped value.
  A const is dataized once and cached in that single binding, so every
  reference shares one const object; inlining it per use (as "inline-cactoos"
  does for a single-use const, #5821, or a referentially-transparent non-const
  handle, #5810) would mint an independent const object at each site and drop
  the shared name. Its "@local" marker is therefore kept here so the surviving
  binding still prints its readable `&gt;&gt; b` handle; the binding itself
  stays cactus-named for "merge-monikers" to fold onto its first reference
  (#5828). A reference reaches the handle either bare (`ξ.b`) or through a
  method dispatch (`ξ.b.seg`, e.g. `b.gte 1`, #5883), so both spellings are
  counted — exactly as "eo:multi-referenced" does; counting only the bare shape
  would leave a handle whose sibling reference is a dispatch looking
  single-use, dropping "@local" and stranding that dispatch on a synthetic
  "vL_P" placeholder.
  -->
  <xsl:function name="eo:const-handle" as="xs:boolean">
    <xsl:param name="wrapper" as="element()*"/>
    <xsl:variable name="value" select="$wrapper/o[@base='Φ.dataized']/o[1]"/>
    <xsl:sequence select="if (empty($wrapper) or not($wrapper/@base='.as-bytes') or empty($wrapper/@name) or empty($value/@local)) then false() else exists(key('local-head', $wrapper/@name/string(), root($wrapper))[contains(@base, $auto-dot)][ancestor::*[. is $wrapper/..]][not(ancestor-or-self::o[. is $wrapper])][eo:owned-by(., $wrapper/..)][2])"/>
  </xsl:function>
  <!--
  Whether the binding "$target" is the value of a const file-local handle that
  floated out of its shell. The parser writes "[x] &gt;&gt;! h" as a
  "const-to-dataized" shell over a reference, and the formation itself is
  lifted out of the shell to a sibling of it, carrying the readable handle
  along, so the handle no longer sits inside the shell the way
  "eo:const-handle" expects. "inline-cactoos" folds the formation back into the
  shell, keeping its name, so the marker must survive this sheet to reach
  "to-eo-tree" with it; dropped here, the const printed as an anonymous
  "&gt;&gt;!" and every reader was stranded on a synthetic "vL_P" (#9297).
  -->
  <xsl:function name="eo:const-valued" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="exists(eo:references($target, $name)[parent::o[@base='Φ.dataized']][parent::o/parent::o[@base='.as-bytes']])"/>
  </xsl:function>
  <!--
  Whether the applied reference "$ref" resolves to a recursive "&gt;&gt;" handle
  standing among its following siblings, so that it has to be relocated just
  below that handle and piped (#5848, below). The test belongs in the pattern
  rather than in the template body: asking only whether SOME recursive handle
  follows makes the relocating template match a reference that resolves to its
  own preceding handle too, and such a reference is already claimed by the
  tag-in-place template of the same priority. Saxon then reports an ambiguous
  rule match, picks the relocating template, and the reference loses its pipe.
  -->
  <xsl:function name="eo:relocated" as="xs:boolean">
    <xsl:param name="ref" as="element()"/>
    <xsl:sequence select="exists($ref/following-sibling::o[@name = eo:resolved-name($ref/@base)][@local][eo:recursive(., @name/string())][eo:owned-by($ref, ..)])"/>
  </xsl:function>
  <!--
  The based handle whose value "$target" lands when folded, chasing a chain of
  bare-reference aliases (`p &gt;&gt; r` over `a.plus 1 &gt;&gt; p`) to its end, the
  same chain "inline-cactoos" follows in its "eo:alias-target". A target that is
  not such an alias is its own end. "$seen" ends a cycle of aliases.
  -->
  <xsl:function name="eo:alias-end" as="element()">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="seen" as="element()*"/>
    <xsl:variable name="inner" select="$target/ancestor::o/o[@name=eo:resolved-name($target/@base)][1]"/>
    <xsl:sequence select="if (contains($target/@base, $auto-dot) and not($target/o) and exists($inner) and not(eo:abstract($inner)) and (every $node in $seen satisfies not($inner is $node))) then eo:alias-end($inner, ($seen, $target)) else $target"/>
  </xsl:function>
  <!--
  Whether folding the based binding "$target" into one of its references without
  its handle would nest its body deeper than the `too-deep-object` lint accepts
  (#9891). Without "@local" the value lands at the reference anonymously, either
  inlined by "inline-cactoos" into a bare reference or hosted by "merge-monikers"
  as the receiver of a dispatch "ξ.&lt;name&gt;.&lt;seg&gt;", one level below every
  reversed dispatch the segments turn into; the parser leaves such a value where
  it is written. With "@local" kept, the value lands as `... &gt;&gt; name`, which
  the parser hoists back to its owner, and its references read the handle, so the
  marker is kept here. "inline-cactoos" asks the same of a bare reference and
  leaves the binding to "merge-monikers"; the sheets must agree, or the binding
  survives with no readable handle and its references print as a synthetic
  "vL_P" placeholder. The body measured is the one that lands, at the end of the
  alias chain (see `eo:alias-end`).
  -->
  <xsl:function name="eo:too-deep" as="xs:boolean">
    <xsl:param name="target" as="element()"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="not(eo:abstract($target)) and (let $height := eo:lint-height(eo:alias-end($target, ())) return some $ref in eo:references($target, $name) satisfies eo:lint-depth($ref) + count(tokenize(substring-after(eo:resolved-name($ref/@base), concat($name, '.')), '\.')[. != '']) + $height gt $eo:depth-limit)"/>
  </xsl:function>
  <xsl:key name="kept-handle" match="o[@local and (eo:recursive(., @name/string()) or @pipe)]" use="@name"/>
  <xsl:key name="cactus-declaration" match="o[starts-with(@name, $auto)]" use="@name"/>
  <!--
  Whether some formation of this file names its receiver, "[^s …]"
  (R-3.4.13, #8227). Most files name none, so "eo:receiver-handled" below
  hands their references back untouched without climbing their ancestors.
  -->
  <xsl:variable name="eo:receivers" as="xs:boolean" select="exists(//o[@name=$eo:rho and @base=$eo:empty and @local])"/>
  <!--
  The segments of a reference with the receiver handle put back (#8227). A
  receiver written as "^s" is the void "ρ" carrying the handle "s" in
  "@local", and it keeps the name "ρ", so the head still declares the
  receiver. A reference reaches it through a run of "ρ" hops: "ξ.ρ" from the
  formation that declares it, one "ρ" more from each formation nested inside
  that one. The hop that leaves such a formation becomes its handle, so
  "ξ.ρ.ρ.bar" reads "ξ.s.ρ.bar" where it is declared and "ξ.ρ.s.bar" one
  formation further in, the way a nested reference to any other handle keeps
  its "ρ" hops in front of the handle. When the run leaves several formations
  that name their receivers, each of them takes its own handle, so
  "ξ.ρ.ρ.bar" reads "ξ.t.s.bar" from a formation "[^t]" inside "[^s]": the
  parser reads a chain of handles back one formation per handle (#9245).
  -->
  <xsl:function name="eo:receiver-handled" as="xs:string*">
    <xsl:param name="ref" as="element()"/>
    <xsl:param name="segments" as="xs:string*"/>
    <xsl:variable name="scopes" as="element()*" select="if ($eo:receivers and $segments[1] = $eo:xi and $segments[2] = $eo:rho) then reverse($ref/ancestor::o[not(@base)]) else ()"/>
    <xsl:sequence select="if (empty($scopes)) then $segments else for $at in 1 to count($segments) return if ($at gt 1 and $at le count($scopes) + 1 and (every $seg in subsequence($segments, 2, $at - 1) satisfies $seg = $eo:rho) and exists($scopes[$at - 1]/o[@name=$eo:rho and @base=$eo:empty and @local])) then string($scopes[$at - 1]/o[@name=$eo:rho and @base=$eo:empty and @local][1]/@local) else $segments[$at]"/>
  </xsl:function>
  <!--
  References: rewrite each cactus segment that names a recursive formation or
  a pipe-application handle (`| args &gt;&gt; name`, §3.14 / #6015) back into
  the readable handle. A pipe object carries the "@pipe" marker, so neither
  "inline-cactoos" nor "merge-monikers" ever folds it or rewrites its
  references (both skip "@pipe" bindings); its references are therefore
  restored here, exactly as a recursive formation's are. A formation applied as a
  dispatch receiver (#5844) is deliberately excluded: its cactus name must
  survive so "inline-cactoos" still recognises the reference and pipes it.

  Both branches hand back a string (#6650). The handle branch is an attribute
  node and the fallback branch an atomic string, and Saxon is free to type the
  body of the "for" from either one; when it takes the atomic side, the node
  from the other side reaches "string-join" unatomised and the sheet dies with
  "DOMNodeWrapper cannot be cast to AtomicValue". Wrapping the node in
  "string()" leaves nothing mixed to type, as in "eo:signature".

  A "ρ" hop onto a receiver that carries a handle is put back first (see
  "eo:receiver-handled"); the handle it leaves is no cactus name, so the
  segment rewrite after it passes the handle through unchanged.

  When a cactus name is shared, only its first occurrence can be an own read.
  Use the actual declaration there and leave later dispatches of that name alone.
  -->
  <xsl:template match="@base">
    <xsl:variable name="name" select="eo:own-name(..)"/>
    <xsl:variable name="parts" select="eo:receiver-handled(.., tokenize(., '\.'))"/>
    <xsl:variable name="binding" select="if (exists(key('cactus-declaration', $name)[2])) then eo:own-formation(..)/o[@name=$name] else ()"/>
    <xsl:variable name="doc" select="root(.)"/>
    <xsl:variable name="restored" as="xs:string*">
      <xsl:for-each select="$parts">
        <xsl:variable name="own" select="position() = index-of($parts, $name)[1]"/>
        <xsl:variable name="kept" select="key('kept-handle', ., $doc)"/>
        <xsl:variable name="target" select="if (exists($binding) and . = $name) then ($kept intersect $binding)[$own] else $kept"/>
        <xsl:sequence select="if (exists($target)) then string($target[1]/@local) else ."/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:attribute name="base" select="string-join($restored, '.')"/>
  </xsl:template>
  <!--
  Recursive formation: promote the handle to the visible name. A formation applied as a dispatch receiver (#5844) and a
  pipe-application handle (#6015) are not promoted — only their "@local" marker
  is kept (below) — so their cactus name survives: the dispatch receiver for
  "inline-cactoos" to pipe against, the pipe handle to read as a `|` line whose
  "&gt;&gt; name" comes from "@local" rather than a promoted "@name". Nor is a
  receiver that carries a handle (#8227), which is a void and so never
  recursive: it stays the void "ρ", which is what makes its head declare the
  receiver.
  -->
  <xsl:template match="o[@local and eo:recursive(., @name/string())]/@name">
    <xsl:attribute name="name" select="../@local"/>
  </xsl:template>
  <!--
  Keep the marker on a receiver void (#8227), on recursive formations, on a pipe-application
  handle (`| args &gt;&gt; name`, §3.14 / #6015) — never inlined or merged (it
  carries "@pipe", which both later passes skip), so its readable handle lives
  or dies here and must be kept at every use count — on a formation applied as
  a dispatch receiver (#5844) — so its relocated pipe predecessor prints its
  readable "&gt;&gt; name" handle — on a multi-referenced binding of any shape
  (an abstract formation, #5876, or a based handle, #5944) — kept whole by
  "inline-cactoos" and hosted by "merge-monikers" — on an
  unreferenced binding of any shape (#5914) — kept where it stands by
  "inline-cactoos", having no use site to fold into — on a binding reached only
  from nested formation scopes (see "eo:nested-referenced") — kept whole by
  "inline-cactoos" (a nested method dispatch is never folded) and hosted by
  "merge-monikers" onto no reference in its own scope, so every reference reads
  the handle by name (#5995) — on a based application
  handle reached by a further application (see "eo:reapplied") — left standing
  by "inline-cactoos", having no inline spelling as the head of another
  application (#5952) — and on the value of a
  multi-referenced dataized-const handle (see
  "eo:const-handle") so "to-eo-tree" restores the readable "&gt;&gt; name"
  handle — and on the value of a const handle that floated out of its shell
  (see "eo:const-valued"), which "inline-cactoos" folds back into the shell
  with its name, so the handle reaches "to-eo-tree" there; drop it on the other
  non-void formations, whose handle is inlined away by "inline-cactoos".
  -->
  <xsl:template match="o[not(@base=$eo:empty) and not(@pipe) and not(eo:recursive(., @name/string())) and not(eo:dispatched(., @name/string())) and not(eo:applied-receiver(., @name/string())) and not(eo:multi-referenced(., @name/string())) and not(eo:unreferenced(., @name/string())) and not(eo:nested-referenced(., @name/string())) and not(eo:reapplied(., @name/string())) and not(eo:const-valued(., @name/string())) and not(eo:const-handle(parent::o/parent::o)) and not(eo:too-deep(., @name/string()))]/@local"/>
  <!--
  When a recursive "&gt;&gt; name" handle is restored, its cactus name is
  promoted to the visible "@name" and every reference is rewritten from the
  cactus name to the handle. That strips the cactus name before
  "inline-cactoos" runs, so its #5834 pipe-continuation logic
  (`eo:piped`) — which only matches cactus-named references — never fires
  and the applied sibling reference stays expanded (`bar &gt; x`) instead of
  folding to the compact `| &gt; x`. Mirror `eo:piped` here: tag the handle's
  immediately-following applied sibling reference — one carrying arguments or
  a name — with `pipe=""`. "to-eo-tree" renders "@pipe" when the base equals
  the preceding sibling's name, so tagging alone emits the "|". A reference
  that already carries "@pipe" (an already-piped handle round-tripping) is
  left as is.
  -->
  <xsl:template match="o[contains(@base, $auto-dot) and (o or @name) and preceding-sibling::o[1][@local and eo:recursive(., @name/string())] and eo:resolved-name(@base) = preceding-sibling::o[1]/@name and (eo:owned-by(., preceding-sibling::o[1]/..))]">
    <xsl:copy>
      <xsl:if test="not(@pipe)">
        <xsl:attribute name="pipe"/>
      </xsl:if>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
  <!--
  The mirror case (#5848): the applied reference sits ABOVE the recursive
  handle, not below it. A "| args &gt; name" pipe binds its immediately-preceding
  sibling, so a reference standing before the handle cannot pipe against it
  where it is; the #5837 tag-in-place path above only matches a reference whose
  preceding sibling is the handle, so it never fires and the reference stays
  expanded ("bar &gt; @"). Relocate it instead: suppress the reference at its
  origin and re-emit it just under the handle tagged "@pipe", the same
  relocate-and-pipe "inline-cactoos" performs for a separated non-recursive
  handle (#5840) — done here because the recursive handle is never inlined and
  its cactus name is stripped before "inline-cactoos" runs. The reference need
  not be the handle's immediate sibling; any applied reference resolving to the
  handle among its preceding siblings folds, mirroring #5840's separated case.

  Suppress the reference at its origin. Match an applied reference (one carrying
  arguments or a name) that resolves to a recursive handle among its following
  siblings ("eo:relocated"); a reference resolving to a different binding still
  prints in place, through the identity template.
  -->
  <xsl:template match="o[contains(@base, $auto-dot) and (o or @name) and eo:relocated(.)]"/>
  <!--
  Re-emit the suppressed reference below the handle. Match the recursive handle,
  copy it, then for each applied reference among its preceding siblings that
  resolves to it emit a "@pipe"-tagged copy; "to-eo-tree" renders the "|"
  because the reference's restored base now equals the preceding sibling's name.
  A reference already carrying "@pipe" is left as is. A handle with no such
  preceding reference (the #5837 reference-below shape) just copies through.
  -->
  <xsl:template match="o[@local and eo:recursive(., @name/string())]">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
    <xsl:for-each select="preceding-sibling::o[contains(@base, $auto-dot) and (o or @name) and eo:resolved-name(@base) = current()/@name and (eo:owned-by(., current()/..))]">
      <xsl:copy>
        <xsl:if test="not(@pipe)">
          <xsl:attribute name="pipe"/>
        </xsl:if>
        <xsl:apply-templates select="node()|@*"/>
      </xsl:copy>
    </xsl:for-each>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
