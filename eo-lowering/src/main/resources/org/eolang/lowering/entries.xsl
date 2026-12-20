<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="entries" version="3.0">
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <!--
  Here we write the entries of the whole build: one object, "l🌵", holding an
  application of every formation that has a body to a symbol for each of its
  voids, so that one run of the calculus over that object folds every
  formation of the world.
  The name of that object carries a slash, which no EO program can write: a
  NAME token ends where a slash starts, so nothing of the build is ever named
  like it, while the calculus reads a slash as an ordinary letter of a label.
  The name is plain ASCII as well, because the stage that runs the calculus
  names the object on the command line, and a locale outside UTF-8 turns
  every other letter there into a question mark.
  The input of this stylesheet is not a program but a manifest, a list of the
  XMIR files of the build as URIs, and every one of them is opened here
  through "document()". The entries are numbered across the whole world and
  not within a file, because by the time the calculus sees them the files are
  one document, and a number is the only name a later stage has for a
  formation. One transformation reads them all, in the order of the manifest,
  and that order is fixed by the caller, so the three files written here come
  out the same on every run.
  A void is filled with a symbol, a "λ" nobody answers, wrapped in the carrier
  the void holds. It is wrapped and never planted bare, because a formation
  holding nothing but a "λ" carries no attribute at all, and the body of the
  formation is going to dispatch on its inputs. So a number arrives as the
  formation of "number" with the symbol where its bytes would be, and every
  attribute the body takes off it dispatches exactly as it would on a literal.
  What a void holds is read off the tables of "eo:infer" and worked out
  nowhere here. The "holds" of the void in "facts.xml" is the annotation of
  the source, true of every caller there will ever be, and it answers first.
  Otherwise the row of the place of the void in "answers.xml" says what the
  copies of the formation hold there, and it answers when, with the
  terminations and the unknowns left out, it names one
  object and nothing else. When it names more, and the least object of the
  row, the one every object bound there decorates, is bytes, a string, a
  number or a tuple, the void holds that object. Otherwise, the void is
  assumed to hold the carrier the most copies bind there, if one of them
  does, and nothing
  when no carrier is named or two of them tie. EO has no types, so a few
  copies may bind another object there, and the atom may be wrong for them;
  that is left to the EO code that binds them. A declared "ρ" holds the formation it is written
  in, the "rho" of the void in "facts.xml", which comes from the locators
  alone and is there even where no copy of the formation counts; its row
  names the same formation. The "ρ" of a formation written as an argument,
  the object it goes into, is never planted (see "eo:voids"). Nothing else
  is read: chasing anything from here would be
  a second, worse copy of a job another module does. A formation gets an
  entry only when every void of it holds a number, a string, a bool, bytes,
  a tuple, a formation whose inputs are exposed through direct aliases,
  a structure with exact primitive member reads, or a callable input.
  A known formation can also be planted up to an unknown or recursive
  field. It needs at least one typed field, and rendering refuses the
  result if the trace observes any opaque field.
  A structured input is planted only along the paths the body reads. A
  direct return can also use an opaque symbol for the object it returns.
  Each symbol names a value to look up on the actual input.
  A callable input, including a void of a lexical parent, has one direct
  application in the body whose arguments have names after dealpha. It is
  planted as a symbolic application, with the original bindings retained
  for rendering.
  An observed void beyond these cases leaves the formation in EO. A declared "ρ" holds
  a copy of the formation it is written in and nothing else, since no
  copy ever binds its "ρ" again, so a "ρ" that holds a formation of the
  build is planted as that formation, applied to what is planted in its
  own voids. A void the body and its referenced definitions cannot reach
  can be filled with an opaque symbol. Leaving it unfilled could let the
  calculus cut a branch that reaches ⊥ and lose it from the atom.
  An entry names its formation by a path the calculus can walk, and the path
  is read off the tree rather than off the locator. An argument written in a
  place keeps the index of that place in its locator, while "eo:dealpha" has
  renamed its "as" after the void it lands in, and a name is a step the
  calculus can take where an index is not. The tables are still asked by the
  locator, since that is what their rows are keyed on.
  A formation gets an entry whatever its body returns, since the atom may
  return the root as the object it is. Every formation left out is
  counted by the reason it is left out for. The row lists the number and
  locator of the entry, followed by its primitive result type when
  inference gives one exact type. Morphing uses that type to decide whether
  it can retry with a stricter loop limit.
  The result type also helps decide whether the formation becomes a stub
  of the table of operations. The stubs go after those of the atoms of
  the library. Without stubs a run folds the whole tree of calls under a
  body into one atom, and the
  atom of "floor" would compute "is-finite" inside it, so every reference
  to a formation that has a stub fires the stub instead: the body of the
  formation moves under "body🌵" in its copy, with a λ named after the
  path beside it, and the stub dataizes the "ρ" and every void of the
  formation once and answers a fresh symbol wrapped in the carrier the
  tables say the body returns. Only a formation whose body the tables say
  is a number, a string, a bool or bytes gets a stub, since a stub answers
  data and nothing else, and only one whose voids all hold such data, since
  a tuple is three voids no one dataization carries. Nor does a formation
  that holds an attribute of its own beside its voids, its body, its
  helpers and its tests get a stub, since its answer would stand where the
  copy stood and know nothing of that attribute. The formation
  must stand right inside formations, so that the atom of a caller reaches
  it by its names at run time, and its λ must be spelled with letters,
  digits and underscores only, and by no other formation. The entry of a
  formation that has a stub takes "body🌵" off the planted object, so that
  its own body is still spelled out in its own protocol. A helper the
  parser lifted out of the body, such as a constant, stands in the copy
  beside "body🌵" under a name that starts with "a🌵", and phino would take
  it for an attribute of the formation's own, which keeps the λ from
  firing, so the copy gives that name a trailing 🌵, the way phino marks a
  name no program spells, and so does every reference to it.
  The "ρ" of a nested formation is a void like the others, but it cannot be
  bound by name: XMIR has no "as" of "ρ". So a formation whose "ρ" is filled
  is written as a dispatch off the planted object, "⟨𝜎5⟩.minus(…)" rather than
  "Φ.number.minus(…)", which binds the same thing the way the calculus does.
  Next to the entries stands "throw", which every "T" of the copies is a
  copy of by now. Its λ is in no table of operations, so the calculus
  stops there, with the message the copy was given still in its protocol.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <!--
  The directory with the tables of "eo:infer", as a URI. The stage that
  runs this stylesheet has made sure "facts.xml" and "answers.xml" are
  there, so the tables are opened and never asked about.
  -->
  <xsl:param name="inference" as="xs:string" select="''"/>
  <xsl:variable name="eo:tables" as="xs:string" select="if (ends-with($inference, '/')) then $inference else concat($inference, '/')"/>
  <xsl:variable name="eo:facts" as="document-node()" select="document(concat($eo:tables, 'facts.xml'))"/>
  <xsl:variable name="eo:answers" as="document-node()" select="document(concat($eo:tables, 'answers.xml'))"/>
  <xsl:key name="eo:written" match="o[@loc]" use="@loc"/>
  <xsl:key name="eo:argument" match="calls/call/arg" use="@loc"/>
  <xsl:key name="eo:read" match="reads/read" use="@id"/>
  <xsl:include href="/org/eolang/lowering/_returns.xsl"/>
  <xsl:include href="/org/eolang/lowering/_branching.xsl"/>
  <xsl:include href="/org/eolang/lowering/_receivers.xsl"/>
  <!-- A source that holds a formation with a stub is copied again, with the stub in it. -->
  <xsl:mode name="eo:stubbing" on-no-match="shallow-copy"/>
  <!-- The sources of the build, in the order of the manifest. -->
  <xsl:variable name="eo:sources" as="element(source)*" select="/sources/source"/>
  <!--
  Every formation of the build that deserves an entry, in the order of the
  manifest and, inside a file, in document order. That order is the
  numbering, and it is why the manifest is sorted before it arrives.
  -->
  <xsl:variable name="eo:formations" as="element(o)*" select="for $s in $eo:sources return document($s)//o[eo:formation(.)][eo:reason(.) = '']"/>
  <!-- The reason why each of the other formations of the build is left out. -->
  <xsl:variable name="eo:reasons" as="xs:string*" select="for $s in $eo:sources return document($s)//o[eo:formation(.)]/eo:reason(.)[. != '']"/>
  <!-- The λ of every formation that may have a stub, so that a λ two of them ask for is given to neither. -->
  <xsl:variable name="eo:lambdas" as="xs:string*" select="$eo:formations ! eo:lambda(.)"/>
  <xsl:variable name="eo:declared-lambdas" as="xs:string*" select="distinct-values(($eo:lambdas, $eo:sources ! document(.)//o[@name = 'λ']/normalize-space(.)))"/>
  <!--
  Whether this object is a formation: it copies nothing and it is not data
  or a "λ", which are the other objects of XMIR that copy nothing and that
  hold a text.
  -->
  <xsl:function name="eo:formation" as="xs:boolean">
    <xsl:param name="o" as="element(o)"/>
    <xsl:sequence select="empty($o/@base) and normalize-space(string-join($o/text(), '')) = ''"/>
  </xsl:function>
  <!--
  Why this formation gets no entry, or an empty string when it gets one.
  An atom has a "λ" of its own, and a package object has no "φ", so
  neither has a body to compute. A formation under an argument that still
  goes by its place is out too: "eo:dealpha" found no void to name that
  argument after, and the calculus has no step to a place, so there is no
  path to walk to the formation. A formation with a void that cannot be
  planted is out as well, for the reasons given at the top.
  -->
  <xsl:function name="eo:reason" as="xs:string">
    <xsl:param name="o" as="element(o)"/>
    <xsl:sequence select="if (eo:path($o) = ('Φ.true', 'Φ.false')) then 'canonical' else if (exists($o/o[@name = 'λ'])) then 'atom' else if (empty($o/o[@name = 'φ'][not(@base = '∅')])) then 'bodiless' else if (not(eo:walkable(eo:path($o)))) then 'placed' else if (empty(eo:direct($o)) and (some $v in eo:voids($o) satisfies not(eo:plantable(eo:holds(string($o/@loc), string($v/@name)), string($v/@name)) or exists(eo:callable($v)) or exists(eo:members($v)) or eo:unused-argument($v) or ($v/@name = 'ρ' and exists(eo:unused($o))) or exists(eo:partial($v))))) then 'opaque' else ''"/>
  </xsl:function>
  <!--
  The voids of a formation that its entry fills: all of them but the "ρ"
  of an argument, which the path binds on the way to the formation.
  -->
  <xsl:function name="eo:voids" as="element(o)*">
    <xsl:param name="o" as="element(o)"/>
    <xsl:sequence select="$o/o[@base = '∅'][not(@name = 'ρ' and exists($o/parent::o/@base))]"/>
  </xsl:function>
  <!--
  The path the calculus walks to reach an object, one step per ancestor: the
  name an object is bound under, which for an argument is its "as" and for
  the receiver of a dispatch is "ρ", behind the whole locator of the
  outermost object, package and all. The path and the locator differ only
  where an argument was renamed.
  -->
  <xsl:function name="eo:path" as="xs:string">
    <xsl:param name="o" as="element(o)"/>
    <xsl:sequence select="if ($o/parent::o) then concat(eo:path($o/parent::o), '.', (if ($o/@as) then string($o/@as) else if ($o/@name) then string($o/@name) else 'ρ')) else string($o/@loc)"/>
  </xsl:function>
  <!--
  The path the calculus walks to reach an object once the stubs are in the
  world: the same path, but through "body🌵" wherever it takes the "φ" of a
  formation that has a stub, since that is where the body stands then, and
  through the name with a trailing 🌵 wherever it takes a helper of such
  a formation.
  -->
  <xsl:function name="eo:walk" as="xs:string">
    <xsl:param name="o" as="element(o)"/>
    <xsl:sequence select="if ($o/parent::o) then concat(eo:walk($o/parent::o), '.', (if ($o/@as) then string($o/@as) else if ($o/@name = 'φ' and eo:stubbed($o/parent::o)) then 'body🌵' else if (starts-with($o/@name, 'a🌵') and eo:formation($o/parent::o) and eo:stubbed($o/parent::o)) then $o/@name || '🌵' else if ($o/@name) then string($o/@name) else 'ρ')) else string($o/@loc)"/>
  </xsl:function>
  <!-- Whether every step of a path is a name, with no place left in it. -->
  <xsl:function name="eo:walkable" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="not(matches($path, '\.α[0-9]+(\.|$)'))"/>
  </xsl:function>
  <!--
  What the named void of the formation with this locator holds, declared,
  the formation a declared "ρ" is written in, the one object the answers
  name, the least object of the void when it is "bytes", "string", "number"
  or "tuple", since every object bound there can be seen as that object, or
  the carrier the most copies bind there, with the trailing "?" of a maybe-⊥
  annotation dropped, or an empty string where the tables say nothing.
  -->
  <xsl:function name="eo:holds" as="xs:string">
    <xsl:param name="loc" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="void" as="element(attr)?" select="key('eo:type', $loc, $eo:facts)[1]/attr[@name = $name][@void = 'true'][1]"/>
    <xsl:variable name="row" as="element()*" select="key('eo:row', concat($loc, '.', $name), $eo:answers)"/>
    <xsl:sequence select="replace(string(($void/@holds, if ($name = 'ρ') then $void/@rho else (eo:one(eo:labels($row)), $row/least/@loc[. = ('Φ.bytes', 'Φ.string', 'Φ.number', 'Φ.tuple')], eo:most($row)))[1]), '\?$', '')"/>
  </xsl:function>
  <!--
  The object of the carrier the most copies bind at the place of this row,
  or nothing when no carrier is named there, or two carriers are bound by
  as many copies. A label right under the row is said by every copy, and
  one inside a "set" by the copies of that set.
  -->
  <xsl:function name="eo:most" as="xs:string?">
    <xsl:param name="row" as="element()*"/>
    <xsl:variable name="named" as="xs:string*" select="eo:labels($row)/self::is/@loc ! string(.)"/>
    <xsl:variable name="carriers" as="xs:string*" select="distinct-values($named ! eo:carrier(.))[. != '']"/>
    <xsl:variable name="copies" as="xs:double*" select="for $carrier in $carriers return sum(($row[./is[eo:carrier(@loc) = $carrier]]/@copies, $row/set[./is[eo:carrier(@loc) = $carrier]]/@copies))"/>
    <xsl:variable name="top" as="xs:integer*" select="if (exists($copies)) then index-of($copies, max($copies)) else ()"/>
    <xsl:sequence select="if (count($top) = 1) then $named[eo:carrier(.) = $carriers[$top]][1] else ()"/>
  </xsl:function>
  <!--
  The object these labels name, when they name one object and nothing
  else, neither another object, nor a datum, nor a place the engine cannot
  tell.
  -->
  <xsl:function name="eo:one" as="xs:string?">
    <xsl:param name="labels" as="element()*"/>
    <xsl:variable name="kinds" as="xs:string*" select="distinct-values($labels ! (if (self::is) then string(@loc) else local-name()))"/>
    <xsl:sequence select="if (count($kinds) = 1 and exists($labels/self::is)) then $kinds else ()"/>
  </xsl:function>
  <!--
  The carrier of what a void holds: one of the five kinds of data the
  renderer can declare in Java, or an empty string for any other object and
  where the tables say nothing at all. A type is taken by its head, the
  name before its brackets.
  -->
  <xsl:function name="eo:carrier" as="xs:string">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:variable name="head" as="xs:string" select="eo:head($holds)"/>
    <xsl:sequence select="if ($head = 'Φ.number') then 'number' else if ($head = 'Φ.string') then 'string' else if ($head = 'Φ.bytes') then 'bytes' else if ($head = ('Φ.bool', 'Φ.true', 'Φ.false')) then 'bool' else if ($head = 'Φ.tuple') then 'tuple' else ''"/>
  </xsl:function>
  <!--
  The carrier the body of the formation with this locator returns, as the
  tables say, or an empty string where they say nothing, name an object
  that is no carrier, or name more than one.
  -->
  <xsl:function name="eo:answer" as="xs:string">
    <xsl:param name="loc" as="xs:string"/>
    <xsl:variable name="carriers" as="xs:string*" select="distinct-values(eo:returns($loc) ! eo:carrier(.))"/>
    <xsl:sequence select="if (count($carriers) = 1 and $carriers = ('number', 'string', 'bytes', 'bool')) then $carriers else ''"/>
  </xsl:function>
  <!--
  The λ a stub about this formation would be named after, or an empty
  string when the formation can have no stub: its path with every dot and
  dash turned into an underscore, since a λ is spelled with a capital
  letter first and lowercase letters, digits and underscores after it.
  A formation that holds an attribute of its own beside its voids, its
  body, the helpers the parser lifted out and its tests can have no stub,
  since firing the stub puts its answer where the copy stood, and that
  answer is data that knows nothing of such an attribute: "i16" holds
  "as-number", and "as-number" taken off a fired "i16" would be taken off
  its bytes.
  -->
  <xsl:function name="eo:lambda" as="xs:string">
    <xsl:param name="o" as="element(o)"/>
    <xsl:variable name="loc" as="xs:string" select="string($o/@loc)"/>
    <xsl:variable name="lambda" as="xs:string" select="concat('L_', replace(substring-after(eo:path($o), 'Φ.'), '[.\-]', '_'))"/>
    <xsl:sequence select="if (matches($lambda, '^L_[a-z0-9_]+$') and empty($o/ancestor-or-self::o[@base or @name = 'φ']) and empty($o/o[@name][not(@base = '∅' or @name = 'φ' or starts-with(@name, 'a🌵') or starts-with(@name, 'p🌵'))]) and eo:answer($loc) != '' and (every $v in eo:voids($o) satisfies eo:carrier(eo:holds($loc, string($v/@name))) = ('number', 'string', 'bytes', 'bool'))) then $lambda else ''"/>
  </xsl:function>
  <!-- Whether this formation has a stub: it may have one, and no other formation asks for its λ. -->
  <xsl:function name="eo:stubbed" as="xs:boolean">
    <xsl:param name="o" as="element(o)"/>
    <xsl:variable name="lambda" as="xs:string" select="if (eo:formation($o) and eo:reason($o) = '') then eo:lambda($o) else ''"/>
    <xsl:sequence select="$lambda != '' and count($eo:lambdas[. = $lambda]) = 1"/>
  </xsl:function>
  <!-- The answer of a stub, as the library shapes the carrier it is wrapped in: a fresh symbol where the bytes of a literal would be. -->
  <xsl:function name="eo:shape" as="xs:string">
    <xsl:param name="carrier" as="xs:string"/>
    <xsl:sequence select="map {'number': 'Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ ) )', 'string': 'Φ.string( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ ) )', 'bytes': 'Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )', 'bool': '⟦ φ ↦ Φ.bool( v🌵fork ↦ ⟦ λ ⤍ L_fork, v🌵left ↦ ∅, v🌵right ↦ ∅, site🌵 ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.v🌵left, right🌵 ↦ ξ.v🌵right ⟧ ) ⟧'}($carrier)"/>
  </xsl:function>
  <!--
  Whether a void holds a carrier or a formation whose voids can all be
  planted. An inferred type can refer to itself, so one chain of inputs
  must not visit the same formation twice.
  -->
  <xsl:function name="eo:plantable" as="xs:boolean">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:plantable($holds, $path, ())"/>
  </xsl:function>
  <xsl:function name="eo:plantable" as="xs:boolean">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:variable name="carrier" select="eo:carrier($holds)"/>
    <xsl:variable name="formation" select="eo:held($holds, $path) except $seen"/>
    <xsl:sequence select="if ($carrier = 'tuple') then exists(eo:tuple())
      else $carrier != '' or exists($formation) and
      (every $void in eo:voids($formation) satisfies
        eo:plantable(eo:holds($holds, string($void/@name)), $path || '.' || $void/@name, ($seen, $formation)))"/>
  </xsl:function>
  <!-- The tuple interface exposes each stored field through one direct alias. -->
  <xsl:function name="eo:tuple" as="element(field)*" cache="yes">
    <xsl:variable name="tuple" select="($eo:sources ! key('eo:written', 'Φ.tuple', document(.)))[eo:formation(.)]"/>
    <xsl:variable name="voids" select="$tuple/o[@base = '∅'][@name != 'ρ']"/>
    <xsl:variable name="names" select="('length', 'head', 'tail')"/>
    <xsl:variable name="fields" as="element(field)*">
      <xsl:for-each select="$names">
        <xsl:variable name="alias" select="."/>
        <xsl:variable name="void" select="$voids[eo:aliases(.., @name) = $alias]"/>
        <xsl:if test="count($void) = 1">
          <field as="{$void/@name}" name="{$alias}"/>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="$fields[count($tuple) = 1 and count($tuple/o[@base = '∅']) = count($names) and count(distinct-values($fields/@as)) = count($names)]"/>
  </xsl:function>
  <!--
  A callable void can be planted when the body applies it at a single site.
  This keeps two distinct calls from sharing the same symbolic application.
  Dealpha supplies names for positional arguments which inference resolves.
  The facts keep the original argument positions for rendering.
  -->
  <xsl:function name="eo:callable" as="xs:string*" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:if test="$void/@name != 'ρ'">
      <xsl:variable name="base" select="'ξ.' || $void/@name"/>
      <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
      <xsl:variable name="use" select="($void/..//o[starts-with(@base, 'ξ.')][tokenize(@base, '\.') = $void/@name])[last() = 1]"/>
      <xsl:if test="$use/@base = $base and ($use/ancestor-or-self::o intersect $body) and $use/ancestor::o[eo:formation(.)][1] is $void/..">
        <xsl:sequence select="eo:application($use)"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:application" as="xs:string*">
    <xsl:param name="use" as="element(o)?"/>
    <xsl:variable name="bindings" select="$use/o ! eo:binding(.)"/>
    <xsl:sequence select="$bindings[count($bindings) = count($use/o) and (every $binding in $bindings satisfies starts-with($binding, 'v🌵'))]"/>
  </xsl:function>
  <xsl:function name="eo:binding" as="xs:string?">
    <xsl:param name="argument" as="element(o)"/>
    <xsl:sequence select="key('eo:argument', $argument/@loc, $eo:facts)[1] ! ($argument/@as || ':' || @n)"/>
  </xsl:function>
  <!--
  A body that returns one input or member needs no mock of its parent.
  Plant the entire returned object as a symbol and keep the original lookup.
  -->
  <xsl:function name="eo:direct" as="xs:string?" cache="yes">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:variable name="path" select="$formation/o[@name = 'φ'][empty(o)]/@base[starts-with(., 'ξ.')] ! substring-after(., 'ξ.')"/>
    <xsl:variable name="parts" select="tokenize($path, '\.')"/>
    <xsl:variable name="voids" select="eo:voids($formation)"/>
    <xsl:variable name="root" select="$voids[@name = $parts[1]][1]"/>
    <xsl:variable name="holds" select="eo:holds(string($formation/@loc), string($parts[1]))"/>
    <xsl:variable name="member" select="tokenize(replace($path, '^(ρ\.)+', ''), '\.')"/>
    <xsl:if test="exists($root) and empty($member[. = ('ρ', 'φ', 'λ')]) and
      ((some $void in $voids satisfies not(eo:plantable(eo:holds(string($formation/@loc), string($void/@name)), string($void/@name)))) or
        (eo:carrier($holds) = '' and (count($parts) = 1 or exists(eo:members($root)))))">
      <xsl:sequence select="$path"/>
    </xsl:if>
  </xsl:function>
  <!--
  The paths read off a complex input. Only direct uses in its own body
  are represented. Distinct paths avoid sharing independent reads or
  using a fabricated object both as a value and as a container.
  -->
  <xsl:function name="eo:members" as="element(member)*" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:if test="$void/@name != 'ρ'">
      <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
      <xsl:variable name="base" select="'ξ.' || $void/@name"/>
      <xsl:variable name="uses" select="$void/..//o[starts-with(@base, 'ξ.')][tokenize(@base, '\.') = $void/@name]"/>
      <xsl:variable name="members" select="$uses[starts-with(@base, $base || '.')][ancestor-or-self::o intersect $body][ancestor::o[eo:formation(.)][1] is $void/..] ! eo:member(.)"/>
      <xsl:variable name="paths" select="$members/@path ! string(.)"/>
      <xsl:if test="count($uses) = count(distinct-values($paths)) and (every $path in $paths satisfies not(some $other in $paths satisfies starts-with($other, $path || '.')))">
        <xsl:sequence select="$members"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- The type of a read, or of the receiver when the expression applies a method. -->
  <xsl:function name="eo:member" as="element(member)?">
    <xsl:param name="use" as="element(o)"/>
    <xsl:variable name="read" select="key('eo:read', $use/@loc, $eo:facts)[1]"/>
    <xsl:variable name="path" select="substring-after($use/@base, 'ξ.')"/>
    <xsl:variable name="receiver" select="if ($use/o) then replace($path, '\.[^.]+$', '') else $path"/>
    <xsl:variable name="parts" select="tokenize($receiver, '\.')"/>
    <xsl:variable name="at" select="if ($use/o) then $read/@of else $read/@id"/>
    <xsl:variable name="type" select="eo:exact(string($at))"/>
    <xsl:variable name="row" select="key('eo:row', $at, $eo:answers)"/>
    <xsl:if test="count($parts) gt 1 and empty($parts[. = ('ρ', 'φ', 'λ')]) and key('eo:read', $at, $eo:facts)/@name = $parts[last()] and eo:carrier(string($type)) = ('number', 'string', 'bytes', 'bool') and empty($row/(terminator | set/terminator))">
      <member path="{$receiver}" type="{$type}"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:structure" as="element(plant)">
    <xsl:param name="members" as="element(member)+"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="leaf" select="$members[@path = $path]"/>
    <xsl:choose>
      <xsl:when test="exists($leaf/@type)">
        <xsl:sequence select="eo:plant(string($leaf/@type), $path)"/>
      </xsl:when>
      <xsl:otherwise>
        <plant carrier="structure">
          <xsl:for-each-group select="$members" group-by="substring-before(substring-after(@path, $path || '.') || '.', '.')">
            <field name="{current-grouping-key()}">
              <xsl:sequence select="eo:structure(current-group(), $path || '.' || current-grouping-key())"/>
            </field>
          </xsl:for-each-group>
        </plant>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:held" as="element(o)?" cache="yes">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:held($holds, $path, false())"/>
  </xsl:function>
  <xsl:function name="eo:held" as="element(o)?" cache="yes">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="partial" as="xs:boolean"/>
    <xsl:variable name="parent" select="tokenize($path, '\.')[last()] = 'ρ'"/>
    <xsl:if test="$holds != '' and eo:carrier($holds) = ''">
      <xsl:sequence select="($eo:sources ! key('eo:written', $holds, document(.)))[eo:formation(.)]
        [$parent or (eo:walkable(eo:path(.)) and (eo:accessible(.) or ($partial and exists(eo:voids(.)[@name != 'ρ'][eo:access(.., @name)]))))][1]"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:accessible" as="xs:boolean" cache="yes">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:variable name="voids" select="eo:voids($formation)[@name != 'ρ']"/>
    <xsl:sequence select="exists($voids) and
      (every $void in $voids satisfies exists(eo:access($formation, $void/@name)))"/>
  </xsl:function>
  <xsl:function name="eo:access" as="attribute()?">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:param name="name" as="attribute()"/>
    <xsl:variable name="aliases" select="eo:aliases($formation, $name)[not(. = ('ρ', 'λ'))]"/>
    <xsl:sequence select="($aliases[. != 'φ'], $aliases)[1]"/>
  </xsl:function>
  <!--
  The plan for one void: what is planted in it and which symbols that
  planting spends, or nothing when it cannot be planted. A carrier is
  planted as the library shapes that datum, and a tuple as its three
  voids. The symbols of a tuple are reached through "length", "head" and
  "tail", the attributes that give those voids to a reader outside the
  tuple, such as an atom. A declared "ρ" that holds a formation of the
  build is planted as that formation, the way its own entry would be:
  a dispatch off what is planted in its "ρ", when it declares one, with
  what is planted in its other voids, which are reached through this "ρ".
  An unsupported void the entry cannot reach is filled with an opaque
  symbol the renderer checks for accidental use.
  -->
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="eo:plant($holds, $path, ())"/>
  </xsl:function>
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="unused" as="element(o)*"/>
    <xsl:sequence select="eo:plant($holds, $path, $unused, (), ())"/>
  </xsl:function>
  <!--
  Opaque fields only help when the mock also supplies usable data.
  An entry with a partial parent needs a lexical read of a planted field
  or a symbolic application.
  -->
  <xsl:function name="eo:partial" as="element(plant)?" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:variable name="name" select="string($void/@name)"/>
    <xsl:variable name="body" select="$void/../o[@name = 'φ']"/>
    <xsl:variable name="plant" select="eo:plant(eo:holds(string($void/../@loc), $name), $name, (), (), $body)"/>
    <xsl:variable name="fields" select="$plant/descendant-or-self::plant[@carrier = 'formation']/arg[plant//sym[@carrier = ('number', 'string', 'bytes', 'bool')]]/@loc"/>
    <xsl:sequence select="$plant[exists(.//sym[@carrier = 'callable']) or (exists($fields) and ($name != 'ρ' or eo:dependencies($body)/@loc = $fields))]"/>
  </xsl:function>
  <xsl:function name="eo:plant" as="element()?">
    <xsl:param name="holds" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="unused" as="element(o)*"/>
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:param name="body" as="element(o)?"/>
    <xsl:variable name="partial" select="exists($body)"/>
    <xsl:variable name="carrier" as="xs:string" select="eo:carrier($holds)"/>
    <xsl:variable name="formation" as="element(o)?" select="eo:held($holds, $path, $partial) except $seen"/>
    <xsl:choose>
      <xsl:when test="exists($formation) and ($partial or eo:plantable($holds, $path) or exists($unused))">
        <xsl:variable name="voids" as="element(o)*" select="eo:voids($formation)"/>
        <xsl:variable name="receiver" as="element()?" select="$voids[@name = 'ρ'] ! eo:plant(eo:holds($holds, 'ρ'), $path || '.ρ', $unused, ($seen, $formation), $body)"/>
        <xsl:if test="empty($voids[@name = 'ρ']) or exists($receiver)">
          <plant carrier="formation" loc="{$holds}" input="{$path}">
            <xsl:if test="$partial">
              <xsl:attribute name="partial"/>
            </xsl:if>
            <xsl:if test="exists($receiver)">
              <receiver>
                <xsl:sequence select="$receiver"/>
              </receiver>
            </xsl:if>
            <xsl:for-each select="$voids[not(@name = 'ρ')]">
              <xsl:variable name="parent" select="tokenize($path, '\.')[last()] = 'ρ'"/>
              <xsl:variable name="field" select="@name[not($parent) or . = eo:payload($formation)]"/>
              <xsl:variable name="alias" select="($field ! eo:access($formation, .))[not($parent and . = 'φ')]"/>
              <xsl:variable name="plant" select="if ((. intersect $unused) or ($partial and not($parent) and empty($alias))) then () else eo:plant(eo:holds($holds, string(@name)), $path || '.' || ($alias, @name)[1], (), ($seen, $formation), $body)"/>
              <arg name="{@name}" loc="{@loc}">
                <xsl:choose>
                  <xsl:when test="exists($plant)">
                    <xsl:sequence select="$plant"/>
                  </xsl:when>
                  <xsl:when test="$partial and matches($path, '^ρ(\.ρ)*$') and exists(eo:parent-call($body, ., $path || '.' || @name))">
                    <xsl:sequence select="eo:parent-call($body, ., $path || '.' || @name)"/>
                  </xsl:when>
                  <xsl:when test="$partial or (. intersect $unused)">
                    <plant carrier="unused">
                      <sym path="{$path}.{@name}" carrier="unused"/>
                    </plant>
                  </xsl:when>
                </xsl:choose>
              </arg>
            </xsl:for-each>
          </plant>
        </xsl:if>
      </xsl:when>
      <xsl:when test="$carrier = ('number', 'string', 'bytes', 'bool')">
        <plant carrier="{$carrier}">
          <sym path="{$path}" carrier="{$carrier}"/>
        </plant>
      </xsl:when>
      <xsl:when test="$carrier = 'tuple'">
        <xsl:if test="exists(eo:tuple())">
          <plant carrier="tuple" base="Φ.tuple">
            <xsl:for-each select="eo:tuple()">
              <xsl:variable name="type" select="map {'length': 'number', 'head': 'object', 'tail': 'tuple'}(string(@name))"/>
              <arg name="{@as}">
                <plant carrier="{if ($type = 'number') then $type else 'object'}">
                  <sym path="{$path}.{@name}" carrier="{$type}"/>
                </plant>
              </arg>
            </xsl:for-each>
          </plant>
        </xsl:if>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  A parent can store a callable input as well. Its application must
  still have a single known site in the entry body itself.
  -->
  <xsl:function name="eo:parent-call" as="element(plant)?" cache="yes">
    <xsl:param name="body" as="element(o)?"/>
    <xsl:param name="void" as="element(o)"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="uses" select="eo:dependencies($body)/descendant-or-self::o[starts-with(@base, 'ξ.')][eo:definition(.) is $void]"/>
    <xsl:if test="count($uses) = 1 and $uses/@base = ('ξ.' || $path) and ($uses/ancestor-or-self::o intersect $body) and $uses/ancestor::o[eo:formation(.)][1] is $body/..">
      <xsl:sequence select="eo:closure($path, eo:application($uses))"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:closure" as="element(plant)?">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="bindings" as="xs:string*"/>
    <xsl:if test="exists($bindings)">
      <plant carrier="callable">
        <sym path="{$path}" carrier="callable"/>
        <xsl:for-each select="$bindings">
          <parameter name="{substring-before(., ':')}" binding="{.}"/>
        </xsl:for-each>
      </plant>
    </xsl:if>
  </xsl:function>
  <!--
  A symbol by itself has no voids to bind. Dispatch a local call on a
  symbol for the owner, so the protocol keeps the whole application.
  For a receiver reached through two ρ attributes, read both from the
  real object before asking it for any member.
  -->
  <xsl:mode name="eo:project" on-no-match="shallow-copy"/>
  <xsl:template match="o[o[@as]]/@base[matches(., '^ξ\.[^.]+$')]" mode="eo:project">
    <xsl:attribute name="base" select="concat('ξ.self🌵.', substring-after(., 'ξ.'))"/>
  </xsl:template>
  <xsl:template match="o/@base[starts-with(., 'ξ.ρ.ρ.')]" mode="eo:project">
    <xsl:attribute name="base" select="concat('ξ.outer🌵.', substring-after(., 'ξ.ρ.ρ.'))"/>
  </xsl:template>
  <xsl:template match="o[@as][not(@base)][o]" mode="eo:project">
    <xsl:variable name="body" select="ancestor::o[@name = 'φ'][1]"/>
    <o as="{@as}" base="ξ.arg🌵{index-of(eo:lifted($body)/@loc, @loc)}"/>
  </xsl:template>
  <!--
  Whether the body should run with its local attributes as symbols.
  A direct reference to a formation with a void besides "ρ" returns
  that formation as it is. Dataizing it would use ⊥ for the argument
  its caller has yet to supply.
  A call on a member of the receiver can have several targets even
  within one copy. Leave that dispatch to the actual receiver instead
  of expanding every way of computing the member.
  A helper of a branching recursion can keep a single recursive call
  on its planted inputs. Separate the calls when there are several or
  when the helper needs the receiver of its receiver. A nested argument
  with its own "ξ" stays intact under the name the patch will give it.
  -->
  <xsl:function name="eo:projected" as="xs:boolean">
    <xsl:param name="body" as="element(o)"/>
    <xsl:param name="held" as="xs:string"/>
    <xsl:variable name="open" select="$body/../o[concat('ξ.', @name) = $body[empty(o)]/@base][eo:formation(.)][o[@base = '∅'][@name != 'ρ']]"/>
    <xsl:variable name="calls" select="$body/descendant-or-self::o[not(@as)][o[@as]][matches(@base, '^ξ\.ρ\.[^.]+\.[^.]+$')]"/>
    <xsl:variable name="targets" select="$calls/@base ! concat($held, '.', tokenize(., '\.')[3])"/>
    <xsl:variable name="dynamic" select="empty($body//o[not(@base)][o]) and exists(key('eo:row', $targets, $eo:answers)/is[2])"/>
    <xsl:variable name="recursions" select="eo:recursions($body/..)"/>
    <xsl:variable name="outer" select="$body/descendant-or-self::o[starts-with(@base, 'ξ.ρ.ρ.')]"/>
    <xsl:variable name="nested" select="exists($recursions) and (exists($recursions[2]) or exists($outer)) and exists($body/../ancestor::o[eo:branching(.)])"/>
    <xsl:sequence select="exists($open) or $dynamic or eo:branching($body/..) or $nested or exists(eo:lifted($body))"/>
  </xsl:function>
  <!--
  The plan of the whole build, one entry per formation, before a single
  symbol is numbered. The symbols are numbered afterwards by where they stand
  in this tree, which is why the planting is worked out once and written down
  rather than worked out again for each of the three files.
  -->
  <xsl:variable name="eo:plan" as="element(plan)">
    <plan>
      <xsl:for-each select="$eo:formations">
        <xsl:variable name="loc" as="xs:string" select="string(@loc)"/>
        <xsl:variable name="path" as="xs:string" select="eo:walk(.)"/>
        <xsl:variable name="voids" as="element(o)*" select="eo:voids(.)"/>
        <xsl:variable name="held" as="xs:string" select="if (exists($voids[@name = 'ρ'])) then eo:holds($loc, 'ρ') else ''"/>
        <xsl:variable name="body" select="o[@name = 'φ']"/>
        <xsl:variable name="returned" select="eo:direct(.)"/>
        <xsl:variable name="unused" select="eo:unused(.)"/>
        <xsl:variable name="parent" select="if ($held = '') then () else eo:plant($held, 'ρ', $unused)"/>
        <xsl:variable name="partial" select="if ($held = '' or exists($parent)) then () else $voids[@name = 'ρ'] ! eo:partial(.)"/>
        <xsl:variable name="args" as="element(arg)*">
          <xsl:for-each select="$voids[not(@name = 'ρ')][empty($returned)]">
            <arg name="{@name}">
              <xsl:variable name="plant" select="eo:plant(eo:holds($loc, string(@name)), string(@name))"/>
              <xsl:variable name="members" select="eo:members(.)"/>
              <xsl:choose>
                <xsl:when test="exists($members) and (empty($plant) or ($plant/@carrier = 'tuple' and exists($members[matches(@path, '\..+\.')])))">
                  <xsl:sequence select="eo:structure($members, string(@name))"/>
                </xsl:when>
                <xsl:when test="exists($plant)">
                  <xsl:sequence select="$plant"/>
                </xsl:when>
                <xsl:when test="not(eo:unused-argument(.)) and empty(eo:callable(.)) and exists(eo:partial(.))">
                  <xsl:sequence select="eo:partial(.)"/>
                </xsl:when>
                <xsl:when test="empty(eo:callable(.))">
                  <plant carrier="unused">
                    <sym path="{@name}" carrier="unused"/>
                  </plant>
                </xsl:when>
                <xsl:otherwise>
                  <xsl:sequence select="eo:closure(string(@name), eo:callable(.))"/>
                </xsl:otherwise>
              </xsl:choose>
            </arg>
          </xsl:for-each>
        </xsl:variable>
        <entry n="{position()}" loc="{$loc}" path="{$path}" base="{if ($held = '') then $path else concat('.', tokenize($path, '\.')[last()])}" λ="{if (eo:stubbed(.)) then eo:lambda(.) else ''}" answer="{eo:answer($loc)}">
          <xsl:choose>
            <xsl:when test="exists($returned)">
              <o name="φ" base="ξ.result🌵"/>
              <sym name="result🌵" carrier="attribute" path="{$returned}"/>
            </xsl:when>
            <xsl:when test="empty(($unused, $partial, $args/plant[@carrier = ('callable', 'structure')], $args//plant[@carrier = 'unused'])) and not(eo:stubbed(.)) and eo:projected($body, $held)">
              <xsl:variable name="project" as="element(o)">
                <xsl:apply-templates select="$body" mode="eo:project"/>
              </xsl:variable>
              <xsl:sequence select="$project"/>
              <xsl:for-each select="distinct-values($project/descendant-or-self::o/@base[starts-with(., 'ξ.')] ! tokenize(., '\.')[2])">
                <sym name="{.}" carrier="attribute">
                  <xsl:attribute name="path" select="if (. = 'self🌵') then '' else if (. = 'outer🌵') then 'ρ.ρ' else ."/>
                </sym>
              </xsl:for-each>
            </xsl:when>
            <xsl:otherwise>
              <xsl:if test="$held != ''">
                <receiver>
                  <xsl:sequence select="($parent, $partial)"/>
                </receiver>
              </xsl:if>
              <xsl:sequence select="$args"/>
            </xsl:otherwise>
          </xsl:choose>
        </entry>
      </xsl:for-each>
    </plan>
  </xsl:variable>
  <!--
  The identity of every symbol of the plan, in the order they stand there.
  The place a symbol takes in this list is its number across the whole world,
  and phino mints its own after the highest one it finds, so a void symbol
  and a minted one are never spelled alike.
  -->
  <xsl:variable name="eo:symbols" as="xs:string*" select="for $s in $eo:plan//sym return generate-id($s)"/>
  <xsl:function name="eo:callable-lambda" as="xs:string" cache="yes">
    <xsl:param name="plant" as="element(plant)"/>
    <xsl:variable name="base" select="'L_lowering_apply_' || index-of($eo:symbols, generate-id($plant/sym))"/>
    <xsl:sequence select="if ($base = $eo:declared-lambdas) then ((1 to count($eo:declared-lambdas)) ! ($base || '_' || .))[not(. = $eo:declared-lambdas)][1] else $base"/>
  </xsl:function>
  <!--
  The files, in one document, since one reading of the build has to
  answer for all of them: the XMIR of the entries, the table of the symbols,
  the table of the formations behind the numbers, the table of the stubs,
  the stubs themselves as the table of operations lists them, and every
  source that holds a formation with a stub, copied again with the stub in
  it, under the URI the manifest gave it.
  -->
  <xsl:template match="/">
    <planted entries="{count($eo:plan/entry)}" symbols="{count($eo:plan//sym)}" stubs="{count($eo:plan/entry[@λ != ''])}" atom="{count($eo:reasons[. = 'atom'])}" bodiless="{count($eo:reasons[. = 'bodiless'])}" placed="{count($eo:reasons[. = 'placed'])}" opaque="{count($eo:reasons[. = 'opaque'])}">
      <object author="eo-lowering">
        <o name="l🌵">
          <o name="throw">
            <o base="∅" name="x"/>
            <o name="λ">L_throw</o>
          </o>
          <xsl:apply-templates select="$eo:plan/entry" mode="eo:xmir"/>
        </o>
      </object>
      <voids>
        <xsl:for-each select="$eo:plan//sym">
          <xsl:variable name="key" select="if (@carrier = 'callable') then eo:callable-lambda(..) else '𝜎' || position()"/>
          <xsl:value-of select="string-join(($key, ancestor::entry/@n, @path, @carrier, ../parameter/@binding), '&#9;') || '&#10;'"/>
        </xsl:for-each>
      </voids>
      <entries>
        <xsl:for-each select="$eo:plan/entry">
          <xsl:variable name="type" select="eo:exact(concat(@loc, '.φ'))"/>
          <xsl:value-of select="string-join((@n, @loc, $type[eo:carrier(.) = ('number', 'string', 'bytes', 'bool')]), '&#9;') || '&#10;'"/>
        </xsl:for-each>
      </entries>
      <stubs>
        <xsl:for-each select="$eo:plan/entry[@λ != '']">
          <xsl:value-of select="@λ || '&#9;' || @loc || '&#9;' || @path || string-join((receiver/plant ! ('&#9;ρ:' || @carrier), arg ! ('&#9;' || @name || ':' || plant/@carrier)), '') || '&#10;'"/>
        </xsl:for-each>
      </stubs>
      <table>
        <xsl:for-each select="$eo:plan//plant[@carrier = 'callable']">
          <xsl:value-of select="'- λ: ' || eo:callable-lambda(.) || '&#10;  𝑛: ⟦ λ ⤍ 𝜎 ⟧&#10;'"/>
        </xsl:for-each>
        <xsl:for-each select="$eo:plan/entry[@λ != '']">
          <xsl:value-of select="concat('- λ: ', @λ, '&#10;')"/>
          <xsl:if test="exists(receiver | arg)">
            <xsl:value-of select="'  dataize:&#10;'"/>
            <xsl:for-each select="receiver | arg">
              <xsl:value-of select="concat('    𝛿', position(), ': $.', (if (self::receiver) then 'ρ' else string(@name)), '&#10;')"/>
            </xsl:for-each>
          </xsl:if>
          <xsl:value-of select="concat('  𝑛: ', eo:shape(@answer), '&#10;')"/>
        </xsl:for-each>
      </table>
      <copies>
        <xsl:for-each select="$eo:sources[exists(document(.)//o[eo:formation(.)][eo:stubbed(.)])]">
          <copy href="{.}">
            <xsl:apply-templates select="document(.)/object" mode="eo:stubbing"/>
          </copy>
        </xsl:for-each>
      </copies>
    </planted>
  </xsl:template>
  <!--
  One entry: the formation, applied to what was planted. phino dataizes the
  entry as it is, so it morphs the body on the way and writes every step of
  the run into the protocol. The entry of a formation that has a stub takes
  "body🌵" off that application, since the formation itself is an atom by
  then, and holds that inside a "φ" of its own, so that the run still
  starts by boxing the "φ" of the entry and morphing the body.
  -->
  <xsl:template match="entry" mode="eo:xmir">
    <xsl:choose>
      <!-- Only the entry gets the symbols. Every caller still sees the original formation. -->
      <xsl:when test="sym">
        <o name="e{@n}">
          <xsl:sequence select="o"/>
          <xsl:for-each select="sym">
            <o name="{@name}">
              <o name="λ">
                <xsl:value-of select="concat('𝜎', index-of($eo:symbols, generate-id(.)))"/>
              </o>
            </o>
          </xsl:for-each>
        </o>
      </xsl:when>
      <xsl:when test="@λ != ''">
        <o name="e{@n}">
          <o base=".body🌵" name="φ">
            <o base="{@base}">
              <xsl:apply-templates select="receiver|arg" mode="eo:xmir"/>
            </o>
          </o>
        </o>
      </xsl:when>
      <xsl:otherwise>
        <o base="{@base}" name="e{@n}">
          <xsl:apply-templates select="receiver|arg" mode="eo:xmir"/>
        </o>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <!-- A formation with a stub keeps its body under "body🌵" and gets the λ of the stub. -->
  <xsl:template match="o[eo:formation(.)][eo:stubbed(.)]" mode="eo:stubbing">
    <xsl:copy>
      <xsl:apply-templates select="@* | node()" mode="eo:stubbing"/>
      <o name="λ">
        <xsl:value-of select="eo:lambda(.)"/>
      </o>
    </xsl:copy>
  </xsl:template>
  <!-- A helper of a formation with a stub ends in a 🌵 in the copy. -->
  <xsl:template match="o[eo:formation(.)][eo:stubbed(.)]/o/@name[starts-with(., 'a🌵')]" mode="eo:stubbing">
    <xsl:attribute name="name" select="concat(., '🌵')"/>
  </xsl:template>
  <!-- A reference to a helper of a formation with a stub ends in a 🌵 too. -->
  <xsl:template match="o[ancestor::o[eo:formation(.)][eo:stubbed(.)]]/@base" mode="eo:stubbing">
    <xsl:variable name="owner" select="eo:own-formation(..)"/>
    <xsl:variable name="helper" select="let $name := eo:own-name(..) return string($owner[eo:stubbed(.)]/o[@name=$name][starts-with(@name, 'a🌵')]/@name)"/>
    <xsl:variable name="parts" select="tokenize(., '\.')"/>
    <xsl:attribute name="base" select="string-join(for $pos in 1 to count($parts) return if ($helper != '' and $pos = index-of($parts, $helper)[1]) then concat($parts[$pos], '🌵') else $parts[$pos], '.')"/>
  </xsl:template>
  <xsl:template match="o[eo:formation(.)][eo:stubbed(.)]/o[@name = 'φ']" mode="eo:stubbing">
    <xsl:copy>
      <xsl:apply-templates select="@* except @name" mode="eo:stubbing"/>
      <xsl:attribute name="name" select="'body🌵'"/>
      <xsl:apply-templates select="node()" mode="eo:stubbing"/>
    </xsl:copy>
  </xsl:template>
  <!-- The receiver of a dispatch stands first and carries no name. -->
  <xsl:template match="receiver" mode="eo:xmir">
    <xsl:apply-templates select="plant" mode="eo:xmir"/>
  </xsl:template>
  <!-- An argument is what was planted, under the name of the void it fills. -->
  <xsl:template match="arg" mode="eo:xmir">
    <xsl:apply-templates select="plant" mode="eo:xmir">
      <xsl:with-param name="as" select="string(@name)"/>
    </xsl:apply-templates>
  </xsl:template>
  <!-- A formation is applied to what is planted in its voids, as an entry is. -->
  <xsl:template match="plant[@carrier = ('formation', 'tuple')]" mode="eo:xmir">
    <xsl:param name="as" as="xs:string" select="''"/>
    <xsl:variable name="path" select="if (@loc) then eo:walk(eo:held(string(@loc), string(@input), exists(@partial))) else string(@base)"/>
    <o base="{if (receiver) then '.' || tokenize($path, '\.')[last()] else $path}">
      <xsl:if test="$as != ''">
        <xsl:attribute name="as" select="$as"/>
      </xsl:if>
      <xsl:apply-templates select="receiver|arg" mode="eo:xmir"/>
    </o>
  </xsl:template>
  <xsl:template match="plant[@carrier = 'callable']" mode="eo:xmir">
    <xsl:param name="as" as="xs:string"/>
    <o as="{$as}">
      <xsl:for-each select="parameter">
        <o name="{@name}" base="∅"/>
      </xsl:for-each>
      <o name="λ">
        <xsl:value-of select="eo:callable-lambda(.)"/>
      </o>
    </o>
  </xsl:template>
  <xsl:template match="plant[@carrier = ('object', 'unused')]" mode="eo:xmir">
    <xsl:param name="as" as="xs:string"/>
    <o as="{$as}">
      <o name="λ">
        <xsl:value-of select="concat('𝜎', index-of($eo:symbols, generate-id(sym)))"/>
      </o>
    </o>
  </xsl:template>
  <xsl:template match="plant[@carrier = 'structure']" mode="eo:xmir">
    <xsl:param name="as" as="xs:string" select="''"/>
    <o>
      <xsl:if test="$as != ''">
        <xsl:attribute name="as" select="$as"/>
      </xsl:if>
      <xsl:for-each select="field">
        <xsl:variable name="value" as="element(o)">
          <xsl:apply-templates select="plant" mode="eo:xmir"/>
        </xsl:variable>
        <o name="{@name}">
          <xsl:sequence select="$value/@*, $value/node()"/>
        </o>
      </xsl:for-each>
    </o>
  </xsl:template>
  <!-- A number and a string carry their symbol where the bytes of a literal are. -->
  <xsl:template match="plant[@carrier = ('number', 'string')]" mode="eo:xmir">
    <xsl:param name="as" as="xs:string" select="''"/>
    <o base="Φ.{@carrier}">
      <xsl:if test="$as != ''">
        <xsl:attribute name="as" select="$as"/>
      </xsl:if>
      <o as="φ" base="Φ.bytes">
        <xsl:apply-templates select="sym" mode="eo:xmir"/>
      </o>
    </o>
  </xsl:template>
  <!-- Bytes carry their symbol themselves. -->
  <xsl:template match="plant[@carrier = 'bytes']" mode="eo:xmir">
    <xsl:param name="as" as="xs:string" select="''"/>
    <o base="Φ.bytes">
      <xsl:if test="$as != ''">
        <xsl:attribute name="as" select="$as"/>
      </xsl:if>
      <xsl:apply-templates select="sym" mode="eo:xmir"/>
    </o>
  </xsl:template>
  <!--
  A bool carries its symbol inside its void "fork", hidden as "v🌵fork",
  because "bool.eo" routes "and", "or", "not" and dataization through "if",
  the attribute that gives that void, and a fork is what the run has to see
  when a branch is taken. The fork holds the symbol and its two sides under
  the names phino gives the copies it fabricates when a join fails, so that
  one entry of the table answers a planted fork and a fabricated copy alike.
  -->
  <xsl:template match="plant[@carrier = 'bool']" mode="eo:xmir">
    <xsl:param name="as" as="xs:string" select="''"/>
    <o base="Φ.bool">
      <xsl:if test="$as != ''">
        <xsl:attribute name="as" select="$as"/>
      </xsl:if>
      <o as="v🌵fork">
        <o name="λ">L_fork</o>
        <o base="∅" name="v🌵left"/>
        <o base="∅" name="v🌵right"/>
        <o base="∅" name="site🌵"/>
        <o name="on🌵">
          <o name="λ">
            <xsl:value-of select="concat('𝜎', index-of($eo:symbols, generate-id(sym[1])))"/>
          </o>
        </o>
        <o base="ξ.v🌵left" name="left🌵"/>
        <o base="ξ.v🌵right" name="right🌵"/>
      </o>
    </o>
  </xsl:template>
  <!-- A symbol is a formation of nothing but the "λ" nobody answers. -->
  <xsl:template match="sym" mode="eo:xmir">
    <o as="φ">
      <o name="λ">
        <xsl:value-of select="concat('𝜎', index-of($eo:symbols, generate-id(.)))"/>
      </o>
    </o>
  </xsl:template>
</xsl:stylesheet>
