<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_applications" version="3.0">
  <!--
  Here we write the Java that builds the objects the protocol names: a
  record applied to the arguments it binds, a path taken off an object of
  the world or off a record, a fork of an atom, and a copy phino deferred
  or put a symbol in the place of where it cut a loop. A record of an atom
  of "number" may become a double the atom computes, with no copy of the
  atom built at all.
  -->
  <!--
  The Java that builds the object a record of the protocol names, so that
  the atom can dataize it: the object the record copies, applied to every
  argument the record binds, which is the call of the method of the
  record, as "eo:records" explains. The record copies an object of the world,
  outside the entry, or a dispatch on another record, and every argument
  is bytes, another record, a dispatch on one, or a symbol. A symbol is
  read the way a copy reads it, so a void arrives as the object it is and
  anything else as the value of its method. Bytes under "Φ.bytes" are
  written as "Data.ToPhi", which is "Φ.bytes" applied to them already, so
  the hop through it is left out. A "ρ" the record binds is left out
  too, since its object has one already, as "eo:binds" explains. A record
  that spells out the very carrier the planting put in a void, around the
  symbol of that void, is the void itself, as "eo:planted" explains. A record
  that spells out the formation of the entry is the "ρ" of the atom,
  since the atom is the "φ" of that formation. A record that names the fork of an atom is the side of
  that fork its condition takes, as "eo:forked" builds it. A record the
  atom computes as a double, as "eo:folded" explains, is a number of that
  double, built only when a reader first asks it for anything. A record
  of a constant number, as "eo:datum" finds it, is the number of its
  double, as "Data.ToPhi" builds it, with no copy of "number" around a
  copy of "bytes", unless the double is not finite: "Data.ToPhi" hands
  back "nan", "pinf" or "ninf" for such a double, which are other
  objects, so the record is built as any other one. A record that spells
  out a copy of a formation of the world, as "eo:prototype" finds it,
  is that formation with its voids bound, as "eo:application" builds
  it. Anything else names an object this stage cannot build,
  since it never parses a phi-expression, so its entry is a taint, whose
  reason opens with the subject, the object that is being built.
  -->
  <xsl:function name="eo:computed" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="sides" select="eo:sides($meta)"/>
    <xsl:variable name="datum" select="eo:datum($meta)"/>
    <xsl:choose>
      <xsl:when test="exists($sides)">
        <xsl:sequence select="eo:forked($sides, $prefix)"/>
      </xsl:when>
      <xsl:when test="eo:path($meta) != ''">
        <xsl:sequence select="eo:dispatched(eo:path($meta), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($record) and eo:entry(string($record/@meta))">
        <xsl:sequence select="'this.take(&quot;ρ&quot;)'"/>
      </xsl:when>
      <xsl:when test="exists(eo:callable-input($record))">
        <xsl:sequence select="eo:callable-application($record, $prefix)"/>
      </xsl:when>
      <xsl:when test="empty($record)">
        <xsl:sequence select="eo:taint(concat($prefix, ' is built of ', $meta, ', which no record of the protocol spells out, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of) and empty(eo:prototype($record))">
        <xsl:sequence select="eo:taint(concat($prefix, ' is built of the formation ', $meta, ', which no object of the world declares, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of)">
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:when>
      <xsl:when test="exists($datum) and not(eo:octet(substring($datum, 1, 2)) mod 128 = 127 and eo:octet(substring($datum, 4, 2)) ge 240)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($datum, 'double'), ')')"/>
      </xsl:when>
      <xsl:when test="exists(eo:planted($record))">
        <xsl:sequence select="eo:object(eo:planted($record))"/>
      </xsl:when>
      <xsl:when test="$record/@of = 'Φ.bytes' and count($binds) = 1 and $binds[self::datum and @attr = 'φ']">
        <xsl:sequence select="eo:literal-of(normalize-space($binds), 'Phi')"/>
      </xsl:when>
      <xsl:when test="empty($binds)">
        <xsl:sequence select="eo:dispatched(string($record/@of), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists(eo:folding($meta)) and eo:proven-double($meta)">
        <xsl:sequence select="concat('new PhLazy(() -&gt; new Data.ToPhi(this.', eo:slot(string($record/@meta)), '()))')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The void a record spells out as the very carrier the planting put in
  it, or nothing: "Φ.bytes" around the symbol of a void of bytes, or
  "Φ.number" or "Φ.string" around "Φ.bytes" around the symbol of a void
  of that carrier, with no other attribute bound at any level. The
  planting says the void holds exactly this object, so the atom takes the
  void as it is, and builds no fresh copy of its bytes, which would lose
  every attribute the void has computed and kept already, such as a
  helper the void reaches through its own "ρ".
  -->
  <xsl:function name="eo:planted" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:variable name="inner" select="if ($record/@of = ('Φ.number', 'Φ.string') and count($record/*) = 1 and $record/meta[@attr = 'φ']) then eo:record(normalize-space($record/meta)) else $record"/>
    <xsl:variable name="void" select="if ($inner/@of = 'Φ.bytes' and count($inner/*) = 1 and $inner/symbol[@attr = 'φ']) then normalize-space($inner/symbol) else ''"/>
    <xsl:variable name="carrier" select="if ($record/@of = 'Φ.bytes') then 'bytes' else substring-after($record/@of, 'Φ.')"/>
    <xsl:sequence select="$void[map:contains($eo:voids, .)][$eo:voids(.)[2] = $carrier]"/>
  </xsl:function>
  <!--
  The Java that applies the object a record copies to every argument the
  record binds, which the method of the record runs once. A record that
  spells out a copy of a formation of the world, as "eo:prototype" finds
  it, applies that formation to the voids it binds alone, since every
  other attribute it spells out is what the formation computes of them.
  -->
  <xsl:function name="eo:application" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
    <xsl:variable name="object" select="if (exists($record/@of)) then eo:dispatched(string($record/@of), $prefix) else eo:declared($record, $prefix)"/>
    <xsl:variable name="args" select="eo:binds($record)[exists($record/@of) or starts-with(@attr, 'v🌵')] ! concat('&quot;', eo:literal(eo:unveiled(@attr)), '&quot;, ', eo:bound(., $prefix))"/>
    <xsl:sequence select="if (empty($args)) then $object else if (count($args) = 1) then 'new PhApplication(' || $object || ', ' || $args || ')' else 'new PhApplication(' || string-join(($object, $args ! ('new Bind(' || . || ')')), ', ') || ')'"/>
  </xsl:function>
  <!-- The application reads the actual void and keeps the original arguments lazy. -->
  <xsl:function name="eo:callable-application" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="input" select="eo:callable-input($record)"/>
    <xsl:variable name="bindings" select="subsequence($eo:inputs($input), 3)"/>
    <xsl:variable name="args" select="eo:binds($record)"/>
    <xsl:if test="empty($bindings) or not(deep-equal(sort($args/@attr ! string(.)), sort($bindings ! substring-before(., ':')))) or exists($args[self::void])">
      <xsl:sequence select="eo:taint($prefix || ' has no complete application of the void')"/>
    </xsl:if>
    <xsl:if test="exists(eo:origins($args)[not(eo:constant(.))] ! eo:params(.))">
      <xsl:sequence select="eo:taint($prefix || ' has an argument that depends on a captured record')"/>
    </xsl:if>
    <xsl:variable name="applied" as="xs:string*">
      <xsl:for-each select="$bindings">
        <xsl:variable name="name" select="substring-before(., ':')"/>
        <xsl:variable name="position" select="substring-after(., ':')"/>
        <xsl:variable name="slot" select="if ($position = '') then '&quot;' || eo:literal(eo:unveiled($name)) || '&quot;' else $position"/>
        <xsl:sequence select="'new Bind(' || $slot || ', new PhLazy(() -&gt; ' || eo:bound($args[@attr = $name], $prefix) || '))'"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="'new PhApplication(' || string-join((eo:object($input), $applied), ', ') || ')'"/>
  </xsl:function>
  <!--
  The formation of the world a record copies, when the record spells the
  copy out as a formation of its own, with no object and no λ, or
  nothing. phino writes every formation nested in such a copy as a path
  to the one the world declares, which ends in the name the record binds
  it to, so the rest of that path is the formation the record copies,
  when every such path agrees on it.
  -->
  <xsl:function name="eo:prototype" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:variable name="found" select="distinct-values($record[self::formed][empty(@of | @λ)]/ref[starts-with(normalize-space(.), 'Φ.')][ends-with(normalize-space(.), concat('.', @attr))] ! substring(normalize-space(.), 1, string-length(normalize-space(.)) - string-length(@attr) - 1))"/>
    <xsl:sequence select="$found[count($found) = 1]"/>
  </xsl:function>
  <!--
  The Java of the formation of the world a record copies, as
  "eo:prototype" finds it: the object "eo:dispatched" builds of its path,
  when the formation is inside the formation of the entry or right under
  the root of the universe, or the formation taken off the "ρ" the
  record binds otherwise, since a copy of it taken off the root would
  have no "ρ" at all. A fresh copy of the formation of the entry itself
  is taken off that "ρ" too, since the atom is the "φ" of that formation
  and reaches only the copy it lives in.
  -->
  <xsl:function name="eo:declared" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="path" select="eo:prototype($record)"/>
    <xsl:variable name="parent" select="$record/*[@attr = 'ρ'][1]"/>
    <xsl:choose>
      <xsl:when test="(eo:inside(eo:unstubbed($path)) or count(tokenize($path, '\.')) = 2) and not(eo:unstubbed($path) = $locator and exists($parent))">
        <xsl:sequence select="eo:dispatched($path, $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($parent)">
        <xsl:sequence select="concat(eo:bound($parent, $prefix), '.', eo:take(eo:spelled(tokenize($path, '\.')[last()])))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, ' copies the formation ', $path, ' with no ρ, so the atom cannot build it'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- Whether a path names the formation of the entry or an object inside it. -->
  <xsl:function name="eo:inside" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="$path = $locator or starts-with($path, concat($locator, '.'))"/>
  </xsl:function>
  <!--
  The Java of an object inside the formation of the entry, as a chain of
  takes off the "ρ" of the atom, since the atom is the "φ" of that
  formation. The formation itself, and anything inside its "φ", which
  the patching drops, the atom cannot reach.
  -->
  <xsl:function name="eo:inner" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="names" select="tokenize(substring-after($path, concat($locator, '.')), '\.')"/>
    <xsl:if test="empty($names) or $names[1] = ('φ', 'body🌵')">
      <xsl:sequence select="eo:taint(concat($prefix, ' reaches ', $path, ', which is inside ', $locator))"/>
    </xsl:if>
    <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', $names ! eo:take(.)), '.')"/>
  </xsl:function>
  <!-- The name of the method and the field of the object a record applies, which is its meta, with no dot in it, since Java forbids one. -->
  <xsl:function name="eo:slot" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="translate($meta, '·', '_')"/>
  </xsl:function>
  <!--
  The Java of the double a record of an atom of "number" computes, as the
  operation of its λ over two doubles, with no copy of the atom built, or
  nothing when the record is no such copy, as "eo:folding" tells. The atom
  reads the object the record takes the atom off as its "ρ", and the one
  the record binds as its "b", each as a double, as "eo:figure" reads it.
  A reader that reads the record as a number calls its method, and any
  other reader gets a number of that double, built only when the reader
  first asks it for anything, as "eo:computed" writes it, since EO
  computes the copy only then. The number has no "ρ" and no "b" of the
  copy, so the atom folds the copy only where the trace proves it takes
  the copy as a number, as "eo:proven-double" tells, and keeps the
  application the copy binds wherever it proves nothing.
  -->
  <xsl:function name="eo:folded" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="op" select="eo:folding($meta)"/>
    <xsl:if test="exists($op)">
      <xsl:variable name="record" select="eo:record($meta)"/>
      <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
      <xsl:variable name="operands" select="(eo:figure(substring-before($record/@of, '.'), $prefix, $inline), eo:binds($record) ! (if (self::meta) then eo:figure(normalize-space(.), $prefix, $inline) else concat('new Dataized(', eo:bound(., $prefix), ').asNumber()')))"/>
      <xsl:sequence select="replace(replace(string($op), '⟨1⟩', $operands[1], 'q'), '⟨2⟩', $operands[2], 'q')"/>
    </xsl:if>
  </xsl:function>
  <!--
  Whether the trace proves the atom takes the copy as a number: phino put
  the body of the copy, or of a copy that only shares it, in a box, and
  dataized or evaluated it there; where it proves nothing, the application
  stays, as "eo:folded" explains.
  -->
  <xsl:function name="eo:proven-double" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="names" as="xs:string*" select="distinct-values(($meta, $eo:run/shared[normalize-space(.) = $meta]/@meta ! string(.)))"/>
    <xsl:variable name="boxed" select="$eo:run/boxed[normalize-space(.) = $names ! concat(., '.φ')]"/>
    <xsl:sequence select="exists($boxed[ancestor::dataize]) or exists($eo:run/evaluate[@at = $boxed/@meta])"/>
  </xsl:function>
  <!--
  The operation the atom computes a record with, as "eo:folded" explains,
  or nothing: the meta names a record, not a path or a fork, the record
  takes an attribute off a meta that "eo:numeric" tells is a number, and
  binds its "b" and nothing else, while the λ of that attribute of
  "number", named the way the planting names the λ of a stub, has an
  operation over two doubles that computes a double. Every such atom
  computes it off its "ρ" and its "b".
  -->
  <xsl:function name="eo:folding" as="element()?" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="of" select="string($record/@of)"/>
    <xsl:variable name="op" select="$eo:operations[@λ = concat('L_number_', replace(substring-after($of, '.'), '-', '_'))][@type = 'double'][@args = 'double double']"/>
    <xsl:sequence select="$op[eo:path($meta) = ''][empty(eo:sides($meta))][matches($of, '^[^.Φ]+\.[^.]+$')][count($binds) = 1][$binds[@attr = 'v🌵b'][self::meta or self::ref or self::symbol]][eo:numeric(substring-before($of, '.'))]"/>
  </xsl:function>
  <!--
  Whether the object a meta names is a number for sure: a copy of
  "number" that binds its "φ" and nothing else, a copy of such a number
  that binds nothing but its "ρ", a number the atom computes, as
  "eo:folded" explains, or a copy of an attribute of such a number that
  "eo:decorates" vouches for. EO has no types, so anything else may be
  any object, and an attribute taken off it may be the attribute of any
  other object.
  -->
  <xsl:function name="eo:numeric" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:sequence select="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and ($record/@of = 'Φ.number' and count($binds) = 1 and $binds/@attr = 'φ' or empty($binds) and matches(string($record/@of), '^[^.Φ]+$') and eo:numeric(string($record/@of)) or exists(eo:folding($meta)) or matches(string($record/@of), '^[^.Φ]+\.[^.]+$') and eo:numeric(substring-before($record/@of, '.')) and eo:decorates($record))"/>
  </xsl:function>
  <!--
  Whether a record that takes an attribute off a number and binds it
  stays a number, as the tables of "eo:infer" say: the attribute of
  "number" it copies is an atom that returns a number, or a formation
  whose body the tables say is a number and nothing else, with no copy
  whose body they cannot tell, the record binds nothing but its voids,
  and it has no attribute of its own that "number" has too, other than
  "ρ" and "φ". An attribute of "number" taken off the copy is then the
  one of the number its body comes to.
  -->
  <xsl:function name="eo:decorates" as="xs:boolean">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="type" select="key('eo:type', concat('Φ.number.', substring-after($record/@of, '.')), $eo:facts)[1]"/>
    <xsl:variable name="is" select="if ($type/@returns) then eo:head(string($type/@returns)) else eo:returns(string($type/@id))"/>
    <xsl:sequence select="exists($type) and count($is) = 1 and $is = 'Φ.number' and (exists($type/@returns) or empty(key('eo:row', concat($type/@id, '.φ'), $eo:answers)/(* | set/*)/self::unknown)) and (every $bind in eo:binds($record) satisfies exists($type/attr[@name = $bind/@attr][@void = 'true'])) and empty($type/attr[not(@name = ('ρ', 'φ'))][@name = key('eo:type', 'Φ.number', $eo:facts)[1]/attr/@name])"/>
  </xsl:function>
  <!--
  The Java of the double a meta comes to, as the atom of a number reads
  its operand: the literal of the bytes of a constant number, as
  "eo:datum" finds them, the method of a record the atom
  computes as a double, as "eo:folded" explains, the double of the object
  a copy that binds nothing but its "ρ" copies, since such a copy is that
  object, as "eo:binds" explains, or else the object of the meta,
  dataized and read as a double.
  -->
  <xsl:function name="eo:figure" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="datum" select="eo:datum($meta)"/>
    <xsl:choose>
      <xsl:when test="exists($datum)">
        <xsl:sequence select="eo:literal-of($datum, 'double')"/>
      </xsl:when>
      <xsl:when test="$inline and exists(eo:folding($meta)) and not(eo:proven-double(string($record/@meta)))">
        <xsl:sequence select="concat('(', eo:folded($meta, true()), ')')"/>
      </xsl:when>
      <xsl:when test="exists(eo:folding($meta))">
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:when>
      <xsl:when test="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and empty(eo:binds($record)) and matches(string($record/@of), '^[^.Φ]+$')">
        <xsl:sequence select="eo:figure(string($record/@of), $prefix, $inline)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('new Dataized(', eo:computed($meta, $prefix), ').asNumber()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The eight bytes of a constant number a meta names, as phino writes
  bytes, or nothing: the record of the meta copies "number" and binds
  its "φ" alone, to a record that copies "bytes" and binds its "φ"
  alone, to a constant of eight bytes.
  -->
  <xsl:function name="eo:datum" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="inner" select="eo:binds($record[@of = 'Φ.number'])[self::meta][@attr = 'φ'][count(eo:binds($record)) = 1] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="normalize-space($inner[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/datum[@attr = 'φ'])[matches(., '^([0-9A-Fa-f]{2}-){7}[0-9A-Fa-f]{2}$')]"/>
  </xsl:function>
  <!-- The symbol inside a plain number constructed from a plain bytes object. -->
  <xsl:function name="eo:number-payload" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)[@of = 'Φ.number'][count(eo:binds(.)) = 1]"/>
    <xsl:variable name="bytes" select="$record/meta[@attr = 'φ'] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="$bytes[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/symbol[@attr = 'φ'] ! normalize-space(.)"/>
  </xsl:function>
  <!-- The Java of one argument a record binds. -->
  <xsl:function name="eo:bound" as="xs:string">
    <xsl:param name="bind" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$bind[self::datum]">
        <xsl:sequence select="eo:literal-of(normalize-space($bind), 'Phi')"/>
      </xsl:when>
      <xsl:when test="$bind[self::meta]">
        <xsl:sequence select="eo:computed(normalize-space($bind), $prefix)"/>
      </xsl:when>
      <xsl:when test="$bind[self::ref]">
        <xsl:sequence select="eo:dispatched(normalize-space($bind), $prefix)"/>
      </xsl:when>
      <xsl:when test="$bind[self::symbol]">
        <xsl:sequence select="eo:passed(normalize-space($bind))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, ' binds ', $bind/@attr, ' to a ', name($bind), ', which the atom cannot build'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of a path the protocol writes: an object of the world, outside
  the entry, or a record, with the attributes taken off it one by one.
  A path that names the fork of an atom, through the attributes records
  bind, is that fork, and the attributes after it are taken off the side
  the fork takes. A path that takes "left🌵" or "right🌵" off such a fork,
  or off an if, names that side alone, whatever its condition takes, so
  it is the argument the copy binds to that side, as "eo:member" finds
  it, or the side "eo:branched" builds of the fork. A symbol is the
  object a copy reads it as, as "eo:argument" builds it.
  -->
  <xsl:function name="eo:dispatched" as="xs:string">
    <xsl:param name="raw" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="path" select="eo:unstubbed($raw)"/>
    <xsl:variable name="head" select="tokenize($path, '\.')[1]"/>
    <xsl:variable name="sides" select="if ($head = 'Φ') then () else eo:sides($raw)"/>
    <xsl:variable name="side" select="tokenize($raw, '\.')[last()][. = $eo:fork-sides]"/>
    <xsl:variable name="fork" select="if ($head = 'Φ' or empty($side)) then () else eo:sides(replace($raw, '\.[^.]*$', ''))"/>
    <xsl:choose>
      <xsl:when test="exists($side) and empty($sides) and eo:member($raw) != ''">
        <xsl:sequence select="eo:computed(eo:member($raw), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($fork) and empty($sides)">
        <xsl:sequence select="eo:branched($fork, substring-before($side, $eo:cactoos), $prefix)"/>
      </xsl:when>
      <xsl:when test="$head = 'Φ' and eo:inside($path)">
        <xsl:sequence select="eo:inner($path, $prefix)"/>
      </xsl:when>
      <xsl:when test="$head = 'Φ'">
        <xsl:sequence select="eo:global($path)"/>
      </xsl:when>
      <xsl:when test="exists($sides)">
        <xsl:sequence select="eo:forked($sides, $prefix)"/>
      </xsl:when>
      <xsl:when test="contains($raw, '.')">
        <xsl:sequence select="concat(eo:dispatched(replace($raw, '\.[^.]*$', ''), $prefix), '.', eo:take(eo:spelled(tokenize($raw, '\.')[last()])))"/>
      </xsl:when>
      <xsl:when test="matches($raw, '^𝜎\d+$')">
        <xsl:sequence select="eo:argument($raw)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:computed($raw, $prefix)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The sides a fork may take: the one its condition takes when the
  condition is a constant, "FF-" for the left side and "00-" for the
  right one, both of them when it is a symbol the atom computes, and
  none when it is anything else.
  -->
  <xsl:function name="eo:taken" as="xs:string*">
    <xsl:param name="sides" as="element()*"/>
    <xsl:variable name="on" select="$sides[@attr = 'on🌵'][last()][self::datum or self::symbol]"/>
    <xsl:variable name="bytes" select="$on ! upper-case(eo:bytes(normalize-space(.)))"/>
    <xsl:choose>
      <xsl:when test="$bytes = 'FF-'">
        <xsl:sequence select="'left'"/>
      </xsl:when>
      <xsl:when test="$bytes = '00-'">
        <xsl:sequence select="'right'"/>
      </xsl:when>
      <xsl:when test="$on[self::symbol] and not(eo:constant(normalize-space($on)))">
        <xsl:sequence select="('left', 'right')"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The argument a fork binds to one of its sides, left or right: the one
  the void the side names holds, or the side itself, when it names no
  attribute, or nothing, when the side names a void no argument fills, or
  an attribute taken off another object, such as "ρ.left🌵.φ".
  -->
  <xsl:function name="eo:picked" as="element()?">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:variable name="pick" select="$sides[@attr = concat($side, $eo:cactoos)][last()]"/>
    <xsl:sequence select="if ($pick[self::ref]) then $sides[@attr = normalize-space($pick)][last()][not(self::void)] else $pick[not(self::void)]"/>
  </xsl:function>
  <!--
  The Java of a fork of an atom, given as "eo:sides" gives it: the side
  its condition takes. A constant condition takes one side, so the fork
  is that side, and the other one is never built. A condition the atom
  computes makes the fork an if that builds the side it takes, and the
  if runs only when a reader first asks the fork for anything, since EO
  works out no object before that, so the condition is computed then
  and not where the fork is built.
  -->
  <xsl:function name="eo:forked" as="xs:string">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="on" select="normalize-space($sides[@attr = 'on🌵'][last()])"/>
    <xsl:variable name="taken" select="eo:taken($sides)"/>
    <xsl:if test="empty($taken)">
      <xsl:sequence select="eo:taint(concat($prefix, ' forks on ', $on, ' in the fork ', $sides[1]/@meta, ', which is neither a bool nor a symbol'))"/>
    </xsl:if>
    <xsl:variable name="java" select="$taken ! eo:branched($sides, ., $prefix)"/>
    <xsl:sequence select="if (count($java) = 1) then $java else concat('new PhLazy(() -&gt; ', eo:value($on, 'boolean'), ' ? ', $java[1], ' : ', $java[2], ')')"/>
  </xsl:function>
  <!-- The Java of the object a fork binds to one of its sides, left or right. -->
  <xsl:function name="eo:branched" as="xs:string">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="bind" select="eo:picked($sides, $side)"/>
    <xsl:if test="empty($bind)">
      <xsl:sequence select="eo:taint(concat($prefix, ' takes ', normalize-space($sides[@attr = $side || $eo:cactoos][last()]), ' on the ', $side, ' side of the fork ', $sides[1]/@meta, ', which names no argument bound to the fork'))"/>
    </xsl:if>
    <xsl:sequence select="eo:bound($bind, $prefix)"/>
  </xsl:function>
  <!--
  The symbols a fork of an atom reads, given as "eo:sides" gives it: its
  condition and every symbol of the sides it may take.
  -->
  <xsl:function name="eo:branching" as="xs:string*">
    <xsl:param name="sides" as="element()*"/>
    <xsl:variable name="picked" select="eo:taken($sides) ! eo:picked($sides, .)"/>
    <xsl:sequence select="($sides[@attr = 'on🌵'][last()][self::symbol] ! normalize-space(.), eo:origins($picked))"/>
  </xsl:function>
  <!-- The object a void is, as a chain of takes off the atom. -->
  <xsl:function name="eo:object" as="xs:string">
    <xsl:param name="void" as="xs:string"/>
    <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', tokenize($eo:inputs($void)[1], '\.') ! concat('.take(&quot;', eo:literal(.), '&quot;)')), '')"/>
  </xsl:function>
  <!--
  The name of an attribute the way the program that runs knows it. The
  planting gives a helper the parser lifted out of the body of a formation
  with a stub a trailing 🌵 in the copy phino reads, which the program never
  sees, so that 🌵 comes off.
  -->
  <xsl:function name="eo:spelled" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace($name, '^(a🌵.+)🌵$', '$1')"/>
  </xsl:function>
  <!--
  A runtime lookup in Java. Only the protocol names the sides of a fork.
  If neither "eo:member" nor "eo:branched" resolved a side, the entry
  must stay in EO.
  -->
  <xsl:function name="eo:take" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:if test="$name = $eo:fork-sides">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' cannot take the symbolic fork side ', $name, ' at runtime'))"/>
    </xsl:if>
    <xsl:sequence select="concat('take(&quot;', eo:literal($name), '&quot;)')"/>
  </xsl:function>
  <!-- A path the protocol writes, with every name in it the way the program that runs knows it. -->
  <xsl:function name="eo:unstubbed" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="string-join(tokenize($path, '\.') ! eo:spelled(.), '.')"/>
  </xsl:function>
  <!--
  An object of the world, as a chain of takes off the root of the universe.
  The "throw" the lowering keeps in "Φ.l🌵" lives only in the world phino
  reads, while the program knows every "T" it came from as the
  terminator, which keeps its argument as the message.
  -->
  <xsl:function name="eo:global" as="xs:string">
    <xsl:param name="object" as="xs:string"/>
    <xsl:sequence select="if ($object = 'Φ.l🌵.throw') then 'new PhTerminator()' else string-join(('Phi.Φ', tokenize(substring-after($object, 'Φ.'), '\.') ! eo:take(eo:spelled(.))), '.')"/>
  </xsl:function>
  <!--
  The arguments a copy takes, as the records of the protocol that bind
  them. A deferred copy with an argument that is no symbol cannot be made,
  since the atom has nothing to bind that argument to, and a void left
  unset fails the copy once the program runs. A copy phino put a symbol
  in the place of, where it cut a loop, takes every argument as the record
  of the protocol that spells it out. The "site🌵" of an "if" is no
  argument the program that runs knows, so it is left out.
  -->
  <xsl:function name="eo:arguments" as="element()*">
    <xsl:param name="copy" as="element()"/>
    <xsl:for-each select="$copy[self::deferred]/with/*[not(@attr = 'site🌵')][not(self::symbol)][1]">
      <xsl:sequence select="eo:taint(concat('The deferred symbol ', $copy/@symbol, ' of the entry ', $number, ' has the argument ', @attr, ', which is no symbol'))"/>
    </xsl:for-each>
    <xsl:sequence select="$copy/with/*[not(@attr = 'site🌵')]"/>
  </xsl:function>
  <!--
  The Java of a copy, which phino deferred or put a symbol in the place of
  where it cut a loop: the object phino names, or the formation a copy
  has no object for, applied to the arguments it binds, with the
  attributes phino took off the copy taken off it. An object of the world
  is reached as a chain of takes off the atom, so it must be inside the
  formation of the entry, since the atom reaches nothing else, and
  outside its "φ", since the patching drops that "φ" along with all it
  holds. An object phino names by a meta is the one its record spells
  out, built the way "eo:dispatched" builds a path, unless the record
  spells out a formation, which no object of the world declares, so the
  atom cannot reach it. A copy of the fork of an atom is the side of the
  fork its condition takes, and the arguments of the copy fill the
  voids of the fork, so they are no arguments of that side. The "φ"
  phino took off the end of the copy, as it does on its way down to the
  data of an object, is left out, since an object is what its "φ" is for
  any reader, while the "φ" of data is no object at all. A cut that
  names no object is a taint, since the earlier object phino took it
  for a repeat of has only its shape, not its arguments. A cut that
  stands for the data of a copy, as "eo:entered" finds, is that copy. A
  cut that stands for the entry itself, one level deeper, as
  "eo:repeated" finds, is the object a "Level" of that copy gives, as
  "eo:leveled" explains, which the atom builds only when a reader first
  asks it for anything, since EO dataizes the copy only then. A symbol
  phino fed arguments to, which it writes as "fed", is the copy its record
  spells out: the object of the symbol it applied, applied to them.
  -->
  <xsl:function name="eo:copied" as="xs:string">
    <xsl:param name="deferred" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($deferred)"/>
    <xsl:variable name="again" select="eo:repeated($deferred)"/>
    <xsl:variable name="prefix" select="concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:sequence select="if (exists($again)) then concat('new PhLazy(() -&gt; new Level(', eo:computed($again, $prefix), ').lambda())') else if (exists($entered)) then eo:computed($entered, $prefix) else eo:stopped($deferred)"/>
  </xsl:function>
  <!--
  The meta of the copy a cut stands for the data of, when that copy is
  the entry itself, one level deeper, as "eo:again" tells, or nothing.
  The copy is the one "eo:entered" finds, or, when it finds none, the
  object phino names for a cut it made right where it dataized that
  object, as it does in the frame of an operand, with nothing but "φ"
  taken after it, so that the data of the cut is the data of the copy.
  -->
  <xsl:function name="eo:repeated" as="xs:string?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($copy)"/>
    <xsl:variable name="object" select="if (exists($entered)) then $entered else $copy[self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')]/@object[not(contains(., '.'))] ! string(.)"/>
    <xsl:sequence select="$object[eo:again(.)]"/>
  </xsl:function>
  <!--
  Whether the copy a cut stands for is the entry itself, one level
  deeper: it copies the very object the entry copies, as "eo:alike"
  tells, binds the same voids of it and no "ρ", and the atom keeps no
  record of a call, as "eo:kept" explains, which a level would have to
  keep of its own.
  -->
  <xsl:function name="eo:again" as="xs:boolean">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="copy" select="eo:record($meta)"/>
    <xsl:variable name="entry" select="$eo:entry ! eo:record(.)"/>
    <xsl:try>
      <xsl:sequence select="exists($entry[@of]) and exists($copy[@of]) and empty($copy/*[@attr = 'ρ']) and empty($eo:doc//*[@λ = $eo:operations[@fields]/@λ]) and deep-equal(sort(eo:binds($copy)/@attr ! string(.)), sort(eo:binds($entry)/@attr ! string(.))) and eo:alike(string($copy/@of), string($entry/@of))"/>
      <xsl:catch errors="eo:taint">
        <xsl:sequence select="false()"/>
      </xsl:catch>
    </xsl:try>
  </xsl:function>
  <!--
  Whether two paths the protocol writes name the same object: the atom
  spells them the same way, or they take the same attributes off two
  metas that name the same object. Two metas name the same object when
  their records copy the same object with no λ and bind the same
  attributes, in the same order, to the same arguments, since phino may
  give one application two record names, while the atom builds each of
  them on its own. Nothing else is proved the same.
  -->
  <xsl:function name="eo:alike" as="xs:boolean">
    <xsl:param name="one" as="xs:string"/>
    <xsl:param name="two" as="xs:string"/>
    <xsl:variable name="left" select="tokenize($one, '\.')"/>
    <xsl:variable name="right" select="tokenize($two, '\.')"/>
    <xsl:variable name="first" select="if (count($left) = 1) then eo:record($one)[@of][empty(@λ)] else ()"/>
    <xsl:variable name="second" select="if (count($right) = 1) then eo:record($two)[@of][empty(@λ)] else ()"/>
    <xsl:choose>
      <xsl:when test="$one = $two or eo:dispatched($one, 'The copy a cut stands for') = eo:dispatched($two, 'The copy the entry is')">
        <xsl:sequence select="true()"/>
      </xsl:when>
      <xsl:when test="count($left) gt 1 and count($right) gt 1">
        <xsl:sequence select="$left[last()] = $right[last()] and eo:alike(string-join($left[position() lt last()], '.'), string-join($right[position() lt last()], '.'))"/>
      </xsl:when>
      <xsl:when test="exists($first) and exists($second)">
        <xsl:sequence select="deep-equal($first/* ! concat(name(), ' ', @attr), $second/* ! concat(name(), ' ', @attr)) and eo:alike(string($first/@of), string($second/@of)) and (every $index in 1 to count($first/*) satisfies $first/*[$index] ! (if (self::meta or self::ref) then eo:alike(normalize-space(.), normalize-space($second/*[$index])) else normalize-space(.) = normalize-space($second/*[$index])))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="false()"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The copy a cut stands for the data of, or nothing. phino boxes every
  term it goes on to dataize in the frame of that dataization, and a cut
  it makes right in that frame stands for the data of the term it boxed
  under the place the cut names, when nothing but "φ" is taken after the
  object it cut. When that term is the "φ" of a copy of an object, the
  copy has the very same data, so the atom builds the copy, which may be
  an atom of its own and recurse in Java, and not the fork phino stopped
  at, whose sides EO would compute, one level of the copy at a time. A
  cut in the frame of an operand, which phino may give the same place,
  has no such box beside it. A copy of a fork, of a λ or of a formation
  is not taken, nor a copy the atom cannot build, so that such a cut
  stays what it was.
  -->
  <xsl:function name="eo:entered" as="xs:string?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="term" select="normalize-space($copy[self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')]/../boxed[@meta = $copy/@at][1])"/>
    <xsl:variable name="meta" select="replace($term, '\.φ$', '')"/>
    <xsl:if test="ends-with($term, '.φ') and not(contains($meta, '.')) and exists(eo:record($meta)[self::formed][@of][empty(@λ)]) and empty(eo:sides($meta))">
      <xsl:try>
        <xsl:variable name="java" select="eo:computed($meta, 'The copy a cut stands for')"/>
        <xsl:variable name="methods" select="eo:records($java, ())"/>
        <xsl:sequence select="$meta[string-length(concat($java, $methods)) gt 0]"/>
        <xsl:catch errors="eo:taint"/>
      </xsl:try>
    </xsl:if>
  </xsl:function>
  <!--
  The Java of a copy phino deferred or cut, as "eo:copied" explains,
  when it stands for no copy "eo:entered" names. An "opaque" record
  names an attribute of a symbol, so the object itself does the lookup.
  -->
  <xsl:function name="eo:stopped" as="xs:string">
    <xsl:param name="deferred" as="element()"/>
    <xsl:if test="$deferred[self::looped][empty(@object)]">
      <xsl:sequence select="eo:taint(concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number, ' stands for a cut phino names no object of'))"/>
    </xsl:if>
    <xsl:variable name="raw" select="string(($deferred/@object, $deferred[not(self::looped)]/@of)[1])"/>
    <xsl:variable name="of" select="eo:unstubbed($raw)"/>
    <xsl:variable name="names" select="tokenize(substring-after($of, concat($locator, '.')), '\.')"/>
    <xsl:variable name="subject" select="concat('The ', name($deferred), ' symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:variable name="meta" select="tokenize($raw, '\.')[1] != 'Φ'"/>
    <xsl:variable name="sides" select="if ($meta) then eo:sides($raw) else ()"/>
    <xsl:variable name="args" select="if (exists($sides)) then () else eo:arguments($deferred) ! ('new Bind(&quot;' || eo:literal(eo:unveiled(@attr)) || '&quot;, ' || eo:bound(., 'The argument ' || @attr || ' of the ' || name($deferred) || ' symbol ' || $deferred/@symbol || ' of the entry ' || $number) || ')')"/>
    <xsl:variable name="object" as="xs:string">
      <xsl:choose>
        <xsl:when test="exists($sides)">
          <xsl:sequence select="eo:forked(($sides, eo:arguments($deferred)), $subject)"/>
        </xsl:when>
        <xsl:when test="$meta and not(contains($raw, '.')) and eo:path($raw) = '' and exists(eo:record($raw)) and empty(eo:record($raw)/(@of | @λ)) and empty(eo:prototype(eo:record($raw)))">
          <xsl:sequence select="eo:taint(concat($subject, ' copies the formation ', $of, ', which no object of the world declares'))"/>
        </xsl:when>
        <xsl:when test="$meta">
          <xsl:sequence select="eo:dispatched($raw, $subject)"/>
        </xsl:when>
        <xsl:when test="empty($names)">
          <xsl:sequence select="eo:taint(concat($subject, ' copies ', $of, ', which is not inside ', $locator))"/>
        </xsl:when>
        <xsl:when test="$names[1] = ('φ', 'body🌵')">
          <xsl:sequence select="eo:taint(concat($subject, ' copies ', $of, ', which the atom replaces'))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', $names ! eo:take(eo:spelled(.))), '.')"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:variable name="applied" select="if (exists($sides) or ($meta and empty($args))) then $object else concat('new PhApplication(', string-join(($object, $args), ', '), ')')"/>
    <xsl:sequence select="string-join(($applied, tokenize(replace(string($deferred/@dispatch), '(^|\.)φ(\.φ)*$', ''), '\.')[. != ''] ! eo:take(eo:spelled(.))), '.')"/>
  </xsl:function>
  <!--
  The Java of a symbol as an object a copy takes: a void and a copy as they
  are, anything else wrapped back into an object.
  -->
  <xsl:function name="eo:argument" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (map:contains($eo:voids, $symbol)) then eo:object($symbol) else eo:value($symbol, 'Phi')"/>
  </xsl:function>
  <!--
  The Java of a symbol as an argument a copy takes: a void as it is, since
  taking it computes nothing, and anything else built only when the copy
  reads it.
  -->
  <xsl:function name="eo:passed" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (map:contains($eo:voids, $symbol)) then eo:object($symbol) else eo:lazy($symbol, eo:argument($symbol))"/>
  </xsl:function>
  <!--
  The name of a void the way a Bind takes it. The runtime puts the void mark
  in front of the name itself, so the mark the parser gave the name comes off.
  -->
  <xsl:function name="eo:unveiled" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace($name, '^v🌵', '')"/>
  </xsl:function>
  <!--
  The Java of the object a symbol the λ of a stub minted stands for the
  dataization of: the formation of the stub, reached from the root of the
  universe, or taken off its "ρ" when the stub dataized one, with every
  void of it bound to the operand the stub dataized for it. An operand is
  wrapped back into the carrier the stub names for it, the way the planting
  wraps a void, so that the body of the formation dispatches on it as it
  would on a literal, and the call computes the same bytes whether that
  formation became an atom or stayed in EO.
  -->
  <xsl:function name="eo:stubbed" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="stub" select="$eo:stubs(eo:lambda($symbol))"/>
    <xsl:variable name="takes" select="$stub[position() gt 1]"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:if test="count($operands) != count($takes)">
      <xsl:sequence select="eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' has ', count($operands), ' operands, while ', eo:lambda($symbol), ' takes ', count($takes)))"/>
    </xsl:if>
    <xsl:variable name="held" select="starts-with($takes[1], 'ρ:')"/>
    <xsl:variable name="object" select="if ($held) then concat(eo:wrapped($operands[1], substring-after($takes[1], ':')), '.take(&quot;', eo:literal(tokenize($stub[1], '\.')[last()]), '&quot;)') else eo:global($stub[1])"/>
    <xsl:variable name="binds" select="for $i in (if ($held) then 2 else 1) to count($takes) return concat('new Bind(&quot;', eo:literal(eo:unveiled(substring-before($takes[$i], ':'))), '&quot;, ', eo:lazy($operands[$i], eo:wrapped($operands[$i], substring-after($takes[$i], ':'))), ')')"/>
    <xsl:sequence select="if (empty($binds)) then $object else concat('new PhApplication(', string-join(($object, $binds), ', '), ')')"/>
  </xsl:function>
  <!--
  The Java of an argument of a call, built only when the object of the call
  reads it, because EO computes an argument only then, and an object such as
  "false.and" never reads its own. A constant costs nothing to build and stays
  as it is.
  -->
  <xsl:function name="eo:lazy" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:sequence select="if (eo:constant($token)) then $java else concat('new PhLazy(() -&gt; ', $java, ')')"/>
  </xsl:function>
  <!-- The Java of a token as the object of a carrier, the way "Data.ToPhi" and the library make one of data. -->
  <xsl:function name="eo:wrapped" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="carrier" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$carrier = 'number'">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($token, 'double'), ')')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bool'">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($token, 'boolean'), ')')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bytes'">
        <xsl:sequence select="eo:value($token, 'Phi')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'string'">
        <xsl:sequence select="concat('new PhApplication(', eo:global('Φ.string'), ', &quot;φ&quot;, ', eo:value($token, 'Phi'), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The operand ', $token, ' of the entry ', $number, ' is wrapped as a ', $carrier, ', which is no carrier'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
