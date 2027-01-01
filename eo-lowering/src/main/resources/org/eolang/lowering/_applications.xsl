<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_applications" version="3.0">
  <!--
  Here we build the tree that makes the objects the protocol names: a
  record applied to the arguments it binds, a formation of the world it
  copies, a path taken off an object of the world or off a record, and an
  argument built only when the object that takes it reads it.
  -->
  <!--
  The tree that makes the object a record of the protocol names, so that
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
  it. A callback the entry takes and never calls is passed on as it is. A
  record that spells out what a λ answered, which no object of the world
  declares, is the object phino fired that λ of, as "eo:fired" finds it.
  Anything else names an object this stage cannot build,
  since it never parses a phi-expression, so its entry is a taint, whose
  reason opens with the subject, the object that is being built.
  -->
  <xsl:function name="eo:computed" as="element()">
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
        <xsl:sequence select="$eo:self"/>
      </xsl:when>
      <xsl:when test="exists(eo:callable-input($record)) and exists($binds) and empty($binds[not(self::void)])">
        <xsl:sequence select="eo:object(eo:callable-input($record))"/>
      </xsl:when>
      <xsl:when test="exists(eo:callable-input($record))">
        <xsl:sequence select="eo:callable-application($record, $prefix)"/>
      </xsl:when>
      <xsl:when test="exists(eo:fabricating($meta))">
        <xsl:sequence select="eo:computed(eo:fabricating($meta), $prefix)"/>
      </xsl:when>
      <xsl:when test="empty($record)">
        <xsl:sequence select="eo:taint('application', concat($prefix, ' is built of ', $meta, ', which no record of the protocol spells out, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of) and empty(eo:prototype($record)) and eo:fired($meta) != ''">
        <xsl:sequence select="eo:computed(eo:fired($meta), $prefix)"/>
      </xsl:when>
      <xsl:when test="empty($record/@of) and empty(eo:prototype($record))">
        <xsl:sequence select="eo:taint('copy', concat($prefix, ' is built of the formation ', $meta, ', which no object of the world declares, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of)">
        <xsl:sequence select="eo:stored(string($record/@meta))"/>
      </xsl:when>
      <xsl:when test="exists($datum) and not(eo:octet(substring($datum, 1, 2)) mod 128 = 127 and eo:octet(substring($datum, 4, 2)) ge 240)">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:literal-of($datum, 'double'))"/>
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
        <xsl:sequence select="eo:lazily(eo:calling('new Data.ToPhi', eo:stored(string($record/@meta))))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:stored(string($record/@meta))"/>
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
  The tree that applies the object a record copies to every argument the
  record binds, which the method of the record runs once. A record that
  spells out a copy of a formation of the world, as "eo:prototype" finds
  it, applies that formation to the voids it binds alone, since every
  other attribute it spells out is what the formation computes of them.
  The body the formation declares is no argument either, as "eo:bodied"
  tells. When only guards around that body tell the two apart, as
  "eo:shell" finds them, the copy is one side of an if and the other side
  is what the guard raises, so the atom builds that if. A formation never
  lets a copy replace the body it declares, so a record with any other
  body is a taint.
  -->
  <xsl:function name="eo:application" as="element()">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
    <xsl:variable name="object" select="if (exists($record/@of)) then eo:dispatched(string($record/@of), $prefix) else eo:declared($record, $prefix)"/>
    <xsl:variable name="body" select="eo:body($record)"/>
    <xsl:variable name="shell" select="if (empty($body) or eo:bodied($record, ())) then () else eo:shell($record)"/>
    <xsl:if test="exists($body) and empty($shell) and not(eo:bodied($record, ()))">
      <xsl:sequence select="eo:taint('application', concat($prefix, ' has another body than ', $record/@of, ' declares, and no copy can replace the declared one'))"/>
    </xsl:if>
    <xsl:variable name="args" select="eo:binds($record)[exists($record/@of) or starts-with(@attr, 'v🌵')][not(@attr = 'φ' and exists($body))]"/>
    <xsl:variable name="copy" select="if (empty($args)) then $object else if (count($args) = 1) then eo:calling('new PhApplication', ($object, eo:quoted(eo:unveiled($args/@attr)), eo:bound($args, $prefix))) else eo:calling('new PhApplication', ($object, $args ! eo:calling('new Bind', (eo:quoted(eo:unveiled(@attr)), eo:bound(., $prefix)))))"/>
    <xsl:sequence select="if (empty($shell)) then $copy else eo:lazily(eo:guarded($copy, $shell, $prefix))"/>
  </xsl:function>
  <!--
  The body declared by the formation a record copies, when the record
  binds "φ" too, or nothing when it does not, or when the formation takes
  its "φ" from the copy.
  -->
  <xsl:function name="eo:body" as="element(o)?">
    <xsl:param name="record" as="element()?"/>
    <xsl:sequence select="$record[@of][*[@attr = 'φ'][not(self::void)]] ! eo:formation(eo:origin(string(@of)))/o[@name = 'φ'][not(@base = '∅')]"/>
  </xsl:function>
  <!--
  Whether a record binds to "φ" the very body the formation it copies
  declares, which is then no argument, since the formation computes it
  itself. phino spells such a body out when it joins the bytes two copies
  of the formation hold in it. phino may also name a formation after
  another one that differs from it only in the body, so the two bodies are
  compared. The bytes in the body may stand behind the guards, if any are
  given.
  -->
  <xsl:function name="eo:bodied" as="xs:boolean">
    <xsl:param name="record" as="element()?"/>
    <xsl:param name="guards" as="element(joined)*"/>
    <xsl:variable name="body" select="eo:body($record)"/>
    <xsl:sequence select="exists($body) and eo:written(normalize-space($record/*[@attr = 'φ']), $guards) = eo:declaration($body)"/>
  </xsl:function>
  <!--
  The guards that stand around the entire copy a record is, from the
  outermost one in, or nothing: the ones around everything "eo:marks" finds
  in the copy, such that the body of the record is the declared one behind
  the same guards. phino puts a guard on every symbol it writes in a copy
  when it joins the copy with a terminator. So one symbol without the guard
  says that the protocol answers something there, while an atom with the
  guard around the entire copy would throw. An argument is no such symbol
  when phino shared it, which means it had a name before the join, and the
  join keeps that name as it is. A guard the body alone carries says nothing
  about the entire copy. A symbol may have more guards of its own, so only
  as many are taken as all of them have.
  -->
  <xsl:function name="eo:shell" as="element(joined)*">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="kept" select="distinct-values($record/(@of, *[@attr != 'φ'][empty(key('eo:aliased', normalize-space(.), $eo:doc)[self::shared])]) ! eo:marks(normalize-space(.)))"/>
    <xsl:variable name="marks" select="distinct-values(($kept, $record/*[@attr = 'φ'] ! eo:marks(normalize-space(.))))"/>
    <xsl:variable name="guards" select="$kept[1] ! eo:guards(.)"/>
    <xsl:variable name="shells" as="array(element(joined)*)*" select="for $depth in 1 to count($guards) return [subsequence($guards, 1, $depth)]"/>
    <xsl:sequence select="$shells[every $mark in $marks satisfies eo:behind($mark, .?*)][eo:bodied($record, .?*)][1]?*"/>
  </xsl:function>
  <!--
  Every symbol, and all bytes with no symbol, that the protocol writes in an
  object, down to the bottom. The "site🌵" of an "if" is left out, since it
  only tells phino where the "if" stands.
  -->
  <xsl:function name="eo:marks" as="xs:string*">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="head" select="tokenize($path, '\.')[1]"/>
    <xsl:variable name="record" select="key('eo:recorded', $head, $eo:doc)[1]"/>
    <xsl:choose>
      <xsl:when test="matches($head, '^(𝜎|[0-9A-Fa-f-]{2})')">
        <xsl:sequence select="$head"/>
      </xsl:when>
      <xsl:when test="exists($record)">
        <xsl:sequence select="$record/(@of, *[not(@attr = 'site🌵')]) ! eo:marks(normalize-space(.))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$head ! eo:alias(.) ! eo:marks(.)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- Whether a symbol stands behind the guards, with no other guard before or between them. -->
  <xsl:function name="eo:behind" as="xs:boolean">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="guards" as="element(joined)*"/>
    <xsl:sequence select="deep-equal(subsequence(eo:guards($symbol), 1, count($guards)) ! eo:warning(.), $guards ! eo:warning(.))"/>
  </xsl:function>
  <!--
  The guards around a symbol, from the outermost one in. A guard is a joined
  symbol that raises a message on one of its sides. A bare ⊥ on a side is
  no guard, since it may only mean that the object there has no data.
  -->
  <xsl:function name="eo:guards" as="element(joined)*">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="guard" select="key('eo:joined', $symbol, $eo:doc)[1][eo:raised(.)]"/>
    <xsl:sequence select="$guard, $guard/(@left, @right)[not(. = $guard/@terminator)] ! eo:guards(string(.))"/>
  </xsl:function>
  <!--
  What makes two guards one: the condition, the side that raises, and the
  message it raises. The condition is the one the if tests, and not the name
  the guard gives it, since phino may bind one name twice.
  -->
  <xsl:function name="eo:warning" as="xs:string">
    <xsl:param name="guard" as="element(joined)"/>
    <xsl:sequence select="string-join((eo:condition($guard), if ($guard/@left = $guard/@terminator) then 'left' else 'right', $guard/@raised), ' ')"/>
  </xsl:function>
  <!--
  The tree of a copy behind guards: an if for each of them that takes the
  copy or what the guard raises. The arguments of the copy that carry the
  guards do not replace these ifs, since they are lazy, and the body may
  never read them.
  -->
  <xsl:function name="eo:guarded" as="element()">
    <xsl:param name="copy" as="element()"/>
    <xsl:param name="guards" as="element(joined)*"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($guards)">
        <xsl:sequence select="$copy"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="guard" select="$guards[1]"/>
        <xsl:variable name="raised" select="eo:computed(string($guard/@raised), $prefix)"/>
        <xsl:variable name="inner" select="eo:guarded($copy, tail($guards), $prefix)"/>
        <xsl:variable name="sides" select="if ($guard/@left = $guard/@terminator) then ($raised, $inner) else ($inner, $raised)"/>
        <xsl:sequence select="eo:picking(eo:value(eo:condition($guard), 'boolean'), $sides[1], $sides[2])"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- An object of the world as one line, with its arguments in the order of their names. -->
  <xsl:function name="eo:declaration" as="xs:string">
    <xsl:param name="object" as="element(o)"/>
    <xsl:variable name="base" select="string($object/@base)"/>
    <xsl:variable name="head" select="if (starts-with($base, '.')) then ($object/o[1] ! eo:declaration(.)) || $base else if ($base != '') then replace($base, '^ξ\.', '') else if (empty($object/o)) then upper-case(normalize-space($object)) else concat('⟦', $object/@loc, '⟧')"/>
    <xsl:sequence select="eo:sentence($head, $object[$base != '']/o[@as] ! concat(@as, '=', eo:declaration(.)))"/>
  </xsl:function>
  <!--
  An object of the protocol as one line, the way "eo:declaration" writes
  one of the world. A symbol phino made of bytes is those bytes, and so is
  one that has these bytes behind the guards, if any are given.
  -->
  <xsl:function name="eo:written" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="guards" as="element(joined)*"/>
    <xsl:variable name="head" select="tokenize($path, '\.')[1]"/>
    <xsl:variable name="record" select="if ($head = 'Φ') then () else eo:spelling($head)"/>
    <xsl:variable name="joined" select="key('eo:joined', $head, $eo:doc)[1][eo:warning(.) = $guards[1] ! eo:warning(.)]"/>
    <xsl:variable name="spelled" as="xs:string">
      <xsl:choose>
        <xsl:when test="exists($record/@of)">
          <xsl:sequence select="eo:sentence(eo:written(string($record/@of), $guards), $record/* ! concat(@attr, '=', if (self::datum) then upper-case(normalize-space(.)) else eo:written(normalize-space(.), $guards)))"/>
        </xsl:when>
        <xsl:when test="exists($joined)">
          <xsl:sequence select="string-join(($joined/@left, $joined/@right)[not(. = $joined/@terminator)] ! eo:written(., tail($guards)))"/>
        </xsl:when>
        <xsl:when test="starts-with($head, '𝜎') and eo:constant($head)">
          <xsl:sequence select="upper-case(eo:bytes($head))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="$head"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:sequence select="concat($spelled, substring($path, string-length($head) + 1))"/>
  </xsl:function>
  <!-- An object with its arguments in brackets, or alone when it has none. -->
  <xsl:function name="eo:sentence" as="xs:string">
    <xsl:param name="object" as="xs:string"/>
    <xsl:param name="args" as="xs:string*"/>
    <xsl:sequence select="if (empty($args)) then $object else concat($object, '(', string-join(sort($args), ', '), ')')"/>
  </xsl:function>
  <!-- The application reads the actual void and keeps the original arguments lazy. -->
  <xsl:function name="eo:callable-application" as="element()">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="input" select="eo:callable-input($record)"/>
    <xsl:variable name="bindings" select="subsequence($eo:inputs($input), 3)"/>
    <xsl:variable name="args" select="eo:binds($record)"/>
    <xsl:if test="empty($bindings) or not(deep-equal(sort($args/@attr ! string(.)), sort($bindings ! substring-before(., ':')))) or exists($args[self::void])">
      <xsl:sequence select="eo:taint('application', $prefix || ' has no complete application of the void')"/>
    </xsl:if>
    <xsl:if test="exists(eo:origins($args)[not(eo:constant(.))] ! eo:params(.))">
      <xsl:sequence select="eo:taint('application', $prefix || ' has an argument that depends on a captured record')"/>
    </xsl:if>
    <xsl:variable name="applied" as="element()*">
      <xsl:for-each select="$bindings">
        <xsl:variable name="name" select="substring-before(., ':')"/>
        <xsl:variable name="position" select="substring-after(., ':')"/>
        <xsl:sequence select="eo:calling('new Bind', (if ($position = '') then eo:quoted(eo:unveiled($name)) else eo:raw($position), eo:lazily(eo:bound($args[@attr = $name], $prefix))))"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="eo:calling('new PhApplication', (eo:object($input), $applied))"/>
  </xsl:function>
  <!--
  The formation of the world a record copies, when the record spells the
  copy out as a formation of its own, with no object and no λ, or
  nothing. phino writes every formation nested in such a copy as a path
  to the one the world declares, which ends in the name the record binds
  it to, so the rest of that path is the formation the record copies,
  when every such path agrees on it. A path a void holds is no such one,
  since it says where the argument is declared, even when it ends in the
  name of that void.
  -->
  <xsl:function name="eo:prototype" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:variable name="found" select="distinct-values($record[self::formed][empty(@of | @λ)]/ref[not(starts-with(@attr, 'v🌵'))][starts-with(normalize-space(.), 'Φ.')][ends-with(normalize-space(.), concat('.', @attr))] ! substring(normalize-space(.), 1, string-length(normalize-space(.)) - string-length(@attr) - 1))"/>
    <xsl:sequence select="$found[count($found) = 1]"/>
  </xsl:function>
  <!--
  The tree of the formation of the world a record copies, as
  "eo:prototype" finds it: the object "eo:dispatched" builds of its path,
  when the formation is inside the formation of the entry or right under
  the root of the universe, or the formation taken off the "ρ" the
  record binds otherwise, since a copy of it taken off the root would
  have no "ρ" at all. A fresh copy of the formation of the entry itself
  is taken off that "ρ" too, since the atom is the "φ" of that formation
  and reaches only the copy it lives in.
  -->
  <xsl:function name="eo:declared" as="element()">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="path" select="eo:prototype($record)"/>
    <xsl:variable name="parent" select="$record/*[@attr = 'ρ'][1]"/>
    <xsl:choose>
      <xsl:when test="(eo:inside(eo:unstubbed($path)) or count(tokenize($path, '\.')) = 2) and not(eo:unstubbed($path) = $locator and exists($parent))">
        <xsl:sequence select="eo:dispatched($path, $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($parent)">
        <xsl:sequence select="eo:take(eo:bound($parent, $prefix), eo:spelled(tokenize($path, '\.')[last()]))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('copy', concat($prefix, ' copies the formation ', $path, ' with no ρ, so the atom cannot build it'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  Whether a path names the formation of the entry, and the atom may take a
  fresh copy of it off the root of the universe. Only the top object of a
  source needs no "ρ" of any other object. When phino feeds the sides of a
  choice to an object nobody knows, the atom would build both sides at
  once, with arguments that EO may never read. So such a protocol is good
  only when "eo:object-root" or "eo:choice-root" finds the choice in it.
  -->
  <xsl:function name="eo:renewed" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="$path = $locator and $locator = $top and (empty($eo:doc//fed) or exists((eo:object-root($eo:run), eo:choice-root($eo:run))))"/>
  </xsl:function>
  <!-- Whether a path names the formation of the entry or an object inside it. -->
  <xsl:function name="eo:inside" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="$path = $locator or starts-with($path, concat($locator, '.'))"/>
  </xsl:function>
  <!--
  The tree of an object inside the formation of the entry, as a chain of
  takes off the "ρ" of the atom, since the atom is the "φ" of that
  formation. The formation itself, unless "eo:renewed" allows a fresh copy
  of it, and anything inside its "φ", which the patching drops, the atom
  cannot reach.
  -->
  <xsl:function name="eo:inner" as="element()">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="names" select="tokenize(substring-after($path, concat($locator, '.')), '\.')"/>
    <xsl:if test="empty($names) or $names[1] = ('φ', 'body🌵')">
      <xsl:sequence select="eo:taint('application', concat($prefix, ' reaches ', $path, ', which is inside ', $locator))"/>
    </xsl:if>
    <xsl:sequence select="fold-left($names, $eo:self, eo:take#2)"/>
  </xsl:function>
  <!-- The name of the method and the field of the object a record applies, which is its meta, with no dot in it, since Java forbids one. -->
  <xsl:function name="eo:slot" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="translate($meta, '·', '_')"/>
  </xsl:function>
  <!--
  The tree of one argument a record binds. A side of an if that cannot be
  built without the "φ" of another object, as "eo:forcing" tells, is an
  object that is built only when somebody asks it for anything, the way EO
  does, since the if may take its other side, and working out that "φ" may
  never end.
  -->
  <xsl:function name="eo:bound" as="element()">
    <xsl:param name="bind" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="tree" select="eo:bind($bind, $prefix)"/>
    <xsl:sequence select="if (eo:sided($bind) and empty($tree/self::lazy) and eo:forcing(normalize-space($bind))) then eo:lazily($tree) else $tree"/>
  </xsl:function>
  <!-- Whether an argument is a side of an if. -->
  <xsl:function name="eo:sided" as="xs:boolean">
    <xsl:param name="bind" as="element()"/>
    <xsl:sequence select="exists($bind[self::ref or self::meta][@attr = ('v🌵left', 'v🌵right')]) and ends-with($bind/../@of, '.if')"/>
  </xsl:function>
  <!--
  Whether an object cannot be built without the "φ" of another one: its
  path takes an attribute off a formation of the world that declares none
  by that name, so that only the "φ" of the formation can give it, or its
  record applies an object of such a path, or binds one as an argument that
  is no side of an if.
  -->
  <xsl:function name="eo:forcing" as="xs:boolean" cache="yes">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="names" select="tokenize($path, '\.')"/>
    <xsl:variable name="inner" select="string-join($names[position() lt last()], '.')"/>
    <xsl:choose>
      <xsl:when test="$path = '' or $names[1] = 'Φ'">
        <xsl:sequence select="false()"/>
      </xsl:when>
      <xsl:when test="$inner = ''">
        <xsl:variable name="record" select="if (eo:path($path) = '') then eo:record($path)[empty(@λ)] else ()"/>
        <xsl:sequence select="some $part in (eo:path($path), $record/@of, $record/(ref, meta)[@attr != 'ρ'][not(eo:sided(.))]) ! normalize-space(.) satisfies eo:forcing($part)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="origin" select="eo:origin($inner)"/>
        <xsl:variable name="formation" select="if ($origin = '') then () else eo:formation($origin)"/>
        <xsl:variable name="name" select="eo:spelled($names[last()])"/>
        <xsl:sequence select="(exists($formation) and $name != 'ρ' and empty($formation/o[@name = $name]) and empty(eo:formation(concat($origin, '.', $name)))) or eo:forcing($inner)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The tree of the object an argument names, built right away. -->
  <xsl:function name="eo:bind" as="element()">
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
        <xsl:sequence select="eo:taint('application', concat($prefix, ' binds ', $bind/@attr, ' to a ', name($bind), ', which the atom cannot build'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The tree of a path the protocol writes: an object of the world, outside
  the entry, or a record, with the attributes taken off it one by one.
  The formation of the entry itself is a fresh copy taken off the root of
  the universe, when "eo:renewed" allows it.
  A path that names the fork of an atom, through the attributes records
  bind, is that fork, and the attributes after it are taken off the side
  the fork takes. A path that takes "left🌵" or "right🌵" off such a fork,
  or off an if, names that side alone, whatever its condition takes, so
  it is the argument the copy binds to that side, as "eo:member" finds
  it, or the side "eo:branched" builds of the fork. A "ρ" taken off a
  formation the protocol spells out is what the formation binds to it, so
  the formation, which the world may not declare, is not built at all. A
  symbol is the object a copy reads it as, as "eo:argument" builds it.
  -->
  <xsl:function name="eo:dispatched" as="element()">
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
      <xsl:when test="ends-with($raw, '.ρ') and eo:member($raw) != '' and exists(eo:record(eo:member(replace($raw, '\.ρ$', '')))[empty(@of)])">
        <xsl:sequence select="eo:computed(eo:member($raw), $prefix)"/>
      </xsl:when>
      <xsl:when test="eo:renewed($path)">
        <xsl:sequence select="eo:global($path)"/>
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
        <xsl:sequence select="eo:take(eo:dispatched(replace($raw, '\.[^.]*$', ''), $prefix), eo:spelled(tokenize($raw, '\.')[last()]))"/>
      </xsl:when>
      <xsl:when test="matches($raw, '^𝜎\d+$')">
        <xsl:sequence select="eo:argument($raw)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:computed($raw, $prefix)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The object a void is, as a chain of takes off the atom. -->
  <xsl:function name="eo:object" as="element()">
    <xsl:param name="void" as="xs:string"/>
    <xsl:sequence select="fold-left(tokenize($eo:inputs($void)[1], '\.'), $eo:self, eo:taking#2)"/>
  </xsl:function>
  <!--
  The name of an attribute the way the program that runs knows it. The
  planting gives a helper the parser lifted out of the body of a formation
  with a stub a trailing 🌵 in the copy phino reads. A named local value
  gets two. Both spellings are confined to the copy.
  -->
  <xsl:function name="eo:spelled" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace(replace($name, '^(a🌵.+)🌵$', '$1'), '🌵🌵$', '')"/>
  </xsl:function>
  <!--
  A runtime lookup in Java. Only the protocol names the sides of a fork.
  If neither "eo:member" nor "eo:branched" resolved a side, the entry
  must stay in EO.
  -->
  <xsl:function name="eo:take" as="element()">
    <xsl:param name="object" as="element()"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:if test="$name = $eo:fork-sides">
      <xsl:sequence select="eo:taint('application', concat('The entry ', $number, ' cannot take the symbolic fork side ', $name, ' at runtime'))"/>
    </xsl:if>
    <xsl:sequence select="eo:taking($object, replace($name, '^s🌵(.+)-[0-9]+$', '$1'))"/>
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
  <xsl:function name="eo:global" as="element()">
    <xsl:param name="object" as="xs:string"/>
    <xsl:sequence select="if ($object = 'Φ.l🌵.throw') then eo:calling('new PhTerminator', ()) else fold-left(tokenize(substring-after($object, 'Φ.'), '\.') ! eo:spelled(.), eo:raw('Phi.Φ'), eo:take#2)"/>
  </xsl:function>
  <!--
  The tree of a symbol as an object a copy takes: a void and a copy as they
  are, anything else wrapped back into an object.
  -->
  <xsl:function name="eo:argument" as="element()">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (map:contains($eo:voids, $symbol)) then eo:object($symbol) else eo:value($symbol, 'Phi')"/>
  </xsl:function>
  <!--
  The tree of a symbol as an argument a copy takes: a void as it is, since
  taking it computes nothing, and anything else built only when the copy
  reads it.
  -->
  <xsl:function name="eo:passed" as="element()">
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
  The tree of the object a symbol the λ of a stub minted stands for the
  dataization of: the formation of the stub, reached from the root of the
  universe, or taken off its "ρ" when the stub dataized one, with every
  void of it bound to the operand the stub dataized for it. An operand is
  wrapped back into the carrier the stub names for it, the way the planting
  wraps a void, so that the body of the formation dispatches on it as it
  would on a literal, and the call computes the same bytes whether that
  formation became an atom or stayed in EO.
  -->
  <xsl:function name="eo:stubbed" as="element()">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="stub" select="$eo:stubs(eo:lambda($symbol))"/>
    <xsl:variable name="takes" select="$stub[position() gt 1]"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:if test="count($operands) != count($takes)">
      <xsl:sequence select="eo:taint('application', concat('The symbol ', $symbol, ' of the entry ', $number, ' has ', count($operands), ' operands, while ', eo:lambda($symbol), ' takes ', count($takes)))"/>
    </xsl:if>
    <xsl:variable name="held" select="starts-with($takes[1], 'ρ:')"/>
    <xsl:variable name="object" select="if ($held) then eo:taking(eo:wrapped($operands[1], substring-after($takes[1], ':')), tokenize($stub[1], '\.')[last()]) else eo:global($stub[1])"/>
    <xsl:variable name="binds" select="for $i in (if ($held) then 2 else 1) to count($takes) return eo:calling('new Bind', (eo:quoted(eo:unveiled(substring-before($takes[$i], ':'))), eo:lazy($operands[$i], eo:wrapped($operands[$i], substring-after($takes[$i], ':')))))"/>
    <xsl:sequence select="if (empty($binds)) then $object else eo:calling('new PhApplication', ($object, $binds))"/>
  </xsl:function>
  <!--
  The tree of an argument of a call, built only when the object of the call
  reads it, because EO computes an argument only then, and an object such as
  "false.and" never reads its own. A constant costs nothing to build and stays
  as it is.
  -->
  <xsl:function name="eo:lazy" as="element()">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="if (eo:constant($token)) then $value else eo:lazily($value)"/>
  </xsl:function>
  <!-- The tree of a token as the object of a carrier, the way "Data.ToPhi" and the library make one of data. -->
  <xsl:function name="eo:wrapped" as="element()">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="carrier" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$carrier = 'number'">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:value($token, 'double'))"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bool'">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:value($token, 'boolean'))"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bytes'">
        <xsl:sequence select="eo:value($token, 'Phi')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'string'">
        <xsl:sequence select="eo:calling('new PhApplication', (eo:global('Φ.string'), eo:quoted('φ'), eo:value($token, 'Phi')))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('application', concat('The operand ', $token, ' of the entry ', $number, ' is wrapped as a ', $carrier, ', which is no carrier'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
