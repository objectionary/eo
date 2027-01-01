<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_copies" version="3.0">
  <!--
  Here we build the tree of a copy phino deferred or put a symbol in the
  place of where it cut a loop, and tell when such a copy is the entry
  itself, one level deeper, which "_levels.xsl" then computes in Java.
  -->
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
      <xsl:sequence select="eo:taint('copy', concat('The deferred symbol ', $copy/@symbol, ' of the entry ', $number, ' has the argument ', @attr, ', which is no symbol'))"/>
    </xsl:for-each>
    <xsl:sequence select="$copy/with/*[not(@attr = 'site🌵')]"/>
  </xsl:function>
  <!--
  The tree of a copy, which phino deferred or put a symbol in the place of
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
  <xsl:function name="eo:copied" as="element()">
    <xsl:param name="deferred" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($deferred)"/>
    <xsl:variable name="again" select="eo:repeated($deferred)"/>
    <xsl:variable name="prefix" select="concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:variable name="object" select="if (exists($entered)) then eo:computed($entered, $prefix) else if (exists($again/@meta)) then eo:computed(string($deferred/@object), $prefix) else eo:stopped($deferred)"/>
    <xsl:sequence select="if (exists($again)) then eo:lazily(eo:next($object)) else $object"/>
  </xsl:function>
  <!--
  The record of the copy a cut stands for the data of, when that copy is
  the entry itself, one level deeper, as "eo:again" tells, or nothing.
  The copy is the one "eo:entered" finds, or, when it finds none, the
  object phino names for a cut it made right where it dataized that
  object, as it does in the frame of an operand, with nothing but "φ"
  taken after it, so that the data of the cut is the data of the copy.
  phino may name that object by a path, such as an attribute taken off
  another copy, and list the arguments beside it. No record of the
  protocol spells out such a copy, so one is made here of the two.
  -->
  <xsl:function name="eo:repeated" as="element()?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($copy)"/>
    <xsl:variable name="cut" select="$copy[self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')][@object]"/>
    <xsl:variable name="path" as="element()">
      <applied of="{$cut/@object}">
        <xsl:sequence select="$cut/with/*"/>
      </applied>
    </xsl:variable>
    <xsl:sequence select="(if (exists($entered)) then eo:record($entered) else if (contains($cut/@object, '.')) then $path else $cut ! eo:record(string(@object)))[eo:again(.)]"/>
  </xsl:function>
  <!--
  The metas of the copies a symbol is the data of, outermost first. phino
  boxes the "φ" of a copy when it goes on to dataize the copy, so what the
  dataization comes down to is the data of the copy. Only a symbol phino
  computed inside that dataization counts, since any other one is there
  before the copy is. The run itself dataizes the entry, which is no copy
  the entry makes, so it does not count either.
  -->
  <xsl:function name="eo:dataized" as="xs:string*" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="computed" select="(key('eo:joined', $symbol, $eo:doc), key('eo:minted', $symbol, $eo:doc))"/>
    <xsl:sequence select="distinct-values($computed/ancestor::dataize[not(. is $eo:run)][manufactured[last()][normalize-space(.) = $symbol]]/boxed[matches(., '^\s*[^.]+\.φ\s*$')] ! substring-before(normalize-space(.), '.φ'))"/>
  </xsl:function>
  <!--
  Whether the copy a cut stands for is the entry itself, one level
  deeper: it copies the very object the entry copies, as "eo:alike"
  tells, binds the same voids of it and no "ρ", and the atom keeps no
  record of a call, as "eo:kept" explains, which a level would have to
  keep of its own.
  -->
  <xsl:function name="eo:again" as="xs:boolean">
    <xsl:param name="copy" as="element()?"/>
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
      <xsl:when test="$one = $two or deep-equal(eo:dispatched($one, 'The copy a cut stands for'), eo:dispatched($two, 'The copy the entry is'))">
        <xsl:sequence select="true()"/>
      </xsl:when>
      <xsl:when test="count($left) gt 1 and count($right) gt 1">
        <xsl:sequence select="$left[last()] = $right[last()] and eo:alike(string-join($left[position() lt last()], '.'), string-join($right[position() lt last()], '.'))"/>
      </xsl:when>
      <xsl:when test="exists($first) and exists($second)">
        <xsl:sequence select="deep-equal($first/* ! (name() || ' ' || @attr), $second/* ! (name() || ' ' || @attr)) and eo:alike(string($first/@of), string($second/@of)) and (every $index in 1 to count($first/*) satisfies $first/*[$index] ! (if (self::meta or self::ref) then eo:alike(normalize-space(.), normalize-space($second/*[$index])) else normalize-space(.) = normalize-space($second/*[$index])))"/>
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
        <xsl:variable name="built" select="eo:computed($meta, 'The copy a cut stands for')"/>
        <xsl:sequence select="$meta[count(($built, eo:records($built, ()))/descendant-or-self::*) gt 0]"/>
        <xsl:catch errors="eo:taint"/>
      </xsl:try>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:forwarded" as="xs:boolean">
    <xsl:param name="of" as="xs:string"/>
    <xsl:param name="bindings" as="element()*"/>
    <xsl:variable name="calls" select="$eo:entry-formation/o[@name = 'φ']/descendant-or-self::o[@base = $of][count(o) = count($bindings)][ancestor::o[not(@base)][1] is $eo:entry-formation]"/>
    <xsl:sequence select="some $call in $calls satisfies (every $arg in $bindings satisfies $eo:voids(normalize-space($arg))[2] = 'object' and $call/o[@as = $arg/@attr][empty(o)]/@base = ('ξ.' || $eo:voids(normalize-space($arg))[1]))"/>
  </xsl:function>
  <xsl:function name="eo:fresh" as="xs:boolean">
    <xsl:param name="of" as="xs:string"/>
    <xsl:param name="bindings" as="element()*"/>
    <xsl:variable name="target" select="if ($of = $locator) then $eo:entry-formation else eo:formation($of)"/>
    <xsl:variable name="names" select="$target[empty(ancestor::o)]/o[@base = '∅']/@name"/>
    <xsl:sequence select="exists($bindings) and (every $arg in $bindings satisfies starts-with($arg/@attr, 'v🌵')) and deep-equal(sort($bindings/@attr ! string(.)), sort($names ! string(.))) and ($of = $locator or eo:forwarded($of, $bindings))"/>
  </xsl:function>
  <!--
  A loop cut while evaluating the decoration of a recorded fork side.
  The memory at the cut names the branch result, and the fabrication
  must bind that same result to the side named in the dispatch.
  -->
  <xsl:function name="eo:projected" as="xs:string?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="cut" select="$copy[self::looped][@by = 'evaluate'][matches(@dispatch, '^(φ\.)*(left|right)🌵\.φ$')]"/>
    <xsl:variable name="side" select="tokenize($cut/@dispatch, '\.')[last() - 1]"/>
    <xsl:variable name="path" select="$cut ! eo:path(string(@at))"/>
    <xsl:if test="ends-with($path, '.φ')">
      <xsl:variable name="branch" select="replace($path, '\.φ$', '')"/>
      <xsl:variable name="memory" select="key('eo:aliased', $branch, $eo:doc)[self::remembered][@of = $branch][ends-with(@as, '.' || $side)][. &lt;&lt; $copy]"/>
      <xsl:if test="exists($memory[eo:fabricated(replace(@as, '\.[^.]+$', ''))/@*[name() = substring-before($side, $eo:cactoos)] = $branch])">
        <xsl:sequence select="eo:undecorated($branch)"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!--
  A decoration has the data of its owner. Follow those decorations back
  through fabricated results to the copy the atom can actually build.
  -->
  <xsl:function name="eo:undecorated" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="path" select="eo:path($meta)"/>
    <xsl:variable name="firing" select="eo:fabricating($meta)"/>
    <xsl:sequence select="if (ends-with($path, '.φ')) then eo:undecorated(replace($path, '(\.φ)+$', '')) else if (exists($firing)) then eo:undecorated($firing) else $meta"/>
  </xsl:function>
  <!--
  The tree of a copy phino deferred or cut, as "eo:copied" explains,
  when it stands for no copy "eo:entered" names. An "opaque" record
  names an attribute of a symbol, so the object itself does the lookup.
  -->
  <xsl:function name="eo:stopped" as="element()">
    <xsl:param name="deferred" as="element()"/>
    <xsl:if test="$deferred[self::looped][empty(@object)]">
      <xsl:sequence select="eo:taint('loop', concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number, ' stands for a cut phino names no object of'))"/>
    </xsl:if>
    <xsl:variable name="raw" select="string(($deferred/@object, $deferred[not(self::looped)]/@of)[1])"/>
    <xsl:variable name="of" select="eo:unstubbed($raw)"/>
    <xsl:variable name="names" select="tokenize(substring-after($of, concat($locator, '.')), '\.')"/>
    <xsl:variable name="subject" select="concat('The ', name($deferred), ' symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:variable name="meta" select="tokenize($raw, '\.')[1] != 'Φ'"/>
    <xsl:variable name="sides" select="if ($meta) then eo:sides($raw) else ()"/>
    <xsl:variable name="bindings" select="if (exists($sides)) then () else eo:arguments($deferred)"/>
    <xsl:variable name="args" as="element()*">
      <xsl:for-each select="$bindings">
        <xsl:variable name="value" select="eo:bound(., 'The argument ' || @attr || ' of the ' || name($deferred) || ' symbol ' || $deferred/@symbol || ' of the entry ' || $number)"/>
        <xsl:sequence select="eo:calling('new Bind', (eo:quoted(eo:unveiled(@attr)), if (self::symbol and $eo:voids(normalize-space(.))[2] = 'object') then eo:lazily($value) else $value))"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:variable name="object" as="element()">
      <xsl:choose>
        <xsl:when test="exists($sides)">
          <xsl:sequence select="eo:forked(($sides, eo:arguments($deferred)), $subject)"/>
        </xsl:when>
        <xsl:when test="$meta and not(contains($raw, '.')) and eo:path($raw) = '' and exists(eo:record($raw)) and empty(eo:record($raw)/(@of | @λ)) and empty(eo:prototype(eo:record($raw)))">
          <xsl:variable name="record" select="eo:record($raw)"/>
          <xsl:variable name="local" select="if ($deferred/self::deferred and empty($bindings)) then eo:local-copy($record) else ()"/>
          <xsl:choose>
            <xsl:when test="exists($local)">
              <xsl:variable name="bound" select="$record/*[starts-with(@attr, 'v🌵')]"/>
              <xsl:sequence select="eo:calling('new PhApplication', (eo:dispatched($local, $subject), $bound ! eo:calling('new Bind', (eo:quoted(eo:unveiled(@attr)), eo:lazily(eo:bound(., $subject))))))"/>
            </xsl:when>
            <xsl:otherwise>
              <xsl:sequence select="eo:taint('copy', concat($subject, ' copies the formation ', $of, ', which no object of the world declares'))"/>
            </xsl:otherwise>
          </xsl:choose>
        </xsl:when>
        <xsl:when test="$meta">
          <xsl:sequence select="eo:dispatched($raw, $subject)"/>
        </xsl:when>
        <xsl:when test="$deferred/self::deferred and empty($names) and eo:fresh($of, $bindings)">
          <xsl:sequence select="eo:global($of)"/>
        </xsl:when>
        <xsl:when test="empty($names)">
          <xsl:sequence select="eo:taint('copy', concat($subject, ' copies ', $of, ', which is not inside ', $locator))"/>
        </xsl:when>
        <xsl:when test="$names[1] = ('φ', 'body🌵')">
          <xsl:sequence select="eo:taint('copy', concat($subject, ' copies ', $of, ', which the atom replaces'))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="fold-left($names ! eo:spelled(.), $eo:self, eo:take#2)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:variable name="applied" select="if (exists($sides) or ($meta and empty($args))) then $object else eo:calling('new PhApplication', ($object, $args))"/>
    <xsl:variable name="projection" select="eo:projected($deferred)"/>
    <xsl:sequence select="if (exists($projection)) then eo:dispatched($projection, $subject) else fold-left(tokenize(replace(string($deferred/@dispatch), '(^|\.)φ(\.φ)*$', ''), '\.')[. != ''] ! eo:spelled(.), $applied, eo:take#2)"/>
  </xsl:function>
  <!--
  A deferred formation without an explicit target may still have a
  parent that names the helper. Take only a unique child of this entry
  whose declared body and voids agree with the protocol (#10448).
  -->
  <xsl:function name="eo:local-copy" as="xs:string?">
    <xsl:param name="record" as="element()"/>
    <xsl:if test="$record[self::formed][meta[@attr = 'φ']][meta[@attr = 'ρ']][*[starts-with(@attr, 'v🌵')]][empty(void)]">
      <xsl:variable name="parent" select="eo:record(normalize-space($record/meta[@attr = 'ρ']))"/>
      <xsl:variable name="body" select="eo:written(normalize-space($record/meta[@attr = 'φ']), ())"/>
      <xsl:variable name="args" select="sort($record/*[not(@attr = 'φ')]/@attr ! string(.))"/>
      <xsl:variable name="children" select="$parent[eo:prototype(.) = $locator]/ref[normalize-space(.) = concat($locator, '.', @attr)] ! eo:formation(normalize-space(.))"/>
      <xsl:variable name="matches" select="$children[deep-equal(sort(o[@base = '∅']/@name ! string(.)), $args)][o[@name = 'φ'][eo:declaration(.) = $body]]"/>
      <xsl:sequence select="$matches[count($matches) = 1]/@loc ! string(.)"/>
    </xsl:if>
  </xsl:function>
</xsl:stylesheet>
