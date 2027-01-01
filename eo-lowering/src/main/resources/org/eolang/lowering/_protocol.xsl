<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_protocol" version="3.0">
  <!--
  Here we look things up in the protocol phino wrote for one entry: the
  keys that find its records by symbol and by meta, the place of a record
  in the tree of ifs, the firing it belongs to, the record that spells out
  the object a meta names, and what a symbol was minted from. Nothing here
  writes Java. A stylesheet that includes this one reads the protocol as
  its input, keeps it in the variable "eo:doc", keeps its run in
  "eo:run", and keeps the leaves of its tree of ifs in "eo:leaves".
  -->
  <xsl:key name="eo:minted" match="minted" use="@symbol"/>
  <xsl:key name="eo:joined" match="joined" use="@symbol"/>
  <xsl:key name="eo:number" match="dataized[@number] | symbolized[@number]" use="upper-case(normalize-space(.))"/>
  <xsl:key name="eo:deferred" match="deferred | looped[@symbol] | fed | opaque" use="@symbol"/>
  <xsl:key name="eo:fabricated" match="fabricated" use="@meta"/>
  <xsl:key name="eo:recorded" match="applied | formed" use="@meta"/>
  <xsl:key name="eo:written" match="o[@loc]" use="@loc"/>
  <xsl:key name="eo:aliased" match="answered | morphed | bound | shared | evaluated | remembered[@meta]" use="@meta"/>
  <xsl:key name="eo:aliased" match="remembered[not(@meta)]" use="@of"/>
  <xsl:key name="eo:emptied" match="emptied" use="@meta"/>
  <xsl:key name="eo:binding" match="bound" use="@meta"/>
  <xsl:key name="eo:dataization" match="manufactured | dataized" use="@meta"/>
  <xsl:key name="eo:memoized" match="memoized" use="key('eo:recorded', @of)[1][self::formed][@of] ! eo:copy(.)"/>
  <xsl:key name="eo:over" match="applied[@of = 'Φ.bytes'][count(symbol) = 1]" use="normalize-space(symbol)"/>
  <!--
  The decisions above an element of the protocol, from the outermost fork
  in: the condition of every fork whose side the element stands inside,
  with "+" when that side is the left one and "-" when it is the right one.
  -->
  <xsl:function name="eo:where" as="xs:string*">
    <xsl:param name="element" as="element()"/>
    <xsl:sequence select="$element/ancestor-or-self::*[self::left or self::right] ! concat(../@on, $eo:signs(local-name()))"/>
  </xsl:function>
  <!--
  Whether an element of the protocol stands on the flow of a leaf, which
  is so when every side it stands inside is above the leaf as well.
  -->
  <xsl:function name="eo:on" as="xs:boolean">
    <xsl:param name="element" as="element()"/>
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="empty($element/ancestor::*[self::left or self::right] except $leaf/ancestor-or-self::*)"/>
  </xsl:function>
  <!-- A place in the tree of ifs, which is a list of decisions, as one string. -->
  <xsl:function name="eo:place" as="xs:string">
    <xsl:param name="decisions" as="xs:string*"/>
    <xsl:sequence select="string-join($decisions, ' ')"/>
  </xsl:function>
  <!--
  Whether the run is still open where a leaf starts,
  as it is when a fork split the flow inside it, so that it closes inside
  the leaf. Every dataization still open inside it where the leaf starts
  closes inside the leaf as well, each with the record of what it came
  down to, and these records stand before the record of the root,
  innermost first.
  -->
  <xsl:function name="eo:split" as="xs:boolean">
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="exists($eo:run intersect $leaf/ancestor::*)"/>
  </xsl:function>
  <!-- The number of dataizations still open inside the run where a leaf starts. -->
  <xsl:function name="eo:opened" as="xs:integer">
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="count(eo:open($leaf) intersect $eo:run//dataize)"/>
  </xsl:function>
  <!--
  The dataizations still open where a side starts, innermost first. A side
  no side encloses starts with every dataization above it open. A side
  inside another one starts with those that opened inside the enclosing
  side after it started, and then with those open where the enclosing side
  started, less as many of them as the enclosing side closed before the
  fork, since every record of a closing closes the innermost one open.
  -->
  <xsl:function name="eo:open" as="element()*">
    <xsl:param name="side" as="element()"/>
    <xsl:variable name="enclosing" select="$side/ancestor::*[self::left or self::right][1]"/>
    <xsl:choose>
      <xsl:when test="empty($enclosing)">
        <xsl:sequence select="reverse($side/ancestor::dataize)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="(reverse($side/ancestor::dataize[. &gt;&gt; $enclosing]), subsequence(eo:open($enclosing), count($enclosing/(manufactured | dataized)[. &lt;&lt; $side]) + 1))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The firing a record belongs to: the one it stands inside, or, when it
  stands right inside a side, the one that went on after the fork: the
  firing of the fork itself when no dataization closed before the
  record, and otherwise the one the last dataization that closed before
  the record belongs to, which is the one its record stands inside, or
  belongs to the same way when that record stands right inside a side.
  -->
  <xsl:function name="eo:firing" as="element()">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="closed" select="count($record/preceding-sibling::*[self::manufactured or self::dataized])"/>
    <xsl:choose>
      <xsl:when test="$record/parent::evaluate">
        <xsl:sequence select="$record/.."/>
      </xsl:when>
      <xsl:when test="$closed = 0">
        <xsl:sequence select="$record/../../.."/>
      </xsl:when>
      <xsl:when test="$closed &gt; count(eo:open($record/..))">
        <xsl:sequence select="eo:taint('protocol', concat('The entry ', $number, ' closes a dataization on ', eo:flow($record/..), ' that it never opened'))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:firing(eo:open($record/..)[$closed])"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The input named by a callable planted for this entry. -->
  <xsl:function name="eo:callable-input" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:sequence select="$record/@λ[. = $eo:callables] ! string(.)"/>
  </xsl:function>
  <!--
  The arguments a record of the protocol binds, without the "ρ" it binds,
  which the atom leaves out. The object a record copies is taken off
  another object, and the take gives it a "ρ" already, which the runtime
  never lets a copy rebind, so a "ρ" bound to it again changes nothing.
  The "site🌵" the siting gives to every "if" is left out too, since it
  only tells phino where the "if" stands, and the program that runs has
  no such attribute.
  -->
  <xsl:function name="eo:binds" as="element()*">
    <xsl:param name="record" as="element()?"/>
    <xsl:sequence select="$record/*[not(@attr = ('ρ', 'site🌵'))]"/>
  </xsl:function>
  <!-- A record is the entry when it spells out the formation with the λ of the entry. -->
  <xsl:function name="eo:entry" as="xs:boolean">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="formed" select="($eo:doc//formed[@meta = $meta])[1]"/>
    <xsl:sequence select="exists($formed/@λ) and $eo:stubs(string($formed/@λ))[1] = $locator"/>
  </xsl:function>
  <!--
  The meta a path names, when every attribute it takes off a meta is one
  the record of that meta binds to another meta, or nothing. A meta that
  is only an alias of a path names what that path names. An attribute
  taken off a formation with a λ is what the λ answers, which no record
  spells out, so such a path names nothing. A "left🌵" or a "right🌵"
  taken off a copy of a fork, or of an if, which hands both of its
  voids to a fork, is the argument the copy binds to the void of that
  side, since the fork names its sides after its voids.
  -->
  <xsl:function name="eo:member" as="xs:string" cache="yes">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="names" select="tokenize($path, '\.')"/>
    <xsl:choose>
      <xsl:when test="empty($names)">
        <xsl:sequence select="''"/>
      </xsl:when>
      <xsl:when test="count($names) = 1 and eo:path($path) != ''">
        <xsl:sequence select="eo:member(eo:path($path))"/>
      </xsl:when>
      <xsl:when test="count($names) = 1">
        <xsl:sequence select="$path"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="holder" select="eo:member(string-join($names[position() lt last()], '.'))"/>
        <xsl:variable name="bind" select="eo:record($holder)[empty(@λ)]/meta[@attr = ($names[last()], $names[last()][. = $eo:fork-sides] ! concat('v🌵', substring-before(., $eo:cactoos)))]"/>
        <xsl:sequence select="normalize-space(string($bind[1]))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of the fork of an atom a path names, followed by every
  argument bound to that fork in the order they were bound, so that the
  last one bound to a name is the one the fork holds, or nothing when
  the path names no such fork. An atom that answers a bool, such as
  "L_bytes_eq", answers "Φ.bool" with a formation of the λ "L_fork" as its
  "fork", which phino spells out as a record with that λ. The fork has a
  condition, "on🌵", and two sides, "left🌵" and "right🌵", which name its
  voids "v🌵left" and "v🌵right", as the fork that "true" and "false" give
  "bool" does. A record that applies a fork binds those voids. A fork
  whose sides open with a name of the formation around them, as
  "eo:scoped" tells, is one phino lifted an attribute over, such as the
  "if" of a bool, and the atom cannot reach its sides, so the path names
  no such fork either, and the attribute is taken off the fork itself.
  -->
  <xsl:function name="eo:sides" as="element()*" cache="yes">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="member" select="eo:member($path)"/>
    <xsl:variable name="record" select="if ($member = '') then () else eo:record($member)"/>
    <xsl:choose>
      <xsl:when test="$record/@λ = 'L_fork' and exists($record/*[@attr = $eo:fork-sides][self::meta][eo:scoped(normalize-space(.))])"/>
      <xsl:when test="$record/@λ = 'L_fork'">
        <xsl:sequence select="($record, $record/*)"/>
      </xsl:when>
      <xsl:when test="exists($record/@of) and empty($record/@λ) and tokenize($record/@of, '\.')[1] != 'Φ'">
        <xsl:variable name="inner" select="eo:sides(string($record/@of))"/>
        <xsl:sequence select="if (exists($inner)) then ($inner, $record/*) else ()"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of the protocol that spells out the object a meta names. A
  record that copies the object a copy phino memoized copies, with the
  same arguments, stands for the bytes phino memoized that copy as, when
  they are a symbol or a datum, since the λ of that copy answers them,
  and the atom has them computed already, while the copy would make the
  program compute them once again. The answer of a memo is spelled out
  with no memo asked, since phino may memoize a copy as that very copy.
  -->
  <xsl:function name="eo:record" as="element()?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:spelling($meta)"/>
    <xsl:sequence select="($record[@of] ! key('eo:memoized', eo:copy(.), $eo:doc) ! eo:spelling(string(@as))[@of = 'Φ.bytes' and count(*) = 1 and (symbol | datum)[@attr = 'φ']], $record)[1]"/>
  </xsl:function>
  <!--
  The record of the protocol that names the object one side of a joined
  symbol came to: the formation of the world that the protocol writes
  over the application of the bytes of that side, binding them to the
  "φ" of the object, or nothing, when no such record is there and the
  side stands for its bytes alone.
  -->
  <xsl:function name="eo:answer" as="element()?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="found" as="element()*">
      <xsl:for-each select="key('eo:over', $symbol, $eo:doc)">
        <xsl:sequence select="following-sibling::formed[1][@of][matches(@of, '^Φ\.')][not(starts-with(@of, $locator))][meta[@attr = 'φ'][normalize-space(.) = current()/@meta]]"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="$found[1]"/>
  </xsl:function>
  <!--
  The record of the protocol that spells out the object a meta names, as
  the protocol writes it. A meta that is only an answer, a morph, a
  binding, a share, an evaluation or a memory of another one stands for
  the object that other one names.
  -->
  <xsl:function name="eo:spelling" as="element()?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="key('eo:recorded', $meta, $eo:doc)[1]"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if (exists($record) or $alias = '' or contains($alias, '.')) then $record else eo:spelling($alias)"/>
  </xsl:function>
  <!--
  The object a record copies and every argument it binds, in one line,
  which two records share only when they copy one object with the same
  arguments.
  -->
  <xsl:function name="eo:copy" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:sequence select="string-join(($record/@of, $record/* ! concat(name(), ' ', @attr, ' ', normalize-space(.))), ' | ')"/>
  </xsl:function>
  <!--
  The path a meta stands for, when the alias that names
  it, or the one that names that one in turn, is an attribute taken off
  another meta, or nothing when it stands for a record.
  -->
  <xsl:function name="eo:path" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if (exists(key('eo:recorded', $meta, $eo:doc)) or $alias = '') then '' else if (contains($alias, '.')) then $alias else eo:path($alias)"/>
  </xsl:function>
  <!--
  The meta or path an alias gives another meta, or nothing: an answer, a
  morph, a binding or a share, which names the object it holds; an
  evaluation, which names what the λ of an object answered; or a memory,
  which names the object after "of" when it has a meta, otherwise after "as".
  -->
  <xsl:function name="eo:alias" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="normalize-space(key('eo:aliased', $meta, $eo:doc)[1] ! (if (self::remembered) then (@of[../@meta], @as)[1] else .))"/>
  </xsl:function>
  <!--
  The object phino fired a λ of to get the one a meta names, or nothing.
  The atom builds that object instead, when what the λ answered is a
  formation phino made up, such as the one it makes of the two sides of a
  fork, since no object of the world declares it.
  -->
  <xsl:function name="eo:fired" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="aliased" select="key('eo:aliased', $meta, $eo:doc)[1]"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if ($aliased/self::evaluated/@of) then string($aliased/@of) else if (exists(key('eo:recorded', $meta, $eo:doc)) or $alias = '' or contains($alias, '.')) then '' else eo:fired($alias)"/>
  </xsl:function>
  <!-- The fabrication a meta names, directly or through an evaluation or another alias. -->
  <xsl:function name="eo:fabricated" as="element(fabricated)?" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="fabric" select="key('eo:fabricated', $meta, $eo:doc)"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if (exists($fabric)) then $fabric else if ($alias != '' and not(contains($alias, '.')) and empty(key('eo:recorded', $meta, $eo:doc))) then eo:fabricated($alias) else ()"/>
  </xsl:function>
  <!-- The object whose firing produced a fabricated result that has no application record. -->
  <xsl:function name="eo:fabricating" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="if (empty(eo:record($meta)) and exists(eo:fabricated($meta))) then eo:fired($meta)[. != ''] else ()"/>
  </xsl:function>
  <!-- Whether the object a path names opens with a name only the formation around it knows. -->
  <xsl:function name="eo:scoped" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="head" select="tokenize($path, '\.')[1]"/>
    <xsl:variable name="of" select="key('eo:recorded', $head, $eo:doc)[1]/@of"/>
    <xsl:sequence select="matches($head, '^(ρ|[va]🌵.*)$') or (exists($of) and eo:scoped(string($of)))"/>
  </xsl:function>
  <!-- The firing that gives an application of an input its result. -->
  <xsl:function name="eo:callable-firing" as="element(evaluate)?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="key('eo:minted', $symbol, $eo:doc)[1]/parent::evaluate[exists(eo:callable-input(.))]"/>
  </xsl:function>
  <xsl:function name="eo:callable-record" as="element()" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:callable-firing($symbol)"/>
    <xsl:variable name="at" select="$firing/@at"/>
    <xsl:variable name="objects" select="($at, $firing/preceding-sibling::morph[@at = $at][1]/morphed[last()]/@meta) ! eo:record(string(.))"/>
    <xsl:variable name="record" select="$objects[@λ = $firing/@λ][1]"/>
    <xsl:if test="empty($record)">
      <xsl:sequence select="eo:taint('protocol', 'The application for ' || $symbol || ' of the entry ' || $number || ' has no recorded application at ' || $at)"/>
    </xsl:if>
    <xsl:sequence select="$record"/>
  </xsl:function>
  <!--
  The firing that minted a symbol, when its λ is a call that answers a
  record, or nothing.
  -->
  <xsl:function name="eo:recorded" as="element()?">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="minted" select="key('eo:minted', $symbol, $eo:doc)[1]"/>
    <xsl:if test="exists($minted)">
      <xsl:variable name="firing" select="eo:firing($minted)"/>
      <xsl:sequence select="$firing[exists($eo:operations[@λ = $firing/@λ][@fields])]"/>
    </xsl:if>
  </xsl:function>
  <!--
  The name of the field of the record a symbol reads, where the symbol was
  minted by a call that answers a record. phino mints the symbols of the
  fields one after another, right inside the firing, in the order
  the stub lists them, so a firing that minted another number of them, or
  minted one somewhere else, is one the atom cannot read.
  -->
  <xsl:function name="eo:field" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:recorded($symbol)"/>
    <xsl:variable name="fields" select="tokenize($eo:operations[@λ = $firing/@λ]/@fields, ' ')"/>
    <xsl:variable name="symbols" select="$firing/minted/@symbol ! string(.)"/>
    <xsl:if test="count($symbols) != count($fields) or not($symbol = $symbols)">
      <xsl:sequence select="eo:taint('protocol', concat('The firing of ', $firing/@λ, ' in the entry ', $number, ' mints ', string-join($symbols, ' and '), ' for the record of ', count($fields), ' fields, while it must mint ', $symbol, ' among one symbol for each field'))"/>
    </xsl:if>
    <xsl:sequence select="$fields[index-of($symbols, $symbol)]"/>
  </xsl:function>
  <!-- The number of a symbol, which is the order phino minted it in. -->
  <xsl:function name="eo:serial" as="xs:integer">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:if test="not(matches($symbol, '^𝜎\d+$'))">
      <xsl:sequence select="eo:taint('protocol', concat('The symbol ', $symbol, ' of the entry ', $number, ' has no number'))"/>
    </xsl:if>
    <xsl:sequence select="xs:integer(substring($symbol, 2))"/>
  </xsl:function>
  <!--
  The bytes of every symbol that is a constant, by the symbol: of every
  symbolized literal, and of every joined symbol "eo:settled" finds.
  -->
  <xsl:variable name="eo:constants" as="map(xs:string, xs:string)" select="eo:settled(map:merge($eo:doc//symbolized ! map:entry(string(@symbol), normalize-space(.)), map {'duplicates': 'use-first'}))"/>
  <!--
  The constants known, and every joined symbol that gives the same bytes
  whichever side its condition takes, again and again, until no new one
  comes, since a side may be such a symbol too. The condition of such a
  symbol decides nothing, so the atom never asks it. A symbol with a
  terminator is none of them, since that side throws, and neither is one
  "eo:telling" finds, since its bytes do not say what object it is.
  -->
  <xsl:function name="eo:settled" as="map(xs:string, xs:string)">
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="fresh" as="map(xs:string, xs:string)*">
      <xsl:for-each select="$eo:doc//joined[empty(@terminator)][not(map:contains($known, @symbol))]">
        <xsl:variable name="sides" select="(@left, @right) ! (if (starts-with(., '𝜎')) then $known(.) else string(.))"/>
        <xsl:if test="count($sides) = 2 and upper-case($sides[1]) = upper-case($sides[2]) and not(eo:telling(.))">
          <xsl:sequence select="map:entry(string(@symbol), $sides[1])"/>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="if (empty($fresh)) then $known else eo:settled(map:merge(($known, $fresh), map {'duplicates': 'use-first'}))"/>
  </xsl:function>
  <!--
  Whether a joined symbol is the root of a flow, every side of which came to
  an object the protocol names, as "eo:answer" finds it, while one of these
  objects is no number, bool or bytes, so that the bytes of the symbol alone
  lose the kind of the object.
  -->
  <xsl:function name="eo:telling" as="xs:boolean">
    <xsl:param name="joined" as="element(joined)"/>
    <xsl:variable name="sides" select="($joined/@left, $joined/@right)[not(. = $joined/@terminator)]"/>
    <xsl:variable name="answers" select="$sides ! eo:answer(string(.))"/>
    <xsl:sequence select="$joined/@symbol = (map:keys($eo:leaves) ! eo:rooted($eo:leaves(.))[self::manufactured] ! string(.)) and exists($sides) and count($answers) = count($sides) and exists($answers/@of[not(. = ('Φ.number', 'Φ.bool', 'Φ.true', 'Φ.false', 'Φ.bytes'))])"/>
  </xsl:function>
  <!-- A token is a constant when it is bytes written out, or a symbol "eo:constants" holds. -->
  <xsl:function name="eo:constant" as="xs:boolean">
    <xsl:param name="token" as="xs:string"/>
    <xsl:sequence select="not(starts-with($token, '𝜎')) or map:contains($eo:constants, $token)"/>
  </xsl:function>
  <!-- The bytes of a constant token, or an empty string for any other symbol. -->
  <xsl:function name="eo:bytes" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:sequence select="if (starts-with($token, '𝜎')) then string($eo:constants($token)) else $token"/>
  </xsl:function>
  <!--
  The condition a joined symbol depends on. phino names it by the meta its
  dataization was bound to, so the condition is the symbol or the bytes
  that dataization came down to.
  -->
  <xsl:function name="eo:condition" as="xs:string">
    <xsl:param name="joined" as="element()"/>
    <xsl:variable name="bound" select="key('eo:binding', string($joined/@on), root($joined))[. &lt;&lt; $joined][last()]"/>
    <xsl:sequence select="if (exists($bound)) then normalize-space(key('eo:dataization', normalize-space($bound), root($bound))[. &lt;&lt; $bound][last()]) else string($joined/@on)"/>
  </xsl:function>
  <xsl:function name="eo:raised" as="attribute()?">
    <xsl:param name="joined" as="element()"/>
    <xsl:sequence select="$joined/@raised[empty(key('eo:emptied', ., $eo:doc))]"/>
  </xsl:function>
  <!-- The symbol a joined symbol stands for on one side, left or right. -->
  <xsl:function name="eo:branch" as="xs:string">
    <xsl:param name="joined" as="element()"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:sequence select="if ($side = 'left') then string($joined/@left) else string($joined/@right)"/>
  </xsl:function>
  <!-- The symbols a minted symbol was made of, in the order of its operands. -->
  <xsl:function name="eo:operands" as="xs:string*">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="tokenize(normalize-space(key('eo:minted', $symbol, $eo:doc)[1]), ' ')"/>
  </xsl:function>
  <!--
  What the caller of the operation binds to the void of its error branch,
  such as "cant-slice" of a slice, as the record of the protocol names it:
  the copy whose dataization minted the symbol carries the binding among
  the bindings of its operands, and the dataization that answered for the
  copy points at the record the bindings landed in. Empty when the caller
  binds nothing, since no caller of eo-runtime does.
  -->
  <xsl:function name="eo:bound-fallback" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="evaluate" select="key('eo:minted', $symbol, $eo:doc)[1]/parent::evaluate"/>
    <xsl:variable name="copy" select="normalize-space(($evaluate/(memoized|evaluated)/@of)[1])"/>
    <xsl:variable name="record" select="key('eo:recorded', $copy, $eo:doc)[1][self::formed]"/>
    <xsl:sequence select="normalize-space($record/*[@attr = $name][1])"/>
  </xsl:function>
  <!--
  The bytes the bound fallback carries, when the record it names holds
  them, alone or one record away, through the attribute the formation it
  decorates gives them from. Empty when the record gives no bytes, which
  is how a fallback of no data says that Java cannot spell it.
  -->
  <xsl:function name="eo:bytes-of" as="xs:string">
    <xsl:param name="value" as="xs:string"/>
    <xsl:variable name="record" select="key('eo:recorded', $value, $eo:doc)[1]"/>
    <xsl:sequence select="normalize-space(($record/datum[@attr = 'φ'], key('eo:recorded', normalize-space($record/*[@attr = 'φ']), $eo:doc)[1]/datum[@attr = 'φ'])[1])"/>
  </xsl:function>
  <!-- The λ a minted symbol was minted by. -->
  <xsl:function name="eo:lambda" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="string(eo:firing(key('eo:minted', $symbol, $eo:doc)[1])/@λ)"/>
  </xsl:function>
</xsl:stylesheet>
