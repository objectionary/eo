<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_roots" version="3.0">
  <!--
  Here we find what every flow of the run came to, its root, and build
  the tree that returns it: a symbol, a void, a copy, or bytes, inside the
  object the protocol names around it, or, when it names none, as the
  tables of "eo:infer" say the body returns. A root the atom cannot
  return as the same object stops the rendering here, as a taint.
  -->
  <!--
  The symbol the root of a flow dataizes, or nothing when the flow throws,
  came down to a constant, or returned an object. Other flows are taints.
  A symbol planted for a local attribute stands for the entire object,
  so returning it preserves every attribute that bare data would lose.
  When the body is a copy of an object the world declares, the root is only
  what this copy decorates, so an atom that cannot build the copy around
  the root is a taint too.
  -->
  <xsl:function name="eo:root" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="root" select="eo:rooted($leaf)[self::manufactured][empty(eo:choice-root($leaf))]"/>
    <xsl:choose>
      <xsl:when test="exists($root)">
        <xsl:variable name="symbol" select="string($root)"/>
        <xsl:variable name="bare" select="if (map:contains($eo:voids, $symbol)) then $eo:voids($symbol)[2] != 'attribute' and not($eo:identity = concat('ξ.', $eo:voids($symbol)[1])) and exists(eo:returns($locator)) else not(eo:type($symbol) = 'Phi')"/>
        <xsl:if test="not(eo:constant($symbol)) and empty($eo:around) and $bare">
          <xsl:sequence select="eo:bare($symbol)"/>
        </xsl:if>
        <xsl:if test="exists($eo:applied) and empty($eo:around) and eo:type($symbol) = 'Phi'">
          <xsl:sequence select="eo:taint('result', concat('The root ', $symbol, ' of the entry ', $number, ' is what a copy of ', $eo:applied/@of, ' decorates, and returning it alone would lose that copy'))"/>
        </xsl:if>
        <xsl:sequence select="$symbol"/>
      </xsl:when>
      <xsl:when test="exists(eo:stop($leaf)) or exists(eo:fixed($leaf)) or exists((eo:object-root($leaf), eo:choice-root($leaf), eo:bound-root($leaf)))"/>
      <xsl:otherwise>
        <xsl:sequence select="eo:rootless($leaf)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The original fork bindings when the outer dataization fires the entry's
  body and stops at the data-free formation that firing fabricated. The
  dataization rule for firing sends its answer straight to dataization.
  The rule for a formation with no φ, Δ or λ then sends it to ⊥.
  -->
  <xsl:function name="eo:object-root" as="element()*" cache="yes">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="$leaf/*[last()][self::unanswered][@by = 'dataize'][@λ = '⊥'][normalize-space(.) = '⊥']"/>
    <xsl:variable name="fork" select="$stop/preceding-sibling::*[1][self::evaluate][@λ = 'L_fork'][@by = 'dataize'][@at = $leaf/boxed[1]/@meta]"/>
    <xsl:variable name="answer" select="$fork/*[last()][self::evaluated]"/>
    <xsl:variable name="fabric" select="$fork/fabricated[not(following-sibling::*[not(self::remembered or self::memoized or self::evaluated)])]"/>
    <xsl:if test="$leaf is $eo:run and count($leaf/boxed) = 1 and empty((eo:rooted($leaf), $eo:around)) and count($fabric) = 1 and $answer/@of = normalize-space($eo:answer)">
      <xsl:variable name="formed" select="$fork/formed[@meta = normalize-space($fabric)][. &lt;&lt; $fabric]"/>
      <xsl:if test="count($formed) = 1 and empty($formed/(@of | @λ | @Δ | *[@attr = 'φ'])) and eo:data-free($fork/morph[@at = 'ξ.left🌵'], string($fabric/@left)) and eo:data-free($fork/morph[@at = 'ξ.right🌵'], string($fabric/@right))">
        <xsl:sequence select="eo:sides(string($answer/@of))"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!--
  The record of the fully bound formation the body of the entry came to,
  when dataizing it reached bottom because the formation has no "φ", "Δ"
  or "λ" to give data, as the tuple "tuple.with" constructs does. The
  protocol records every void of the formation bound before it reaches
  bottom, so the atom returns that formation with those bindings as the
  object it is, and no argument is dataized to build it. A formation
  that is only partly bound, or one that could give data, is no such
  root, and neither is a run that stopped anywhere else.
  -->
  <xsl:function name="eo:bound-root" as="element()?" cache="yes">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="$leaf/*[last()][self::unanswered][@by = 'dataize'][@λ = '⊥'][normalize-space(.) = '⊥']"/>
    <xsl:variable name="record" select="key('eo:recorded', normalize-space($eo:answer), $eo:doc)[self::formed][empty(@λ | @Δ)][starts-with(@of, 'Φ.')][. &lt;&lt; $eo:answer]"/>
    <xsl:variable name="formation" select="$record/@of ! eo:formation(.)"/>
    <xsl:variable name="voids" select="$formation/o[@base = '∅'][@name != 'ρ']/@name ! string(.)"/>
    <xsl:if test="$leaf is $eo:run and count($leaf/boxed) = 1 and exists($stop) and count($leaf//unanswered) = 1 and empty($leaf//(stuck | looped)) and empty(eo:rooted($leaf)) and count($record) = 1 and exists($formation) and empty($formation/o[@name = ('φ', 'Δ', 'λ')]) and empty($record/void) and deep-equal(sort(eo:binds($record)/@attr ! string(.)), sort($voids))">
      <xsl:sequence select="$record"/>
    </xsl:if>
  </xsl:function>
  <!--
  The application of "if" the body of the entry is, when one side of it is
  a void and the other one calls the entry again, or nothing. Phino cannot
  go inside a list nobody knows, so it feeds the sides to a symbol and
  stops there. The protocol still holds the original application, which
  phino wrote before it got stuck, and the atom makes the same choice. The
  condition must be a call that inference says is a bool, and everything
  the application binds must repeat the source, down to the voids. The
  symbol phino stopped at must be fed by this very application, since the
  condition has ifs of its own.
  -->
  <xsl:function name="eo:choice-root" as="element(applied)?" cache="yes">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="body" select="$eo:entry-formation/o[@name = 'φ'][@base = '.if']"/>
    <xsl:variable name="normalized" select="$leaf/normalized[@of = $leaf/boxed/@meta]"/>
    <xsl:variable name="record" select="$normalized[last() = 1] ! key('eo:recorded', normalize-space(.), $eo:doc)[self::applied][last() = 1][ends-with(@of, '.if')]"/>
    <xsl:variable name="guard" select="$record ! key('eo:recorded', replace(@of, '\.if$', ''), $eo:doc)[self::applied][last() = 1]"/>
    <xsl:variable name="call" select="$body/o[not(@as)]"/>
    <xsl:variable name="sides" select="$record/*[@attr = ('v🌵left', 'v🌵right')]"/>
    <xsl:if test="$leaf is $eo:run and $locator = $top and count($leaf/boxed) = 1 and empty($eo:around) and count($call) = 1 and count($sides) = 2 and count(eo:binds($record)) = 2 and exists($sides[self::symbol]) and starts-with($guard/@of, 'Φ.') and not(eo:inside(string($guard/@of)))">
      <xsl:if test="eo:exact(string($call/@loc)) = 'Φ.bool' and eo:repeats($guard, $call) and (every $side in $sides satisfies eo:sourced($side, $body/o[@as = $side/@attr])) and eo:feeding(normalize-space(eo:rooted($leaf)[self::manufactured]), $record/*)">
        <xsl:sequence select="$record"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!-- Whether a record applies the same object as a call in the source, to the same arguments. -->
  <xsl:function name="eo:repeats" as="xs:boolean">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="call" as="element(o)"/>
    <xsl:sequence select="$record/@of = $call/@base and exists($record/*) and count($record/*) = count($call/o) and (every $bind in $record/* satisfies eo:sourced($bind, $call/o[@as = $bind/@attr]))"/>
  </xsl:function>
  <!--
  Whether an argument in the protocol is the one the source has in its
  place: a void planted as an entire object, or a fresh copy of the entry
  whose arguments are such arguments again.
  -->
  <xsl:function name="eo:sourced" as="xs:boolean">
    <xsl:param name="bind" as="element()"/>
    <xsl:param name="source" as="element(o)*"/>
    <xsl:variable name="value" select="normalize-space($bind)"/>
    <xsl:variable name="copy" select="$bind[self::meta] ! key('eo:recorded', $value, $eo:doc)[self::applied][last() = 1][@of = $locator]"/>
    <xsl:choose>
      <xsl:when test="count($source) != 1">
        <xsl:sequence select="false()"/>
      </xsl:when>
      <xsl:when test="$bind[self::symbol]">
        <xsl:sequence select="$eo:voids($value)[2] = 'object' and empty($source/o) and $source/@base = concat('ξ.', $eo:voids($value)[1])"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="exists($copy) and eo:repeats($copy, $source)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  Whether phino got a symbol when it fed these arguments, one after
  another, to the "if" of an object nobody knows.
  -->
  <xsl:function name="eo:feeding" as="xs:boolean">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="binds" as="element()*"/>
    <xsl:variable name="defined" select="key('eo:deferred', $symbol, $eo:doc)[last() = 1]"/>
    <xsl:variable name="record" select="$defined[self::fed] ! key('eo:recorded', @of, $eo:doc)[last() = 1]"/>
    <xsl:sequence select="if (empty($binds)) then exists($defined[self::opaque][matches(@of, '^𝜎\d+\.if$')]) else count($record/*) = 1 and deep-equal($record/*, $binds[last()]) and eo:feeding(string($record/@of), $binds[position() lt last()])"/>
  </xsl:function>
  <!-- A side that morphed to a formation with no decoration, data or atom. -->
  <xsl:function name="eo:data-free" as="xs:boolean">
    <xsl:param name="morph" as="element()*"/>
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="result" select="$morph/*[last()][self::morphed][@meta = $meta]"/>
    <xsl:variable name="value" select="$result ! normalize-space(.)"/>
    <xsl:variable name="record" select="$value ! eo:spelling(.)[self::formed][. &lt;&lt; $result[1]]"/>
    <xsl:variable name="path" select="($record/@of, $morph/normalized[@meta = $value][starts-with(normalize-space(.), 'Φ.')] ! normalize-space(.), $value[starts-with(., 'Φ.')])[1]"/>
    <xsl:variable name="source" select="$path ! eo:formation(.)"/>
    <xsl:sequence select="count($result) = 1 and empty($record/(@λ | @Δ | *[@attr = 'φ'])) and (if (exists($path)) then exists($source) and empty($source/o[@name = ('φ', 'Δ', 'λ')]) else exists($record))"/>
  </xsl:function>
  <!--
  The record of what the root of a flow came down to, a symbol or its
  bytes, which closes the run, or nothing when the flow stopped inside the dataization of the root. The
  record is the last child of that dataization when the dataization is
  whole, and stands inside the leaf after the records of the dataizations
  that opened inside it when it closes there.
  -->
  <xsl:function name="eo:rooted" as="element()?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:choose>
      <xsl:when test="eo:split($leaf)">
        <xsl:sequence select="($leaf/(manufactured | dataized))[eo:opened($leaf) + 1]"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$eo:run/(manufactured | dataized)[last()]"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The bytes a flow came down to right where it dataized its root, or
  nothing when it dataized a symbol there, or stopped.
  -->
  <xsl:function name="eo:fixed" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="bytes" select="normalize-space(eo:rooted($leaf)[self::dataized])"/>
    <xsl:if test="$bytes != ''">
      <xsl:sequence select="$bytes"/>
    </xsl:if>
  </xsl:function>
  <!--
  Stop the rendering of a flow whose root is data the atom would return
  bare, while the protocol does not name the object around it, unless the
  tables of "eo:infer" say that the body is a number, a bool or bytes,
  which is what "Data.ToPhi" makes of the data anyway. Bare data loses the
  object around it, so the atom of a body of any other type, a string or
  an "i16" for example, would lose every attribute of its own. A body the
  tables say nothing about may be anything, so its entry is a taint as
  well.
  -->
  <xsl:function name="eo:bare">
    <xsl:param name="root" as="xs:string"/>
    <xsl:variable name="types" as="xs:string*" select="eo:returns($locator)"/>
    <xsl:variable name="others" as="xs:string*" select="$types[not(. = ('Φ.number', 'Φ.bool', 'Φ.true', 'Φ.false', 'Φ.bytes'))]"/>
    <xsl:choose>
      <xsl:when test="empty($types)">
        <xsl:sequence select="eo:taint('untyped', concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference does not say what ', $locator, ' returns'))"/>
      </xsl:when>
      <xsl:when test="exists($others)">
        <xsl:sequence select="eo:taint('result', concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($others, ' and '), ', and bare data would lose the object around it'))"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java type of the data a flow came down to, as the tables of
  "eo:infer" say what the body returns, which is the only place that
  says what bytes alone are: a bool, a number, or bytes.
  -->
  <xsl:function name="eo:carrier" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:variable name="types" as="xs:string*" select="eo:returns($locator)"/>
    <xsl:sequence select="eo:bare($bytes)"/>
    <xsl:choose>
      <xsl:when test="every $t in $types satisfies $t = ('Φ.bool', 'Φ.true', 'Φ.false')">
        <xsl:sequence select="'boolean'"/>
      </xsl:when>
      <xsl:when test="every $t in $types satisfies $t = 'Φ.number'">
        <xsl:sequence select="'double'"/>
      </xsl:when>
      <xsl:when test="every $t in $types satisfies $t = 'Φ.bytes'">
        <xsl:sequence select="'byte[]'"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('result', concat('The root ', $bytes, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($types, ' or '), ', and bare data is one of them only'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:variable name="eo:copies" as="map(xs:string, xs:string)" select="map:merge(tokenize($sources, '\r?\n')[. != ''] ! map {substring-before(., '&#9;'): substring-after(., '&#9;')})"/>
  <xsl:variable name="eo:identity" select="key('eo:written', concat($locator, '.φ'), doc($source))[empty(o)]/@base"/>
  <xsl:function name="eo:formation" as="element(o)?">
    <xsl:param name="loc" as="xs:string"/>
    <xsl:variable name="tops" select="map:keys($eo:copies)[. = $loc or starts-with($loc, concat(., '.'))]"/>
    <xsl:variable name="top" select="sort($tops, (), string-length#1)[last()]"/>
    <xsl:sequence select="if (exists($top)) then key('eo:written', $loc, doc($eo:copies($top)))[not(@base)][1] else ()"/>
  </xsl:function>
  <!--
  The first morph names the object the body returns. A named argument can
  be rebuilt from the dataized result if the formation passes that argument
  through unchanged on every successful branch.
  -->
  <xsl:variable name="eo:applied" select="key('eo:recorded', normalize-space($eo:answer), $eo:doc)[1][count(*) = 1][matches(@of, '^Φ(\.[^.\s()]+)+$')][not(starts-with(@of, concat($locator, '.')))]"/>
  <xsl:variable name="eo:formation" select="$eo:applied[*/@attr != 'φ']/@of ! eo:formation(.)"/>
  <xsl:variable name="eo:payload" select="eo:payload($eo:formation)[. = $eo:applied/*/@attr]"/>
  <xsl:variable name="eo:joined-string" as="element(formed)?">
    <xsl:for-each select="$eo:run/evaluate[@λ = 'L_fork'][@by = 'dataize'][@at = $eo:run/boxed[1]/@meta][evaluated/@of = $eo:answer][evaluated/@meta ! (. || '.φ') = following-sibling::*[1][self::boxed]]">
      <xsl:variable name="result" select="joined/@symbol[. = $eo:run/*[last()][self::manufactured]]"/>
      <xsl:variable name="bytes" select="applied[@of = 'Φ.bytes'][count(*) = 1][symbol[@attr = 'φ'] = $result]"/>
      <xsl:sequence select="formed[@of = 'Φ.string'][count(*) = 1][meta[@attr = 'φ'] = $bytes/@meta][@meta = ../answered[@meta = ../evaluated]/text()]"/>
    </xsl:for-each>
  </xsl:variable>
  <xsl:variable name="eo:wrapper" select="($eo:applied[*/@attr = 'φ' or exists($eo:payload[eo:preserves($eo:formation, .)])], $eo:joined-string)[1]"/>
  <xsl:variable name="eo:around" as="xs:string?" select="$eo:wrapper/@of ! string(.)"/>
  <xsl:function name="eo:preserves" as="xs:boolean">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:param name="void" as="attribute()"/>
    <xsl:variable name="links" select="($void, eo:aliases($formation, $void)) ! concat('ξ.', .)"/>
    <xsl:variable name="body" select="$formation/o[@name = 'φ']"/>
    <xsl:variable name="sides" select="$body/o[@as = ('v🌵left', 'v🌵right')]"/>
    <xsl:variable name="box" select="$eo:run/boxed[. = concat($eo:answer/@meta, '.φ')]/@meta"/>
    <xsl:variable name="guard" select="$body[@base = '.if']/o[not(@as)][1]/@loc ! eo:exact(.)"/>
    <xsl:variable name="branch" select="$guard = ('Φ.bool', 'Φ.true', 'Φ.false') and exists($eo:run/evaluate[@at = $box][@λ = 'L_fork'])"/>
    <xsl:variable name="verifies" select="count($sides) = 2 and count($sides[@base = $links][empty(o)]) = 1 and exists($sides[@base = 'Φ.l🌵.throw'])"/>
    <xsl:sequence select="exists($body[@base = $links][empty(o)]) or ($branch and $verifies)"/>
  </xsl:function>
  <xsl:function name="eo:decorated" as="element()">
    <xsl:param name="data" as="element()"/>
    <xsl:if test="$eo:wrapper/*/@attr != 'φ'">
      <xsl:variable name="reached" select="eo:reached()"/>
      <xsl:for-each select="($reached ! eo:recorded(.))[1]">
        <xsl:sequence select="eo:taint('captured', concat('The result of the entry ', $number, ' depends on a live record from ', @λ, ' that must be shared across reads'))"/>
      </xsl:for-each>
      <xsl:for-each select="($eo:doc//looped[@symbol = $reached])[1]">
        <xsl:sequence select="eo:taint('loop', concat('The result of the entry ', $number, ' depends on a loop phino cut at ', @of, ' for ', @symbol))"/>
      </xsl:for-each>
    </xsl:if>
    <xsl:sequence select="eo:calling('new PhApplication', (eo:global($eo:around), eo:quoted(eo:unveiled($eo:wrapper/*/@attr)), $data))"/>
  </xsl:function>
  <!-- The objects "Data.ToPhi" makes of a Java value, each with the type of that value. -->
  <xsl:variable name="eo:carriers" as="map(xs:string, xs:string)" select="map {'Φ.number': 'double', 'Φ.bytes': 'byte[]'}"/>
  <!--
  The tree of the root of a flow as the object the atom returns: inside the
  object the protocol names around it, or, when the protocol names none, a
  void and a copy as they are, and data wrapped into the carrier the tables
  of "eo:infer" give the body, since bytes alone do not say what they
  are.
  -->
  <xsl:function name="eo:returned" as="element()">
    <xsl:param name="root" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$eo:wrapper is $eo:joined-string">
        <xsl:sequence select="eo:decorated(eo:calling('new Data.ToPhi', eo:value($root, 'byte[]')))"/>
      </xsl:when>
      <xsl:when test="empty($eo:around) and (map:contains($eo:voids, $root) or eo:type($root) = 'Phi')">
        <xsl:sequence select="eo:argument($root)"/>
      </xsl:when>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:value($root, eo:carrier($root)))"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around) and not(map:contains($eo:voids, $root)) and not(eo:type($root) = 'Phi')">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:value($root, $eo:carriers($eo:around)))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:argument($root))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The tree of the bytes a flow came down to as the object the atom returns:
  inside the object the protocol names around them, or, when the protocol
  names none, wrapped into the carrier the tables of "eo:infer" give
  the body.
  -->
  <xsl:function name="eo:constant-returned" as="element()">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:literal-of($bytes, eo:carrier($bytes)))"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around)">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:literal-of($bytes, $eo:carriers($eo:around)))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:literal-of($bytes, 'Phi'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
