<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_flows" version="3.0">
  <!--
  Here we check the flows of the run and follow what they read: whether
  the protocol is a tree of ifs at all, what root every flow dataized or
  what message it threw, the object the protocol names around that root,
  and every symbol a flow reaches, through the symbols each of them reads.
  A flow that the atom cannot compute stops the rendering here, as a taint.
  A stylesheet that includes this one keeps the leaves and the forks of
  the tree of ifs in the variables "eo:leaves" and "eo:nodes".
  -->
  <!--
  An opaque input may appear in the bindings that construct a formation.
  Any other mention means the trace can observe the mock.
  -->
  <xsl:function name="eo:unobserved" as="empty-sequence()">
    <xsl:for-each select="map:keys($eo:voids)[$eo:voids(.)[2] = 'unused']">
      <xsl:variable name="symbol" select="."/>
      <xsl:variable name="path" select="$eo:voids($symbol)[1]"/>
      <xsl:variable name="binding" select="tokenize($path, '\.')[last()]"/>
      <xsl:variable name="pattern" select="concat('(^|[^\p{L}\d])', $symbol, '([^\d]|$)')"/>
      <xsl:variable name="values" select="$eo:run//@* | $eo:run//text()[not(parent::symbol[@attr = $binding][parent::applied or parent::formed][normalize-space(.) = $symbol])]"/>
      <xsl:if test="exists($values[matches(., $pattern)])">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' observes the opaque input ', $path))"/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
  <!-- The words that name a place in a taint. -->
  <xsl:function name="eo:at" as="xs:string">
    <xsl:param name="place" as="xs:string"/>
    <xsl:sequence select="if ($place = '') then 'before any decision' else concat('after ', $place)"/>
  </xsl:function>
  <!-- The words that name the flow of a leaf in a taint. -->
  <xsl:function name="eo:flow" as="xs:string">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="decisions" select="eo:where($leaf)"/>
    <xsl:sequence select="if (exists($decisions)) then concat('the flow that takes ', string-join($decisions, ' ')) else 'the only flow'"/>
  </xsl:function>
  <!--
  Stop the rendering of an entry whose protocol is no tree of ifs: one that
  ran out of time, reached the limit of rewriting cycles, of nodes, or of
  memory, holds no run, defines a symbol twice, joins two sides by assuming
  that a symbol phino minted off an object nobody knows is the other side,
  which only a loop phino cut gives ground for, forks on two conditions at
  one place, forks afresh on a condition the flow decided before, forks on
  a side phino never ran, as it does when "max-paths" cuts the run, or
  takes a side of a condition no fork above decided, or the other side of
  one a fork above did. A recalled dispatch on a bound application may
  also conflate independent sites with the same path. The reachable
  bindings of the source distinguish them from reads of one binding.
  -->
  <xsl:function name="eo:checked">
    <xsl:variable name="timeout" select="($eo:doc//timeout)[1]"/>
    <xsl:if test="exists($timeout)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' ran out of ', $timeout/@limit, ' seconds at ', $timeout/@at))"/>
    </xsl:if>
    <xsl:variable name="exceeded" select="($eo:doc//exceeded)[1]"/>
    <xsl:if test="exists($exceeded)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' reached the limit of ', $exceeded/@limit, ' rewriting cycles at ', $exceeded/@at))"/>
    </xsl:if>
    <xsl:variable name="oversized" select="($eo:doc//oversized)[1]"/>
    <xsl:if test="exists($oversized)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' grew over the limit of ', $oversized/@limit, ' nodes at ', $oversized/@at))"/>
    </xsl:if>
    <xsl:variable name="blown" select="($eo:doc//blown)[1]"/>
    <xsl:if test="exists($blown)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' grew over the limit of ', $blown/@limit, ' of memory at ', $blown/@at))"/>
    </xsl:if>
    <xsl:if test="empty($eo:run)">
      <xsl:sequence select="eo:taint(concat('The protocol of the entry ', $number, ' holds no run, while phino writes the dataization of every run'))"/>
    </xsl:if>
    <xsl:variable name="recalls" select="$eo:doc//recalled[contains(@of, '.')]/@of ! tokenize(., '\.')[last()]"/>
    <xsl:if test="exists($recalls)">
      <xsl:variable name="body" select="$eo:entry-formation/o[@name = 'φ']"/>
      <xsl:variable name="applications" select="$eo:entry-formation/o[@base][o[@as]]/@name"/>
      <xsl:for-each-group select="eo:bindings($body, $body)/descendant-or-self::o[ancestor::o[not(@base)][1] is $eo:entry-formation][matches(@base, '^ξ\.[^.]+\..+$')][tokenize(@base, '\.')[2] = $applications]" group-by="for $length in 3 to (count(tokenize(@base, '\.')) - (if (o[@as]) then 1 else 0)) return string-join(subsequence(tokenize(@base, '\.'), 1, $length), '.')">
        <xsl:if test="count(current-group()) &gt; 1 and tokenize(current-grouping-key(), '\.')[last()] = $recalls">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' has independent dispatches of ', current-grouping-key(), ' which phino may have recalled as one'))"/>
        </xsl:if>
      </xsl:for-each-group>
    </xsl:if>
    <xsl:for-each-group select="$eo:doc//(minted | joined | symbolized | deferred | looped | fed | opaque)/@symbol" group-by=".">
      <xsl:if test="count(current-group()) &gt; 1">
        <xsl:sequence select="eo:taint(concat('The symbol ', current-grouping-key(), ' of the entry ', $number, ' is defined ', count(current-group()), ' times, while phino mints every symbol once'))"/>
      </xsl:if>
    </xsl:for-each-group>
    <xsl:for-each select="$eo:doc//assumed[@symbol = $eo:doc//(opaque | fed)/@symbol or exists(eo:callable-firing(string(@symbol)))]">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' assumed ', @symbol, ' is ', @as, ', while phino minted ', @symbol, ' off an object nobody knows'))"/>
    </xsl:for-each>
    <xsl:for-each-group select="$eo:doc//forked[@on]" group-by="eo:place(eo:where(.))">
      <xsl:if test="count(current-group()) &gt; 1">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', string-join(current-group()/@on, ' and on '), ' ', eo:at(current-grouping-key()), ', while every run forks on one condition there'))"/>
      </xsl:if>
    </xsl:for-each-group>
    <xsl:for-each select="$eo:doc//forked[@on]">
      <xsl:variable name="place" select="eo:place(eo:where(.))"/>
      <xsl:if test="@on = ancestor::*[self::left or self::right]/../@on">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', @on, ' ', eo:at($place), ' afresh, while a fork above decided it'))"/>
      </xsl:if>
      <xsl:if test="empty(left) or empty(right)">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', @on, ' ', eo:at($place), ', while phino never ran its ', if (empty(left)) then 'left' else 'right', ' side, as it does when the flows are cut'))"/>
      </xsl:if>
    </xsl:for-each>
    <xsl:for-each select="$eo:doc//forked[@side]">
      <xsl:variable name="condition" select="normalize-space(.)"/>
      <xsl:variable name="place" select="eo:place(eo:where(.))"/>
      <xsl:variable name="decision" select="eo:where(.)[substring(., 1, string-length(.) - 1) = $condition]"/>
      <xsl:choose>
        <xsl:when test="not(map:contains($eo:signs, @side))">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while a fork has a left and a right side'))"/>
        </xsl:when>
        <xsl:when test="empty($decision)">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while no fork above decided ', $condition, ', as when phino cuts the flows it runs'))"/>
        </xsl:when>
        <xsl:when test="$decision != concat($condition, $eo:signs(@side))">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while a fork above took the other side of it'))"/>
        </xsl:when>
      </xsl:choose>
    </xsl:for-each>
  </xsl:function>
  <!-- Follow the local bindings the body reads, visiting each binding once. -->
  <xsl:function name="eo:bindings" as="element(o)*">
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:param name="fresh" as="element(o)*"/>
    <xsl:variable name="names" select="$fresh/descendant-or-self::o[ancestor::o[not(@base)][1] is $eo:entry-formation][starts-with(@base, 'ξ.')]/@base ! tokenize(., '\.')[2]"/>
    <xsl:variable name="next" select="$eo:entry-formation/o[@name = $names] except $seen"/>
    <xsl:sequence select="if (empty($next)) then $seen else eo:bindings($seen | $next, $next)"/>
  </xsl:function>
  <!--
  Stop the rendering of an entry with a flow that dataized no root, saying
  what the protocol shows instead: a body that was ⊥ from the start, the
  last step phino got no answer for, the loop phino cut, or the last λ phino
  got stuck at.
  -->
  <xsl:function name="eo:rootless">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="unanswered" select="string(($eo:doc//unanswered[eo:on(., $leaf)])[last()])"/>
    <xsl:variable name="looped" select="($eo:doc//looped[eo:on(., $leaf)])[last()]"/>
    <xsl:variable name="stuck" select="($eo:doc//stuck[@λ][eo:on(., $leaf)])[last()]"/>
    <xsl:variable name="prefix" select="concat('The entry ', $number, ' came to no root on ', eo:flow($leaf), ', because ')"/>
    <xsl:choose>
      <xsl:when test="normalize-space($eo:answer) = '⊥' or exists($eo:run/boxed[1]/following-sibling::*[1][self::unanswered][@λ = '⊥'])">
        <xsl:sequence select="eo:taint(concat('The body of the entry ', $number, ' reduced to ⊥ before phino computed anything, so its root was never dataized'))"/>
      </xsl:when>
      <xsl:when test="$unanswered = '⊥'">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino came to a step that reduced to ⊥ and could not go on'))"/>
      </xsl:when>
      <xsl:when test="$unanswered != ''">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino got no answer for ', $unanswered))"/>
      </xsl:when>
      <xsl:when test="exists($looped)">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino cut a loop at ', $looped/@of, $stuck/@λ ! (' and got stuck at ' || .)))"/>
      </xsl:when>
      <xsl:when test="exists($stuck)">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino got stuck at ', $stuck/@λ))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, 'its protocol says nothing about why'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of the copy of "throw" a flow stopped at right where it
  dataized its root, or nothing: a child of that dataization, or, when the
  dataization closes inside the leaf, the record inside the leaf that
  stands after the records of the dataizations that opened inside it.
  -->
  <xsl:function name="eo:stop" as="element()?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:choose>
      <xsl:when test="eo:split($leaf)">
        <xsl:sequence select="($leaf/unanswered[@λ = 'L_throw'][count(preceding-sibling::*[self::manufactured or self::dataized]) = eo:opened($leaf)])[1]"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="($eo:run/unanswered[@λ = 'L_throw'])[1]"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The message a flow throws, as the Java of a string, or nothing when the
  flow does not throw. The flow throws when phino stopped at the λ of
  "throw" right where it dataized the root, and then the protocol names
  the copy of "throw" it stopped at, and the record that applied "throw"
  to its message. The message is a string literal when "eo:octets" finds
  its bytes, and those bytes are text in UTF-8, and then the atom throws
  that literal. A message that is anything else is an object, which the
  atom builds and dataizes into the reason it throws, the way the
  terminator of eo-runtime dataizes its own reason. An entry whose
  protocol does not say what the message is stays a taint.
  -->
  <xsl:function name="eo:thrown" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="eo:stop($leaf)"/>
    <xsl:if test="exists($stop)">
      <xsl:sequence select="eo:raising(normalize-space($stop), concat('The entry ', $number, ' throws on ', eo:flow($leaf), ', but '))"/>
    </xsl:if>
  </xsl:function>
  <!--
  The message a copy of "throw" carries, as the Java of a string, where the
  copy is named by the meta of the record that applied "throw" to it. The
  prefix opens the reason of the taint, when there is one.
  -->
  <xsl:function name="eo:raising" as="xs:string">
    <xsl:param name="copy" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="message" select="normalize-space(($eo:doc//(applied | formed)[@meta = $copy]/*[@attr = 'x'])[1])"/>
    <xsl:variable name="bytes" select="eo:octets($message)"/>
    <xsl:choose>
      <xsl:when test="$message = ''">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino stopped at L_throw for ', $copy, ', while no record of its protocol gives the message'))"/>
      </xsl:when>
      <xsl:when test="exists($bytes) and not(eo:text($bytes) = -1)">
        <xsl:sequence select="concat('&quot;', eo:message($bytes), '&quot;')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('new Dataized(', eo:computed($message, $prefix || 'its message'), ').asString()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The joined symbols the atom returns as objects: every root of a flow
  that is a joined symbol with an object on one of its sides, and every
  such joined symbol on a side of one of them, as "eo:joins" finds them.
  When the protocol names an object around the root, the atom returns the
  root inside it, so none of them is returned as it is.
  -->
  <xsl:function name="eo:returning" as="xs:string*" cache="yes">
    <xsl:sequence select="if (exists($eo:around)) then () else eo:joins((), distinct-values(map:keys($eo:leaves) ! eo:root($eo:leaves(.))))"/>
  </xsl:function>
  <!--
  The joined symbols with an object on one of their sides, among the ones
  found and the fresh ones, and among the sides of every one of them,
  again and again, until no new one comes.
  -->
  <xsl:function name="eo:joins" as="xs:string*">
    <xsl:param name="found" as="xs:string*"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:variable name="joins" select="$fresh[not(. = $found)][exists(key('eo:joined', ., $eo:doc))][eo:type(.) = 'Phi']"/>
    <xsl:sequence select="if (empty($joins)) then $found else eo:joins(($found, $joins), distinct-values($joins ! key('eo:joined', ., $eo:doc)[1] ! (@left, @right)[not(. = ../@terminator)] ! string(.)))"/>
  </xsl:function>
  <!--
  The symbols arguments a record binds are built from: a symbol itself,
  and every symbol of a record or of the head of a path.
  -->
  <xsl:function name="eo:origins" as="xs:string*">
    <xsl:param name="binds" as="element()*"/>
    <xsl:sequence select="($binds[self::symbol] ! normalize-space(.), $binds[self::meta] ! eo:borne(normalize-space(.)), $binds[self::ref] ! tokenize(normalize-space(.), '\.')[1][. != 'Φ'] ! eo:borne(.))"/>
  </xsl:function>
  <!--
  Every symbol a record names, down to the bottom, so that the atom
  computes them before it throws. Whether the record can be built at all
  is not asked here, since a record that cannot says so where it is built,
  and its entry is a taint either way. A record that names the fork of an
  atom names the symbols the fork reads, and a symbol names itself.
  -->
  <xsl:function name="eo:borne" as="xs:string*">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="sides" select="eo:sides($meta)"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="$record/*[not(@attr = 'ρ')]"/>
    <xsl:sequence select="if (matches($meta, '^𝜎\d+$')) then $meta else if (exists($sides)) then eo:branching($sides) else (eo:path($meta) ! tokenize(., '\.')[1][. != 'Φ'] ! eo:borne(.), $record/@of ! tokenize(normalize-space(.), '\.')[1][. != 'Φ'] ! eo:borne(.), eo:origins($binds))"/>
  </xsl:function>
  <!-- The symbols the message a flow throws is built from, or nothing when it throws none. -->
  <xsl:function name="eo:bearing" as="xs:string*">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="eo:stop($leaf)"/>
    <xsl:if test="exists($stop)">
      <xsl:sequence select="eo:carried(normalize-space($stop))"/>
    </xsl:if>
  </xsl:function>
  <!-- The symbols the message of a copy of "throw" is built from, where the copy is named by its meta. -->
  <xsl:function name="eo:carried" as="xs:string*">
    <xsl:param name="copy" as="xs:string"/>
    <xsl:sequence select="eo:borne(normalize-space((key('eo:recorded', $copy, $eo:doc)/*[@attr = 'x'])[1]))"/>
  </xsl:function>
  <!--
  The symbol the root of a flow dataizes, or nothing when the flow throws
  or came down to a constant. A flow that did none of these is a taint.
  A symbol planted for a local attribute stands for the entire object,
  so returning it preserves every attribute that bare data would lose.
  -->
  <xsl:function name="eo:root" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="root" select="eo:rooted($leaf)[self::manufactured]"/>
    <xsl:choose>
      <xsl:when test="exists($root)">
        <xsl:variable name="symbol" select="string($root)"/>
        <xsl:variable name="bare" select="if (map:contains($eo:voids, $symbol)) then $eo:voids($symbol)[2] != 'attribute' and not($eo:identity = concat('ξ.', $eo:voids($symbol)[1])) and exists(eo:returns($locator)) else not(eo:type($symbol) = 'Phi')"/>
        <xsl:if test="not(eo:constant($symbol)) and empty($eo:around) and $bare">
          <xsl:sequence select="eo:bare($symbol)"/>
        </xsl:if>
        <xsl:sequence select="$symbol"/>
      </xsl:when>
      <xsl:when test="exists(eo:stop($leaf)) or exists(eo:fixed($leaf))"/>
      <xsl:otherwise>
        <xsl:sequence select="eo:rootless($leaf)"/>
      </xsl:otherwise>
    </xsl:choose>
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
        <xsl:sequence select="eo:taint(concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference does not say what ', $locator, ' returns'))"/>
      </xsl:when>
      <xsl:when test="exists($others)">
        <xsl:sequence select="eo:taint(concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($others, ' and '), ', and bare data would lose the object around it'))"/>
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
        <xsl:sequence select="eo:taint(concat('The root ', $bytes, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($types, ' or '), ', and bare data is one of them only'))"/>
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
  <xsl:variable name="eo:wrapper" select="$eo:applied[*/@attr = 'φ' or exists($eo:payload[eo:preserves($eo:formation, .)])]"/>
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
  <xsl:function name="eo:decorated" as="xs:string">
    <xsl:param name="data" as="xs:string"/>
    <xsl:if test="$eo:wrapper/*/@attr != 'φ'">
      <xsl:variable name="reached" select="eo:reached()"/>
      <xsl:for-each select="($reached ! eo:recorded(.))[1]">
        <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' depends on a live record from ', @λ, ' that must be shared across reads'))"/>
      </xsl:for-each>
      <xsl:for-each select="($eo:doc//looped[@symbol = $reached])[1]">
        <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' depends on a loop phino cut at ', @of, ' for ', @symbol))"/>
      </xsl:for-each>
    </xsl:if>
    <xsl:variable name="binding" select="eo:literal(eo:unveiled($eo:wrapper/*/@attr))"/>
    <xsl:sequence select="concat('new PhApplication(', eo:global($eo:around), ', &quot;', $binding, '&quot;, ', $data, ')')"/>
  </xsl:function>
  <!-- The objects "Data.ToPhi" makes of a Java value, each with the type of that value. -->
  <xsl:variable name="eo:carriers" as="map(xs:string, xs:string)" select="map {'Φ.number': 'double', 'Φ.bytes': 'byte[]'}"/>
  <!--
  The Java of the root of a flow as the object the atom returns: inside the
  object the protocol names around it, or, when the protocol names none, a
  void and a copy as they are, and data wrapped into the carrier the tables
  of "eo:infer" give the body, since bytes alone do not say what they
  are.
  -->
  <xsl:function name="eo:returned" as="xs:string">
    <xsl:param name="root" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($eo:around) and (map:contains($eo:voids, $root) or eo:type($root) = 'Phi')">
        <xsl:sequence select="eo:argument($root)"/>
      </xsl:when>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($root, eo:carrier($root)), ')')"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around) and not(map:contains($eo:voids, $root)) and not(eo:type($root) = 'Phi')">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($root, $eo:carriers($eo:around)), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:argument($root))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of the bytes a flow came down to as the object the atom returns:
  inside the object the protocol names around them, or, when the protocol
  names none, wrapped into the carrier the tables of "eo:infer" give
  the body.
  -->
  <xsl:function name="eo:constant-returned" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($bytes, eo:carrier($bytes)), ')')"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($bytes, $eo:carriers($eo:around)), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:literal-of($bytes, 'Phi'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  Every symbol some flow reaches, in the order phino minted them. The roots
  are read at the leaves, and the condition of every fork where it forks,
  and each symbol reached reaches the symbols it reads, whatever their
  numbers are, since phino numbers the symbols of an answer it renamed
  from an earlier one in the order they appear in that answer, so a
  symbol may read one with a greater number. A root that is a void is
  returned as the object it is, and is never read as data at all, and
  neither is a root that is a constant. A joined symbol reads its
  condition and both of its branches, and a deferred one the arguments it
  binds that are no voids, since a void bound to a copy is the object it
  is as well. A symbol phino fed arguments to is deferred too, and reads
  the record it copies. A symbol that nothing defines, or one that reads itself
  through the symbols it reads, leaves the atom nothing to compute it by.
  -->
  <xsl:function name="eo:reached" as="xs:string*">
    <xsl:variable name="all" select="distinct-values(($eo:doc//(minted | joined | deferred | looped | fed | opaque)/@symbol, map:keys($eo:voids)))"/>
    <xsl:variable name="seeds" as="xs:string*" select="distinct-values((map:keys($eo:leaves) ! (eo:root($eo:leaves(.)), eo:bearing($eo:leaves(.)))[not(map:contains($eo:voids, .)) and not(eo:constant(.))], map:keys($eo:nodes) ! $eo:nodes(.)[not(eo:constant(.))]))"/>
    <xsl:variable name="reached" select="map:keys(eo:closure(map:merge($seeds ! map:entry(string(.), true())), $seeds ! string(.), map:merge($all ! map:entry(string(.), true()))))"/>
    <xsl:for-each select="$reached[not(. = $all)][1]">
      <xsl:sequence select="eo:taint(concat('The symbol ', ., ' of the entry ', $number, ' is read, while nothing defines it'))"/>
    </xsl:for-each>
    <xsl:for-each select="sort(eo:circular(map:merge($reached ! map:entry(string(.), true()))), (), eo:serial#1)[1]">
      <xsl:sequence select="eo:taint(concat('The symbol ', ., ' of the entry ', $number, ' reads itself, through the symbols it reads'))"/>
    </xsl:for-each>
    <xsl:sequence select="sort($reached, (), eo:serial#1)"/>
  </xsl:function>
  <!--
  The symbols reached, and every symbol the ones just reached read, again
  and again, until no new one comes. A symbol that nothing defines reads
  nothing.
  -->
  <xsl:function name="eo:closure" as="map(xs:string, xs:boolean)">
    <xsl:param name="reached" as="map(xs:string, xs:boolean)"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="all" as="map(xs:string, xs:boolean)"/>
    <xsl:variable name="next" select="distinct-values($fresh[map:contains($all, .)] ! eo:reads(.)[not(eo:constant(.))])[not(map:contains($reached, .))]"/>
    <xsl:sequence select="if (empty($next)) then $reached else eo:closure(map:merge(($reached, $next ! map:entry(string(.), true()))), $next, $all)"/>
  </xsl:function>
  <!--
  The symbols that read themselves, or read one that does, through the
  symbols they read. Those that read only symbols out of the rest are taken
  away, again and again, and what is left can never be computed first.
  -->
  <xsl:function name="eo:circular" as="xs:string*">
    <xsl:param name="left" as="map(xs:string, xs:boolean)"/>
    <xsl:variable name="free" select="map:keys($left)[every $read in eo:reads(.)[not(eo:constant(.))] satisfies not(map:contains($left, $read))]"/>
    <xsl:sequence select="if (empty($free)) then map:keys($left) else eo:circular(map:remove($left, $free))"/>
  </xsl:function>
  <!--
  The symbols and constants the atom reads to compute a symbol. A joined
  symbol reads its condition, the branches that are no terminators, and
  the symbols the message it throws is built from. A cut that stands for
  a copy, as "eo:entered" finds, reads the symbols of that copy. A
  deferred symbol reads
  the arguments it binds that are no voids, and the symbols of the record
  it copies, when phino names the object by a meta, or, when that record
  is the fork of an atom, the condition of the fork, even a void, since
  the atom forks on its bytes, and the sides it may take. A minted symbol
  reads its operands. A void reads nothing.
  -->
  <xsl:function name="eo:reads" as="xs:string*" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="exists(key('eo:joined', $symbol, $eo:doc))">
        <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1]"/>
        <xsl:sequence select="(eo:condition($joined), ('left', 'right') ! eo:branch($joined, .)[not(. = $joined/@terminator)], $joined[@terminator = (@left, @right) and @raised] ! eo:carried(string(@raised)))"/>
      </xsl:when>
      <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc)[1] ! eo:entered(.))">
        <xsl:sequence select="eo:borne(eo:entered(key('eo:deferred', $symbol, $eo:doc)[1]))[not(map:contains($eo:voids, .))]"/>
      </xsl:when>
      <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc))">
        <xsl:variable name="copy" select="key('eo:deferred', $symbol, $eo:doc)[1]"/>
        <xsl:variable name="raw" select="string(($copy/@object, $copy/@of)[1])"/>
        <xsl:variable name="head" select="tokenize($raw, '\.')[1][. != 'Φ']"/>
        <xsl:variable name="sides" select="if (exists($head)) then eo:sides($raw) else ()"/>
        <xsl:variable name="forks" select="if (exists($sides)) then ($sides, eo:arguments($copy)) else ()"/>
        <xsl:sequence select="($forks[@attr = 'on🌵'][last()][self::symbol] ! normalize-space(.), (if (exists($forks)) then eo:branching($forks) else (eo:origins(eo:arguments($copy)), $head ! eo:borne(.)))[not(map:contains($eo:voids, .))])"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $symbol)"/>
      <xsl:when test="exists(eo:callable-firing($symbol))">
        <xsl:sequence select="eo:origins(eo:binds(eo:callable-record($symbol)))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:operands($symbol)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
