<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_placing" version="3.0">
  <!--
  Here we decide where every slot of the tree is computed. A frame is the
  main of the tree, or a slot with a method of its own. A slot of a double
  or a bool that only one frame reads becomes a local variable of that
  frame, and any other slot gets a method, which keeps what it computed.
  There are three kinds of slots that may become a local. A "pure" one
  is arithmetic over constants and locals. It cannot throw and touches no
  object, so nobody can tell when it ran, and it may stand before the fork
  whose sides read it. A "mixed" one reads a method, or throws on one of
  its sides, so it stands exactly where the frame first reads it. A
  "heavy" one also dataizes an object or calls a recursion, so no path may
  compute it twice.
  -->
  <!--
  The tree with every frame turned into the statements of a Java method,
  and with the slots that became locals taken out. The slots named in the
  second argument get methods whatever they are. A slot that turns out to
  be unfit for a local, since a frame reads it where a local cannot be
  computed first, gets a method too, and the work starts again. Once every
  value has its place, "eo:signed" spells the differences, the negations, and
  the equalities of doubles, and a method that nobody calls after that goes away.
  -->
  <xsl:function name="eo:placed" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="homed" select="eo:homed($tree, $kept)"/>
    <xsl:variable name="frames" select="$homed/tree/(main | slot[@kind = 'method'])"/>
    <xsl:variable name="states" as="map(*)*" select="$frames ! eo:sunk(*, '', eo:opening(*))"/>
    <xsl:variable name="unfit" select="distinct-values($states?unfit)"/>
    <xsl:choose>
      <xsl:when test="exists($unfit[not(. = $kept)])">
        <xsl:sequence select="eo:placed($tree, ($kept, $unfit))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:alive(eo:signed(eo:planting(for $i in 1 to count($frames) return eo:reframed($frames[$i], $states[$i]?lines))))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The slots that dataize an object or call a recursion. -->
  <xsl:function name="eo:costly" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:sequence select="$tree/tree/slot[.//(cast[@from = 'Phi'] | helper | next)]/@name ! string(.)"/>
  </xsl:function>
  <!-- How many nodes a value may have inside and still go without a name. -->
  <xsl:variable name="eo:large" as="xs:integer" select="12"/>
  <!-- A frame with these statements in it. -->
  <xsl:function name="eo:reframed" as="element()">
    <xsl:param name="frame" as="element()"/>
    <xsl:param name="lines" as="element()*"/>
    <xsl:element name="{name($frame)}">
      <xsl:sequence select="$frame/@*, $lines"/>
    </xsl:element>
  </xsl:function>
  <!-- What is known before the first statement of a frame. -->
  <xsl:function name="eo:opening" as="map(*)">
    <xsl:param name="body" as="element()*"/>
    <xsl:sequence select="map {'known': map {}, 'lines': (), 'spent': (), 'unfit': (), 'must': eo:sure($body), 'stirs': 0, 'bound': false(), 'value': (), 'loose': false()}"/>
  </xsl:function>
  <!-- The tree with the kind of every slot written into it. -->
  <xsl:function name="eo:homed" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="kept" as="xs:string*"/>
    <xsl:variable name="marked" select="eo:planting(($tree/tree/main, $tree/tree/slot ! eo:marked(., $kept)))"/>
    <xsl:variable name="nested" select="eo:nested($marked)"/>
    <xsl:sequence select="eo:planting(($nested/tree/main, $nested/tree/slot ! eo:kinded(.)))"/>
  </xsl:function>
  <!--
  The tree where a local that is read only once stands right where it is
  read, and has no name. It is computed at the same moment there, so
  nothing changes but the number of names. A value that is large already
  keeps its name, so that no line of the Java grows without an end.
  -->
  <xsl:function name="eo:nested" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="single" select="$tree/tree/slot[return][eo:local-of(.)][count(key('eo:reading', @name, $tree)) = 1][empty(key('eo:reading', @name, $tree)/ancestor::supplier)][count(.//*) le $eo:large]"/>
    <xsl:variable name="inner" select="$single[not(.//read/@of = $single/@name)]"/>
    <xsl:choose>
      <xsl:when test="empty($inner)">
        <xsl:sequence select="$tree"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="next" as="document-node()">
          <xsl:apply-templates select="$tree" mode="eo:nested">
            <xsl:with-param name="values" select="map:merge($inner ! map:entry(string(@name), return/*))" tunnel="yes"/>
          </xsl:apply-templates>
        </xsl:variable>
        <xsl:sequence select="eo:nested($next)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:mode name="eo:nested" on-no-match="shallow-copy"/>
  <xsl:template match="slot" mode="eo:nested">
    <xsl:param name="values" as="map(xs:string, element())" tunnel="yes"/>
    <xsl:if test="not(map:contains($values, @name))">
      <xsl:next-match/>
    </xsl:if>
  </xsl:template>
  <xsl:template match="read" mode="eo:nested">
    <xsl:param name="values" as="map(xs:string, element())" tunnel="yes"/>
    <xsl:sequence select="($values(string(@of)), .)[1]"/>
  </xsl:template>
  <!-- A slot that says whether it may become a local at all. -->
  <xsl:function name="eo:marked" as="element(slot)">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:param name="kept" as="xs:string*"/>
    <slot fit="{not($slot/@name = $kept) and $slot/@params = '' and ($slot/@bare or $slot/@type = ('double', 'boolean')) and empty($slot/let) and empty(key('eo:reading', $slot/@name, root($slot))[ancestor::lazy]) and (every $value in $slot//(return | test)/descendant::* satisfies eo:arithmetic($value))}">
      <xsl:sequence select="$slot/@*, $slot/*"/>
    </slot>
  </xsl:function>
  <!-- A slot that says where it is computed, as its kind. -->
  <xsl:function name="eo:kinded" as="element(slot)">
    <xsl:param name="slot" as="element(slot)"/>
    <slot kind="{if (not(eo:local-of($slot))) then 'method' else if (eo:pure($slot)) then 'pure' else if ($slot//(cast[@from = 'Phi'] | helper | next)) then 'heavy' else 'mixed'}">
      <xsl:sequence select="$slot/@*, $slot/*"/>
    </slot>
  </xsl:function>
  <!--
  Whether a node is arithmetic: an operation the table calls total, since
  it gives a value for any operands and touches nothing else, a value it
  works on, or a call of a recursion of doubles. Whatever stands inside a
  value that is dataized belongs to that value.
  -->
  <xsl:function name="eo:arithmetic" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value[self::const or self::local or self::read[@params = ''] or self::not or self::bits or self::pick or self::cast or self::helper or self::borrow or self::next[@type = 'double'] or self::pull or self::supplied or self::supplier or self::op[@bare or eo:spelling-row(.)/@total] or ancestor::cast[@from = 'Phi']])"/>
  </xsl:function>
  <!-- Whether a slot is computed in a local, wherever it is read. -->
  <xsl:function name="eo:local-of" as="xs:boolean" cache="yes">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:sequence select="$slot/@fit = 'true' and (eo:pure($slot) or count(eo:homes($slot)) = 1)"/>
  </xsl:function>
  <!-- The frames that read a slot, right away or through the locals they hold. -->
  <xsl:function name="eo:homes" as="xs:string*" cache="yes">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:variable name="owners" select="key('eo:reading', $slot/@name, root($slot))/ancestor::*[self::slot or self::main][1]"/>
    <xsl:sequence select="distinct-values($owners ! (if (self::slot and eo:local-of(.)) then eo:homes(.) else string(@name)))"/>
  </xsl:function>
  <!-- Whether a slot is arithmetic over constants, locals and other such slots. -->
  <xsl:function name="eo:pure" as="xs:boolean" cache="yes">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:sequence select="$slot/@fit = 'true' and empty($slot//(throw | helper | next | pull | cast[@from = 'Phi'] | cast[@from = 'byte[]'] | borrow[@asked] | op[not(eo:spelling-row(.)/@total)])) and (every $read in $slot//read satisfies eo:pure(key('eo:slots', $read/@of, root($slot))))"/>
  </xsl:function>
  <!--
  The slots a body reads for sure, on every path that comes to its end,
  right away or through the locals it reads for sure. A side that throws
  never comes to its end, so the other side alone decides.
  -->
  <xsl:function name="eo:sure" as="xs:string*">
    <xsl:param name="body" as="element()*"/>
    <xsl:variable name="fork" select="$body/self::fork"/>
    <xsl:variable name="sides" select="$fork/(left | right)[not(throw)]"/>
    <xsl:variable name="first" select="$sides[1] ! eo:sure(*)"/>
    <xsl:sequence select="distinct-values((eo:strict(($body except $fork, $fork/test)) ! eo:surely(key('eo:slots', @of, root(.))), if (count($sides) = 2) then $first[. = eo:sure($sides[2]/*)] else $first))"/>
  </xsl:function>
  <!-- A slot, and what it reads for sure when it is a local. -->
  <xsl:function name="eo:surely" as="xs:string*" cache="yes">
    <xsl:param name="slot" as="element(slot)?"/>
    <xsl:sequence select="$slot ! (string(@name), if (@kind = 'method') then () else eo:sure(*))"/>
  </xsl:function>
  <!--
  The reads that run whenever these values are computed: none of a lazy
  value, and only of the first operand of a choice, an "and" or an "or".
  -->
  <xsl:function name="eo:strict" as="element(read)*">
    <xsl:param name="values" as="element()*"/>
    <xsl:sequence select="$values ! (if (self::read) then . else if (self::lazy or self::supplier) then () else if (eo:choosing(.)) then eo:strict(*[1]) else eo:strict(*))"/>
  </xsl:function>
  <!-- Whether a value computes only its first operand for sure. -->
  <xsl:function name="eo:choosing" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value[self::pick or self::op[@λ = $eo:choices]])"/>
  </xsl:function>
  <!-- The slots a body may read, right away or through the locals it reads. -->
  <xsl:function name="eo:touched" as="xs:string*">
    <xsl:param name="body" as="element()*"/>
    <xsl:sequence select="distinct-values($body//read ! eo:touches(key('eo:slots', @of, root(.))))"/>
  </xsl:function>
  <!-- A slot, and what it may read when it is a local, each after what it reads itself. -->
  <xsl:function name="eo:touches" as="xs:string*" cache="yes">
    <xsl:param name="slot" as="element(slot)?"/>
    <xsl:sequence select="$slot ! (if (@kind = 'method') then () else eo:touched(*), string(@name))"/>
  </xsl:function>
  <!--
  The statements of a body, which put its value into a sink: they return
  it, when the sink has no name, or assign it to the variable the sink
  names. A side that ends the method needs no "else" after it, so the
  other side goes on at the same depth. A slot that only this body reads
  gives its value right to the sink, and not to a variable of its own.
  -->
  <xsl:function name="eo:sunk" as="map(*)">
    <xsl:param name="body" as="element()*"/>
    <xsl:param name="sink" as="xs:string"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="opened" select="fold-left($body/self::let, $state, function($s, $let) { eo:leaving($s, $let) })"/>
    <xsl:variable name="ending" select="$body[last()]"/>
    <xsl:choose>
      <xsl:when test="$ending/self::fork">
        <xsl:sequence select="eo:split($ending, $sink, $opened)"/>
      </xsl:when>
      <xsl:when test="$ending/self::throw">
        <xsl:variable name="worked" select="eo:all($ending/*, $opened, true())"/>
        <xsl:variable name="line" as="element()">
          <throw>
            <xsl:sequence select="$worked?value"/>
          </throw>
        </xsl:variable>
        <xsl:sequence select="eo:adding($worked, $line, true())"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="slot" select="$ending/read[not(map:contains($opened?known, @of))] ! key('eo:slots', @of, root(.))[@kind != 'method']"/>
        <xsl:choose>
          <xsl:when test="exists($slot) and ($sink = '' or count(key('eo:reading', $slot/@name, root($slot))) = 1) and not($slot/@name = $opened?spent)">
            <xsl:sequence select="eo:sunk($slot/*, $sink, if ($slot/@kind = 'heavy') then map:put($opened, 'spent', ($opened?spent, string($slot/@name))) else $opened)"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:variable name="worked" select="eo:worked($ending/*, $opened, true())"/>
            <xsl:variable name="copied" select="$worked?lines[last()]/self::let[$worked?value/self::local/@name = @name]"/>
            <xsl:sequence select="if (exists($copied)) then eo:with($worked, map {'lines': ($worked?lines[position() lt last()], eo:ended($sink, $copied/*))}) else eo:adding($worked, eo:ended($sink, $worked?value), $worked?loose)"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The statement that puts a value into a sink. -->
  <xsl:function name="eo:ended" as="element()">
    <xsl:param name="sink" as="xs:string"/>
    <xsl:param name="value" as="element()"/>
    <xsl:choose>
      <xsl:when test="$sink = ''">
        <return>
          <xsl:sequence select="$value"/>
        </return>
      </xsl:when>
      <xsl:otherwise>
        <assign name="{$sink}">
          <xsl:sequence select="$value"/>
        </assign>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- A local the protocol itself asks for, as a statement. -->
  <xsl:function name="eo:leaving" as="map(*)">
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="let" as="element(let)"/>
    <xsl:variable name="worked" select="eo:worked($let/*, $state, true())"/>
    <xsl:sequence select="eo:adding($worked, eo:letting($let/@name, $let/@type, $worked?value), $worked?loose)"/>
  </xsl:function>
  <!-- The statement that names a value. -->
  <xsl:function name="eo:letting" as="element(let)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="value" as="element()"/>
    <let name="{$name}" type="{$type}">
      <xsl:sequence select="$value"/>
    </let>
  </xsl:function>
  <!-- One more statement, which may throw or touch an object when it stirs. -->
  <xsl:function name="eo:adding" as="map(*)">
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="lines" as="element()*"/>
    <xsl:param name="stirring" as="xs:boolean"/>
    <xsl:sequence select="eo:with($state, map {'lines': ($state?lines, $lines), 'stirs': $state?stirs + (if ($stirring) then 1 else 0)})"/>
  </xsl:function>
  <!-- A state with some of what it knows replaced. -->
  <xsl:function name="eo:with" as="map(*)">
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="fresh" as="map(*)"/>
    <xsl:sequence select="map:merge(($state, $fresh), map {'duplicates': 'use-last'})"/>
  </xsl:function>
  <!-- The statement that runs others when a condition holds. -->
  <xsl:function name="eo:when" as="element(if)">
    <xsl:param name="test" as="element()"/>
    <xsl:param name="then" as="element()*"/>
    <xsl:param name="else" as="element()*"/>
    <if>
      <test>
        <xsl:sequence select="$test"/>
      </test>
      <then>
        <xsl:sequence select="$then"/>
      </then>
      <xsl:if test="exists($else)">
        <else>
          <xsl:sequence select="$else"/>
        </else>
      </xsl:if>
    </if>
  </xsl:function>
  <!--
  What is known right before the "if" of a fork: its condition is worked
  out, and every pure slot that a side reads and that every path through
  this block reads anyway is computed already, since a local of one side
  is out of the scope of whatever goes after the fork. A slot that is not
  pure is computed there too, when it is the first thing both sides do.
  -->
  <xsl:function name="eo:tested" as="map(*)">
    <xsl:param name="fork" as="element(fork)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="test" select="eo:worked($fork/test/*, $state, true())"/>
    <xsl:variable name="shared" select="key('eo:slots', eo:touched($fork/(left | right))[. = $state?must], root($fork))[@kind = 'pure']"/>
    <xsl:variable name="hoisted" select="fold-left($shared, $test, function($s, $slot) { eo:slotted($slot, $s) })"/>
    <xsl:sequence select="eo:with(if ($test?loose or exists($fork/(left | right)/throw)) then $hoisted else eo:meeting($fork, $hoisted), map {'value': $test?value, 'loose': $test?loose})"/>
  </xsl:function>
  <!-- What is known when every slot both sides of a fork start with is computed before it. -->
  <xsl:function name="eo:meeting" as="map(*)">
    <xsl:param name="fork" as="element(fork)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="first" select="$fork/(left | right) ! eo:leading(*, $state)"/>
    <xsl:sequence select="if (count($first) = 2 and $first[1] = $first[2]) then eo:meeting($fork, eo:slotted(key('eo:slots', $first[1], root($fork)), $state)) else $state"/>
  </xsl:function>
  <!--
  The slot a body starts with, which is the first one it reads that is
  not known yet and is not pure, or nothing when the body may do anything
  else before that read, or when that slot has a method of its own.
  -->
  <xsl:function name="eo:leading" as="xs:string?">
    <xsl:param name="body" as="element()*"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="value" select="if (count($body) = 1) then $body/(self::return | self::fork/test)/* else ()"/>
    <xsl:variable name="slot" select="(eo:strict($value)[not(map:contains($state?known, @of))] ! key('eo:slots', @of, root(.))[not(@kind = 'pure')])[1]"/>
    <xsl:sequence select="$slot[@kind != 'method'][not(@name = $state?spent)][empty($value/descendant-or-self::*[self::take or self::helper or self::next or self::pull or self::cast[@from = ('Phi', 'byte[]')]])]/@name"/>
  </xsl:function>
  <!-- What is known where a side of a fork starts. -->
  <xsl:function name="eo:entering" as="map(*)">
    <xsl:param name="side" as="element()"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:sequence select="eo:with($state, map {'lines': (), 'must': distinct-values(($state?must, eo:sure($side/*))), 'bound': false()})"/>
  </xsl:function>
  <!-- What is known after a fork, when its sides ended in these states. -->
  <xsl:function name="eo:leaving-fork" as="map(*)">
    <xsl:param name="tested" as="map(*)"/>
    <xsl:param name="sides" as="map(*)*"/>
    <xsl:sequence select="eo:with($tested, map {'spent': distinct-values($sides?spent), 'unfit': distinct-values($sides?unfit), 'stirs': $tested?stirs + (if ($tested?loose or (some $side in $sides satisfies $side?stirs gt $tested?stirs)) then 1 else 0)})"/>
  </xsl:function>
  <!-- The statements of a fork whose sides put their values into a sink. -->
  <xsl:function name="eo:split" as="map(*)">
    <xsl:param name="fork" as="element(fork)"/>
    <xsl:param name="sink" as="xs:string"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="tested" select="eo:tested($fork, $state)"/>
    <xsl:variable name="left" select="eo:sunk($fork/left/*, $sink, eo:entering($fork/left, $tested))"/>
    <xsl:variable name="right" select="eo:sunk($fork/right/*, $sink, eo:entering($fork/right, $tested))"/>
    <xsl:variable name="after" select="eo:leaving-fork($tested, ($left, $right))"/>
    <xsl:variable name="lines" as="element()*">
      <xsl:choose>
        <xsl:when test="$fork/right/throw and not($fork/left/throw)">
          <xsl:sequence select="eo:when(eo:negated($tested?value), $right?lines, ()), $left?lines"/>
        </xsl:when>
        <xsl:when test="$sink = '' or $fork/left/throw">
          <xsl:sequence select="eo:when($tested?value, $left?lines, ()), $right?lines"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="eo:when($tested?value, $left?lines, $right?lines)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:sequence select="eo:adding($after, $lines, false())"/>
  </xsl:function>
  <!--
  A slot computed in a local right here, whose value is that local from
  now on, or the constant or the other local it came down to. A fork with
  a side that throws is a guard, an "if" with the throw inside, and the
  slot is its other side. A fork whose sides need no statements is a
  choice of one of two values. A slot that is read only once is the value
  itself, with no local, unless the value is large.
  -->
  <xsl:function name="eo:slotted" as="map(*)">
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="name" select="string($slot/@name)"/>
    <xsl:choose>
      <xsl:when test="map:contains($state?known, $name)">
        <xsl:sequence select="eo:with($state, map {'value': $state?known($name), 'loose': false()})"/>
      </xsl:when>
      <xsl:when test="$name = $state?spent">
        <xsl:sequence select="eo:with($state, map {'unfit': ($state?unfit, $name), 'value': key('eo:reading', $name, root($slot))[1], 'loose': false()})"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="worked" select="eo:with(eo:solved($slot/*, $slot, eo:with($state, map {'bound': false()})), map {'bound': $state?bound})"/>
        <xsl:variable name="single" select="$worked?value[count(.//*) le $eo:large] and count(key('eo:reading', $name, root($slot))) = 1"/>
        <xsl:variable name="spent" select="eo:with($worked, map {'spent': ($worked?spent, $name[$slot/@kind = 'heavy'])})"/>
        <xsl:variable name="value" select="if ($worked?value[self::local or self::const]) then $worked?value else eo:local($name, $slot/@type)"/>
        <xsl:choose>
          <xsl:when test="$single">
            <xsl:sequence select="$spent"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:variable name="after" select="if (empty($worked?value) or $value is $worked?value) then $spent else eo:adding($spent, eo:letting($name, $slot/@type, $worked?value), $worked?loose)"/>
            <xsl:sequence select="eo:with($after, map {'known': map:put($after?known, $name, $value), 'value': $value, 'loose': false()})"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The value of the body of a slot, or nothing when its statements assigned the slot already. -->
  <xsl:function name="eo:solved" as="map(*)">
    <xsl:param name="body" as="element()*"/>
    <xsl:param name="slot" as="element(slot)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="fork" select="$body/self::fork"/>
    <xsl:choose>
      <xsl:when test="empty($fork)">
        <xsl:sequence select="eo:worked($body/self::return/*, $state, true())"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="tested" select="eo:tested($fork, $state)"/>
        <xsl:variable name="stop" select="$fork/(left | right)[throw][1]"/>
        <xsl:choose>
          <xsl:when test="exists($stop)">
            <xsl:variable name="thrown" select="eo:sunk($stop/*, '', eo:entering($stop, $tested))"/>
            <xsl:variable name="guarded" select="eo:adding(eo:leaving-fork($tested, $thrown), eo:when(if ($stop/self::left) then $tested?value else eo:negated($tested?value), $thrown?lines, ()), true())"/>
            <xsl:sequence select="eo:solved($fork/(left | right)[not(. is $stop)]/*, $slot, $guarded)"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:variable name="sides" select="$fork/(left | right) ! eo:worked(return/*, eo:entering(., $tested), true())"/>
            <xsl:choose>
              <xsl:when test="empty($sides?lines)">
                <xsl:sequence select="eo:with(eo:leaving-fork(eo:with($tested, map {'loose': false()}), $sides), map {'value': eo:picking($tested?value, $sides[1]?value, $sides[2]?value), 'loose': $tested?loose or $sides?loose = true()})"/>
              </xsl:when>
              <xsl:otherwise>
                <xsl:variable name="declared" as="element()">
                  <declare name="{$slot/@name}" type="{$slot/@type}"/>
                </xsl:variable>
                <xsl:variable name="split" select="eo:split($fork, $slot/@name, eo:with($state, map {'lines': ()}))"/>
                <xsl:variable name="ahead" select="count($tested?lines) - count($state?lines)"/>
                <xsl:sequence select="eo:with($split, map {'lines': ($state?lines, subsequence($split?lines, 1, $ahead), $declared, subsequence($split?lines, $ahead + 1)), 'value': (), 'loose': false()})"/>
              </xsl:otherwise>
            </xsl:choose>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  A value with every slot it reads worked out before it. The state says
  what the value came to, and whether it is loose, which means that it may
  throw or touch an object once it is computed. A slot a value reads only
  sometimes is worked out before the value only when it is pure. A helper
  takes its capture as it is when it is worked out already, and otherwise
  takes a supplier, which asks for it only when the helper needs it.
  -->
  <xsl:function name="eo:worked" as="map(*)">
    <xsl:param name="value" as="element()"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="strict" as="xs:boolean"/>
    <xsl:choose>
      <xsl:when test="$value/self::read">
        <xsl:sequence select="eo:got($value, $state, $strict)"/>
      </xsl:when>
      <xsl:when test="$value/self::supplier">
        <xsl:variable name="worked" select="eo:worked($value/*, $state, false())"/>
        <xsl:sequence select="eo:with($worked, map {'value': if ($worked?value/descendant-or-self::read) then $value else $worked?value, 'loose': false()})"/>
      </xsl:when>
      <xsl:when test="$value/self::supplied">
        <xsl:sequence select="eo:with($state, map {'value': ($state?known(string($value/@of)), eo:local('capture', 'double'))[1], 'loose': false()})"/>
      </xsl:when>
      <xsl:when test="$value/self::lazy or empty($value/*)">
        <xsl:sequence select="eo:with($state, map {'value': $value, 'loose': exists($value/self::pull)})"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="total" select="empty($value/self::guard) and empty($value/self::op[not(eo:spelling-row(.)/@total)])"/>
        <xsl:variable name="parts" select="eo:all($value/*, $state, $strict and ($total or exists($value/@bare)) and not(eo:choosing($value)))"/>
        <xsl:variable name="choice" select="if (eo:choosing($value)) then eo:chosen($value/*, $state, $strict) else $parts"/>
        <xsl:variable name="built" as="element()">
          <xsl:element name="{name($value)}">
            <xsl:sequence select="$value/@*, $choice?value"/>
          </xsl:element>
        </xsl:variable>
        <xsl:sequence select="eo:with($choice, map {'value': $built, 'loose': $choice?loose or not($total) or exists($value[self::take or self::helper or self::next or self::cast[@from = 'Phi'] or self::cast[@from = 'byte[]'][not(eo:eight-long(*))]])})"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- Whether a value reads a slice of eight bytes in a static method, which always turns into a double. -->
  <xsl:function name="eo:eight-long" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value/self::read ! key('eo:slots', @of, root(.))/return/op[@bare][@λ = 'L_bytes_slice']/*[3][self::const][@bytes = '40-20-00-00-00-00-00-00'])"/>
  </xsl:function>
  <!-- The operands of a value that computes only the first of them for sure. -->
  <xsl:function name="eo:chosen" as="map(*)">
    <xsl:param name="operands" as="element()*"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="strict" as="xs:boolean"/>
    <xsl:variable name="first" select="eo:worked($operands[1], $state, $strict)"/>
    <xsl:variable name="rest" select="eo:all($operands[position() gt 1], $first, false())"/>
    <xsl:sequence select="eo:with($rest, map {'value': ($first?value, $rest?value), 'loose': $first?loose or $rest?loose})"/>
  </xsl:function>
  <!--
  A few values one after another, as Java computes them. When one of them
  needs a statement that stirs, and a value before it is loose, that
  statement would overtake the value. Then every method the values read is
  called in a statement of its own first, and when even that is not
  enough, the slots the later value reads get methods.
  -->
  <xsl:function name="eo:all" as="map(*)">
    <xsl:param name="values" as="element()*"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="strict" as="xs:boolean"/>
    <xsl:variable name="start" select="map {'state': $state, 'values': (), 'loose': false(), 'late': ()}"/>
    <xsl:variable name="end" select="fold-left($values, $start, function($done, $value) { eo:one-more($done, $value, $strict) })"/>
    <xsl:choose>
      <xsl:when test="exists($end?late) and not($state?bound)">
        <xsl:sequence select="eo:with(eo:all($values, eo:with($state, map {'bound': true()}), $strict), map {'bound': false()})"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:with($end?state, map {'unfit': ($end?state?unfit, $end?late), 'value': $end?values, 'loose': $end?loose})"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- One more value after the ones already worked out. -->
  <xsl:function name="eo:one-more" as="map(*)">
    <xsl:param name="done" as="map(*)"/>
    <xsl:param name="value" as="element()"/>
    <xsl:param name="strict" as="xs:boolean"/>
    <xsl:variable name="worked" select="eo:worked($value, $done?state, $strict)"/>
    <xsl:variable name="late" select="if ($done?loose and $worked?stirs gt $done?state?stirs) then $value/descendant-or-self::read[not(map:contains($done?state?known, @of))]/@of ! key('eo:slots', ., root(.))[not(@kind = ('method', 'pure'))]/@name ! string(.) else ()"/>
    <xsl:sequence select="map {'state': $worked, 'values': ($done?values, $worked?value), 'loose': $done?loose or $worked?loose, 'late': ($done?late, $late)}"/>
  </xsl:function>
  <!-- The value of a read: a local, a call of a method, or a slot worked out right now. -->
  <xsl:function name="eo:got" as="map(*)">
    <xsl:param name="read" as="element(read)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:param name="strict" as="xs:boolean"/>
    <xsl:variable name="name" select="string($read/@of)"/>
    <xsl:variable name="slot" select="key('eo:slots', $name, root($read))"/>
    <xsl:choose>
      <xsl:when test="map:contains($state?known, $name)">
        <xsl:sequence select="eo:with($state, map {'value': $state?known($name), 'loose': false()})"/>
      </xsl:when>
      <xsl:when test="$slot/@kind = 'method' and $strict and $state?bound and $read/@params = ''">
        <xsl:variable name="value" select="eo:local($name, $read/@type)"/>
        <xsl:sequence select="eo:with(eo:adding($state, eo:letting($name, $read/@type, $read), true()), map {'known': map:put($state?known, $name, $value), 'value': $value, 'loose': false()})"/>
      </xsl:when>
      <xsl:when test="$slot/@kind = 'method'">
        <xsl:sequence select="eo:with($state, map {'value': $read, 'loose': true()})"/>
      </xsl:when>
      <xsl:when test="$strict or $slot/@kind = 'pure'">
        <xsl:sequence select="eo:slotted($slot, $state)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:with($state, map {'unfit': ($state?unfit, $name), 'value': $read, 'loose': true()})"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
