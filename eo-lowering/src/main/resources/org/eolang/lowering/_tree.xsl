<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_tree" version="3.0">
  <!--
  Here we build the tree that stands between the protocol and the Java. The
  root "tree" holds one "main", which is the lambda of the atom, and one
  "slot" for every symbol the flows reach and every object they build. The
  main and every slot hold a block: a few "let", each of which names a
  value, and then a "return", a "throw", or a "fork", which has a "test"
  and two blocks, "left" and "right". A value is one element that knows its
  Java type: a "read" of a slot, a "const", an "op" of the table of
  operations over the values inside it, a "cast" of a value to another
  type, a "call" of a constructor, a "take" of an attribute, a "pick" of
  one of two values, or a "lazy" value, which is built only when someone
  asks it for anything.
  The stylesheets that are included after this one rewrite the tree, one
  concern each, and "_printing.xsl" prints Java from it, once. So no one
  ever has to read Java back to learn what the protocol said already.
  -->
  <xsl:key name="eo:slots" match="slot" use="@name"/>
  <!-- The readers of a slot, and the next level is one, since it takes the double of the capture. -->
  <xsl:key name="eo:reading" match="read | supplied" use="@of"/>
  <!-- The formation of the entry, which is the "ρ" of the atom. -->
  <xsl:variable name="eo:self" as="element(self)">
    <self type="Phi"/>
  </xsl:variable>
  <!-- The tree of the entry, as the protocol says it, with nothing rewritten. -->
  <xsl:function name="eo:tree" as="document-node()">
    <xsl:param name="reached" as="xs:string*"/>
    <xsl:variable name="slots" as="element()*">
      <main type="Phi">
        <xsl:sequence select="eo:kept($reached), eo:block(())"/>
      </main>
      <xsl:sequence select="$reached ! eo:computing-slot(.)"/>
    </xsl:variable>
    <xsl:sequence select="eo:planting(($slots, eo:records($slots, ())))"/>
  </xsl:function>
  <!-- A tree of these slots. -->
  <xsl:function name="eo:planting" as="document-node()">
    <xsl:param name="slots" as="element()*"/>
    <xsl:document>
      <tree>
        <xsl:sequence select="$slots"/>
      </tree>
    </xsl:document>
  </xsl:function>
  <!--
  The slots of every record the elements read, and of every record those
  slots read in turn, in the order the reads are first met. A record has a
  slot of its own, and is not built in the place of every reader, since a
  record many readers share would otherwise be built, and computed by the
  program, once for each of them.
  -->
  <xsl:function name="eo:records" as="element(slot)*">
    <xsl:param name="elements" as="element()*"/>
    <xsl:param name="done" as="xs:string*"/>
    <xsl:variable name="fresh" select="distinct-values($elements/descendant-or-self::read/@of[not(starts-with(., '𝜎'))])[not(. = $done)]"/>
    <xsl:variable name="slots" select="$fresh ! eo:recording(.)"/>
    <xsl:sequence select="if (empty($fresh)) then () else ($slots, eo:records($slots, ($done, $fresh)))"/>
  </xsl:function>
  <!--
  The slot of a record: the object the record applies, or the double the
  atom computes in its place, as "eo:folded" explains.
  -->
  <xsl:function name="eo:recording" as="element(slot)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="meta" select="translate($name, '_', '·')"/>
    <xsl:variable name="folded" select="if (eo:proven-double($meta)) then eo:folded($meta, false()) else ()"/>
    <slot name="{$name}" type="{if (exists($folded)) then 'double' else 'Phi'}" params="">
      <return>
        <xsl:sequence select="($folded, eo:application($meta))[1]"/>
      </return>
    </slot>
  </xsl:function>
  <!-- The read of the slot of a record. -->
  <xsl:function name="eo:stored" as="element(read)">
    <xsl:param name="meta" as="xs:string"/>
    <read of="{eo:slot($meta)}" type="{if (eo:proven-double($meta) and exists(eo:folding($meta))) then 'double' else 'Phi'}" params=""/>
  </xsl:function>
  <!--
  The slot of a symbol. A void is dataized off the object the atom lives
  in, and a joined symbol asks its condition and computes the side it
  takes, and nothing of the other side. A symbol the λ of a stub minted
  dataizes the object of the stub, unless the table of operations spells
  that λ, a symbol of a field of a record reads that field off the record
  the slot takes, and a symbol any other λ minted is the operation of that
  λ over its operands.
  -->
  <xsl:function name="eo:computing-slot" as="element(slot)">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="type" select="eo:type($symbol)"/>
    <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1]"/>
    <slot name="{$symbol}" type="{$type}" params="{eo:params($symbol)}">
      <xsl:choose>
        <xsl:when test="map:contains($eo:voids, $symbol)">
          <return>
            <xsl:sequence select="eo:cast(eo:object($symbol), 'Phi', 'byte[]')"/>
          </return>
        </xsl:when>
        <xsl:when test="exists($joined)">
          <fork>
            <test>
              <xsl:sequence select="eo:value(eo:condition($joined), 'boolean')"/>
            </test>
            <left>
              <xsl:sequence select="eo:side($joined, 'left', $type)"/>
            </left>
            <right>
              <xsl:sequence select="eo:side($joined, 'right', $type)"/>
            </right>
          </fork>
        </xsl:when>
        <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc))">
          <return>
            <xsl:sequence select="eo:copied(key('eo:deferred', $symbol, $eo:doc)[1])"/>
          </return>
        </xsl:when>
        <xsl:when test="exists(eo:callable-firing($symbol))">
          <return>
            <xsl:sequence select="eo:callable-application(eo:callable-record($symbol), 'The application for ' || $symbol)"/>
          </return>
        </xsl:when>
        <xsl:when test="map:contains($eo:stubs, eo:lambda($symbol)) and empty(eo:op($symbol))">
          <return>
            <xsl:sequence select="eo:cast(eo:stubbed($symbol), 'Phi', 'byte[]')"/>
          </return>
        </xsl:when>
        <xsl:when test="exists(eo:recorded($symbol))">
          <return>
            <xsl:sequence select="eo:cast(eo:taking(eo:local(eo:params($symbol), 'Phi'), eo:field($symbol)), 'Phi', 'byte[]')"/>
          </return>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="eo:operated($symbol)"/>
        </xsl:otherwise>
      </xsl:choose>
    </slot>
  </xsl:function>
  <!--
  The end of one side of a joined symbol: the return of the symbol of that
  side, or a throw, when phino took that side for the terminator. A
  terminator that raised a copy of "throw" throws the message of that
  copy. One that raised none came to a bare ⊥, which has no message, so it
  throws a failure that names where the atom came to it, and every failure
  of the runtime, such as an unset void, extends that failure. A
  terminator whose side holds a loop phino cut is no ⊥ of the object at
  all, since phino reduces the part it cut to ⊥ only to mark where it
  stopped looking, while the object goes on through the loop, so its entry
  is a taint. So is one with a bare ⊥ on a side of a join that is an
  object, since phino asks every side for its data and comes to the same ⊥
  where the side is an object that has none, such as a tuple, which the
  atom must return instead of throwing. A side of a joined symbol the atom returns, as
  "eo:returning" finds it, that is data and not an object is wrapped into
  the carrier the tables of "eo:infer" give the body, the way a data root
  is, since bytes alone do not say what they are. When the join is an
  object and the protocol names the object that side came to, as
  "eo:answer" finds it, the side returns that object, since bytes would
  lose the kind the evaluation of the side built.
  -->
  <xsl:function name="eo:side" as="element()">
    <xsl:param name="joined" as="element()"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:variable name="symbol" select="eo:branch($joined, $side)"/>
    <xsl:choose>
      <xsl:when test="not($symbol = $joined/@terminator)">
        <return>
          <xsl:variable name="answer" select="if ($type = 'Phi') then eo:answer($symbol) else ()"/>
          <xsl:sequence select="if ($type = 'Phi' and eo:whole($symbol)) then eo:object($symbol) else if ($joined/@symbol = eo:returning() and eo:type($symbol) != 'Phi') then (if (exists($answer)) then eo:application(string($answer/@meta)) else eo:calling('new Data.ToPhi', eo:value($symbol, eo:carrier($symbol)))) else eo:value($symbol, $type)"/>
        </return>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:failure($joined, $side, $type = 'Phi')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:failure" as="element(throw)">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:param name="object" as="xs:boolean"/>
    <xsl:variable name="name" select="($record/@symbol, $record/@on)[1]"/>
    <xsl:variable name="raised" select="eo:raised($record)"/>
    <xsl:variable name="looped" select="($record/../morph[@at = concat('ξ.', $side, $eo:cactoos)]//looped)[1]"/>
    <xsl:choose>
      <xsl:when test="exists($looped)">
        <xsl:sequence select="eo:taint('loop', concat('The entry ', $number, ' came to ⊥ on the ', $side, ' side of ', $name, ', because phino cut a loop at ', $looped/@of, ' there'))"/>
      </xsl:when>
      <xsl:when test="empty($raised) and $object">
        <xsl:sequence select="eo:taint('flow', concat('The entry ', $number, ' came to ⊥ on the ', $side, ' side of the object ', $name, ', which may only mean that the object there has no data'))"/>
      </xsl:when>
      <xsl:when test="empty($raised)">
        <throw>
          <xsl:sequence select="eo:quoted('The object ' || $locator || ' came to ⊥ on the ' || $side || ' side of ' || $name)"/>
        </throw>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:throwing(eo:raising(string($raised), 'The symbol ' || $name || ' of the entry ' || $number || ' throws on its ' || $side || ' side, but '))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The throw of a message, which may hold any character, even a percent sign. -->
  <xsl:function name="eo:throwing" as="element(throw)">
    <xsl:param name="message" as="element()"/>
    <throw>
      <xsl:sequence select="eo:quoted('%s'), $message"/>
    </throw>
  </xsl:function>
  <!--
  The end of a leaf of the tree of ifs: the return of what the flow came
  to, or the throw of the message the flow stopped at.
  -->
  <xsl:function name="eo:ending" as="element()">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="thrown" select="eo:thrown($leaf)"/>
    <xsl:variable name="root" select="eo:root($leaf)"/>
    <xsl:variable name="object" select="eo:object-root($leaf)"/>
    <xsl:variable name="choice" select="eo:choice-root($leaf)"/>
    <xsl:variable name="bound" select="eo:bound-root($leaf)"/>
    <xsl:choose>
      <xsl:when test="exists($thrown)">
        <xsl:sequence select="eo:throwing($thrown)"/>
      </xsl:when>
      <xsl:otherwise>
        <return>
          <xsl:sequence select="if (exists($choice)) then eo:chosen($choice) else if (exists($object)) then eo:forked($object, concat('The root of the entry ', $number)) else if (exists($bound)) then eo:application(string($bound/@meta)) else if (empty($root)) then eo:constant-returned(eo:fixed($leaf)) else if (eo:constant($root)) then eo:constant-returned(eo:bytes($root)) else eo:returned($root)"/>
        </return>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The lazy choice an application of "if" makes. The condition is dataized
  when a reader first asks for the result, and only the side it takes is
  built then.
  -->
  <xsl:function name="eo:chosen" as="element(lazy)">
    <xsl:param name="record" as="element(applied)"/>
    <xsl:variable name="prefix" select="concat('The root of the entry ', $number)"/>
    <xsl:variable name="sides" select="for $side in ('v🌵left', 'v🌵right') return eo:bound($record/*[@attr = $side], $prefix)"/>
    <xsl:sequence select="eo:lazily(eo:picking(eo:cast(eo:computed(replace($record/@of, '\.if$', ''), $prefix), 'Phi', 'boolean'), $sides[1], $sides[2]))"/>
  </xsl:function>
  <!--
  The locals the lambda opens with: one for every record a reached symbol
  reads its field off, in the order phino minted them, holding the object
  of the call that answered it. The object is built only when a slot first
  reads a field of it, and only once.
  -->
  <xsl:function name="eo:kept" as="element(let)*">
    <xsl:param name="reached" as="xs:string*"/>
    <xsl:variable name="firings" as="element()*" select="$reached ! eo:recorded(.)"/>
    <xsl:for-each select="sort($firings/., (), function($f) { eo:serial(string($f/minted[1]/@symbol)) })">
      <let name="{eo:holder(.)}" type="Phi">
        <xsl:sequence select="eo:lazily(eo:filled(string(minted[1]/@symbol)))"/>
      </let>
    </xsl:for-each>
  </xsl:function>
  <xsl:function name="eo:gate" as="element()">
    <xsl:param name="guard" as="element(guarded)"/>
    <xsl:variable name="skip" select="eo:literal-of(if ($guard/@terminator = 'right') then 'FF-' else '00-', 'boolean')"/>
    <xsl:sequence select="fold-right(eo:route($guard), eo:value(eo:condition($guard), 'boolean'), function($step, $test) { eo:picking(eo:value($step/@on, 'boolean'), if ($step/@side = 'left') then $test else $skip, if ($step/@side = 'right') then $test else $skip) })"/>
  </xsl:function>
  <xsl:function name="eo:guard" as="element(fork)">
    <xsl:param name="guard" as="element(guarded)"/>
    <xsl:param name="body" as="element()"/>
    <xsl:variable name="failure" select="eo:failure($guard, $guard/@terminator, false())"/>
    <fork>
      <test>
        <xsl:sequence select="eo:gate($guard)"/>
      </test>
      <left>
        <xsl:sequence select="if ($guard/@terminator = 'left') then $failure else $body"/>
      </left>
      <right>
        <xsl:sequence select="if ($guard/@terminator = 'right') then $failure else $body"/>
      </right>
    </fork>
  </xsl:function>
  <!--
  What stands at one place of the tree of ifs: the fork there, with the
  blocks of its two sides inside, or the end of the flow there.
  -->
  <xsl:function name="eo:block" as="element()">
    <xsl:param name="place" as="xs:string*"/>
    <xsl:variable name="key" select="eo:place($place)"/>
    <xsl:sequence select="fold-right(eo:guards()[eo:place(eo:where(.)) = $key], eo:block($place, $key), eo:guard#2)"/>
  </xsl:function>
  <xsl:function name="eo:block" as="element()">
    <xsl:param name="place" as="xs:string*"/>
    <xsl:param name="key" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="map:contains($eo:nodes, $key)">
        <xsl:variable name="condition" select="$eo:nodes($key)"/>
        <fork>
          <test>
            <xsl:sequence select="eo:value($condition, 'boolean')"/>
          </test>
          <left>
            <xsl:sequence select="eo:block(($place, $condition || '+'))"/>
          </left>
          <right>
            <xsl:sequence select="eo:block(($place, $condition || '-'))"/>
          </right>
        </fork>
      </xsl:when>
      <xsl:when test="map:contains($eo:leaves, $key)">
        <xsl:sequence select="eo:ending($eo:leaves($key))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('flow', concat('The entry ', $number, ' has no flow that ends ', eo:at($key), ' and no fork there'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- A piece of Java that reads nothing. -->
  <xsl:function name="eo:raw" as="element(raw)">
    <xsl:param name="java" as="xs:string"/>
    <raw type="Phi">
      <xsl:value-of select="$java"/>
    </raw>
  </xsl:function>
  <!-- A Java string literal of a text. -->
  <xsl:function name="eo:quoted" as="element(raw)">
    <xsl:param name="text" as="xs:string"/>
    <xsl:sequence select="eo:raw('&quot;' || eo:literal($text) || '&quot;')"/>
  </xsl:function>
  <!-- A constant of a type, with the bytes it is made of. -->
  <xsl:function name="eo:const" as="element(const)">
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <const type="{$type}" bytes="{upper-case($bytes)}">
      <xsl:value-of select="$java"/>
    </const>
  </xsl:function>
  <!-- A local variable of the block, by its name. -->
  <xsl:function name="eo:local" as="element(local)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <local name="{$name}" type="{$type}"/>
  </xsl:function>
  <!-- The hole an operand of a stub fills. -->
  <xsl:function name="eo:hole" as="element(hole)">
    <xsl:param name="at" as="xs:integer"/>
    <xsl:param name="type" as="xs:string"/>
    <hole at="{$at}" type="{$type}"/>
  </xsl:function>
  <!-- An object a constructor builds of these arguments. -->
  <xsl:function name="eo:calling" as="element(call)">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="args" as="element()*"/>
    <call java="{$java}" type="Phi">
      <xsl:sequence select="$args"/>
    </call>
  </xsl:function>
  <!-- An object built only when someone asks it for anything. -->
  <xsl:function name="eo:lazily" as="element(lazy)">
    <xsl:param name="value" as="element()"/>
    <lazy type="Phi">
      <xsl:sequence select="$value"/>
    </lazy>
  </xsl:function>
  <!-- An attribute taken off an object. -->
  <xsl:function name="eo:taking" as="element(take)">
    <xsl:param name="object" as="element()"/>
    <xsl:param name="name" as="xs:string"/>
    <take name="{$name}" type="Phi">
      <xsl:sequence select="$object"/>
    </take>
  </xsl:function>
  <!-- The next level of the recursion the entry is, over what it takes. -->
  <xsl:function name="eo:next" as="element(next)">
    <xsl:param name="args" as="element()+"/>
    <next type="{$args[1]/@type}">
      <xsl:sequence select="$args"/>
    </next>
  </xsl:function>
  <!--
  One of two values, the one a condition takes. True on the left and false
  on the right is the condition itself, and false on the left and true on
  the right is the negation of it.
  -->
  <xsl:function name="eo:picking" as="element()">
    <xsl:param name="test" as="element()"/>
    <xsl:param name="left" as="element()"/>
    <xsl:param name="right" as="element()"/>
    <xsl:variable name="bits" select="($left, $right)[self::const][@type = 'boolean'] ! string(@bytes)"/>
    <xsl:choose>
      <xsl:when test="deep-equal($bits, ('FF-', '00-'))">
        <xsl:sequence select="$test"/>
      </xsl:when>
      <xsl:when test="deep-equal($bits, ('00-', 'FF-'))">
        <xsl:sequence select="eo:negated($test)"/>
      </xsl:when>
      <xsl:otherwise>
        <pick type="{$left/@type}">
          <xsl:sequence select="$test, $left, $right"/>
        </pick>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  An operation of the table over its operands. An operation that hands its
  one operand on is that operand, and one that a stub folded into, as
  "eo:fold" tells, is what it folded into, with every hole filled.
  -->
  <xsl:function name="eo:operating" as="element()">
    <xsl:param name="op" as="element()"/>
    <xsl:param name="operands" as="element()*"/>
    <xsl:choose>
      <xsl:when test="$op/*">
        <xsl:apply-templates select="$op/*" mode="eo:fitted">
          <xsl:with-param name="operands" select="$operands" tunnel="yes"/>
        </xsl:apply-templates>
      </xsl:when>
      <xsl:when test="normalize-space($op) = '⟨1⟩'">
        <xsl:sequence select="$operands[1]"/>
      </xsl:when>
      <xsl:otherwise>
        <op λ="{$op/@λ}" type="{$op/@type}">
          <xsl:sequence select="$operands"/>
        </op>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- An operation that gives its last operand when the others are out of its bounds. -->
  <xsl:function name="eo:guarding" as="element(guard)">
    <xsl:param name="op" as="element()"/>
    <xsl:param name="operands" as="element()*"/>
    <guard λ="{$op/@λ}" type="{$op/@type}">
      <xsl:sequence select="$operands"/>
    </guard>
  </xsl:function>
  <xsl:mode name="eo:fitted" on-no-match="shallow-copy"/>
  <xsl:template match="hole" mode="eo:fitted">
    <xsl:param name="operands" as="element()*" tunnel="yes"/>
    <xsl:sequence select="$operands[position() = current()/@at]"/>
  </xsl:template>
  <xsl:template match="cast" mode="eo:fitted">
    <xsl:variable name="value" as="element()">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:sequence select="eo:cast($value, @from, @to)"/>
  </xsl:template>
</xsl:stylesheet>
