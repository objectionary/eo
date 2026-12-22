<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_lending" version="3.0">
  <!--
  Here an atom of "number" lends a double it computes to the atom of its
  recursive child. The child needs that double as its capture, and has the
  very same input to compute it from, so without the loan both atoms hold
  the same arithmetic. The atom of the parent holds it in a static method
  over the double of its input, and the atom of the child calls it.
  -->
  <!--
  The static methods the atom of a parent holds, one "lent" element for
  each, with the name of its slot, its Java inside, whether the atom itself
  calls it from its main method, and, when a child may
  call it, the class of the atom, the path of the input and the signature
  of what it computes. There is one for every capture the atom hands to a
  child, unless the capture is so small that a call saves nothing, and one
  for the core of that capture, as "eo:core" finds it.
  -->
  <xsl:function name="eo:lent" as="element(lent)*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="void" as="xs:string"/>
    <xsl:variable name="captures" select="distinct-values($tree//helper/supplier/read[@type = 'double']/@of ! string(.))[eo:weight($tree, .) gt $eo:large][exists(eo:signature(., ''))]"/>
    <xsl:variable name="cores" select="distinct-values($captures ! eo:core($tree, .))"/>
    <xsl:variable name="lent" as="element(lent)*">
      <xsl:for-each select="distinct-values(($cores, $captures))">
        <xsl:variable name="placed" select="eo:placed(eo:borrowing(eo:yielding($tree, .), $cores[. != current()], $void), ())"/>
        <xsl:if test="empty($placed/tree/slot) and empty($placed//(self | take | call | cast | lazy | helper | next | throw))">
          <lent name="{.}" core="{. = $cores}">
            <xsl:if test=". = $captures">
              <xsl:attribute name="class" select="eo:class()"/>
              <xsl:attribute name="input" select="$eo:voids($void)[1]"/>
              <xsl:attribute name="signature" select="eo:signature(., '')"/>
            </xsl:if>
            <xsl:value-of select="eo:kernel((if (. = $captures) then 'static' else 'private static') || ' double ' || ., 'final double ' || $void, $placed/tree/main/*)"/>
          </lent>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="if (every $name in ($cores, $captures) satisfies $name = $lent/@name) then $lent else ()"/>
  </xsl:function>
  <!--
  The slot that holds nearly all the arithmetic of a capture, and that the
  atom also reads for something else, or the capture itself, when there is
  no such slot. The atom calls the method of the core and works the
  capture out of it, so a run computes the core only once.
  -->
  <xsl:function name="eo:core" as="xs:string">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="capture" as="xs:string"/>
    <xsl:variable name="inside" select="eo:touching($tree, $capture, ())"/>
    <xsl:variable name="outer" select="$inside[. != $capture][exists(key('eo:reading', ., $tree)/(ancestor::main | ancestor::slot[not(@name = $inside)]))][eo:weight($tree, .) gt $eo:large][eo:weight($tree, $capture) - eo:weight($tree, .) le $eo:large]"/>
    <xsl:sequence select="(sort($outer, (), function($name) { eo:weight($tree, $name) }), $capture)[1]"/>
  </xsl:function>
  <!-- How many nodes a slot has inside, together with every slot it reads. -->
  <xsl:function name="eo:weight" as="xs:integer">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="count(key('eo:slots', eo:touching($tree, $name, ()), $tree)//*)"/>
  </xsl:function>
  <!-- The tree whose main gives nothing but the double of one slot. -->
  <xsl:function name="eo:yielding" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="main" as="element(main)">
      <main type="double">
        <return>
          <read of="{$name}" type="double" params=""/>
        </return>
      </main>
    </xsl:variable>
    <xsl:sequence select="eo:alive(eo:planting(($main, $tree/tree/slot)))"/>
  </xsl:function>
  <!-- The tree where each of these slots is a call of the static method of its name. -->
  <xsl:function name="eo:borrowing" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="names" as="xs:string*"/>
    <xsl:param name="void" as="xs:string"/>
    <xsl:sequence select="eo:alive(eo:planting(($tree/tree/main, $tree/tree/slot ! (if (@name = $names) then eo:borrowed(@name, @name, eo:void-of($void)) else .))))"/>
  </xsl:function>
  <!-- The slot that takes its double from a static method, which may be of another atom. -->
  <xsl:function name="eo:borrowed" as="element(slot)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="method" as="xs:string"/>
    <xsl:param name="input" as="element()"/>
    <slot name="{$name}" type="double" params="">
      <return>
        <borrow method="{$method}" type="double">
          <xsl:sequence select="$input"/>
        </borrow>
      </return>
    </slot>
  </xsl:function>
  <!--
  The tree of a recursion that takes its capture from the atom of the
  parent, when that atom lends a double of the same signature, or the same
  tree. The input is the one the capture is computed from right now, and
  it is dataized no sooner than it was.
  -->
  <xsl:function name="eo:indebted" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="capture" as="xs:string"/>
    <xsl:param name="signature" as="xs:string"/>
    <xsl:variable name="lent" select="$eo:loans[@signature = $signature][1]"/>
    <xsl:variable name="input" select="eo:touching($tree, $capture, ())[map:contains($eo:voids, .)][$eo:voids(.)[1] = 'ρ.' || $lent/@input][1]"/>
    <xsl:sequence select="if (exists($input) and key('eo:slots', $capture, $tree)/@type = 'double') then eo:alive(eo:planting(($tree/tree/main, $tree/tree/slot[not(@name = $capture)], eo:borrowed($capture, $lent/@class || '.' || $lent/@name, eo:cast(eo:call($input), eo:type($input), 'double'))))) else $tree"/>
  </xsl:function>
</xsl:stylesheet>
