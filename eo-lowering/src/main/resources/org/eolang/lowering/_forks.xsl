<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_forks" version="3.0">
  <!--
  Here we write the Java of a fork of an atom, such as the one "if" of a
  bool makes: the side its condition takes, when the condition is a
  constant, or an if that builds one side or the other.
  -->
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
  and not where the fork is built. A void the flow reaches is read
  through the method of the atom that computes it, so the method stays
  the only reader to dataize it, and a void no flow reaches carries no
  method, and the atom dataizes it off its "ρ" right in the condition.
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
    <xsl:variable name="test" as="xs:string" select="if (map:contains($eo:voids, $on) and not($on = eo:reached())) then eo:cast(concat('new Dataized(', eo:object($on), ').take()'), 'byte[]', 'boolean') else eo:value($on, 'boolean')"/>
    <xsl:sequence select="if (count($java) = 1) then $java else concat('new PhLazy(() -&gt; ', $test, ' ? ', $java[1], ' : ', $java[2], ')')"/>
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
</xsl:stylesheet>
