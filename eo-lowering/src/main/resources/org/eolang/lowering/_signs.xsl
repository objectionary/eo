<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_signs" version="3.0">
  <!--
  Here we spell a difference as "x - y", a comparison as "x &lt; y", and a
  negation as "-x". EO has none of them as an atom: "neg.eo" is a product
  with minus one, "minus.eo" is a sum with such a product, and "lt.eo" asks
  whether zero is greater than a difference. In IEEE 754 they come to the
  same, and only the bits of a NaN may differ: Java flips the sign of a NaN
  it negates, while a product keeps it, and a difference of two NaN may
  come out as either of them. A number an atom returns never shows it, since
  "Data.ToPhi" makes the same "nan" of any NaN, but raw bytes may.
  Here we also spell what "eq.eo" does to two doubles as "x == y", and work
  out a comparison of two constants, which the body of "eq.eo" is left with
  when one side of it is a constant.
  This is done after every value has its place, so it changes no more than
  the spelling: a value gets a name or a method by the size it had before.
  -->
  <xsl:mode name="eo:signed" on-no-match="shallow-copy"/>
  <!-- The tree with every such sum, comparison and product made shorter. -->
  <xsl:function name="eo:signed" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:apply-templates select="$tree" mode="eo:signed"/>
  </xsl:function>
  <xsl:template match="op[@λ = 'L_number_plus'][eo:opposite(*[2])]" mode="eo:signed">
    <minus type="double">
      <xsl:apply-templates select="*[1], *[2]/*[1]" mode="#current"/>
    </minus>
  </xsl:template>
  <xsl:template match="op[@λ = 'L_number_gt'][*[1][self::const][@bytes = '00-00-00-00-00-00-00-00']]" mode="eo:signed">
    <xsl:variable name="right" as="element()">
      <xsl:apply-templates select="*[2]" mode="#current"/>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="$right/self::minus">
        <less type="boolean">
          <xsl:sequence select="$right/*"/>
        </less>
      </xsl:when>
      <xsl:otherwise>
        <op λ="{@λ}" type="{@type}">
          <xsl:sequence select="*[1], $right"/>
        </op>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="op[eo:opposite(.)]" mode="eo:signed">
    <negative type="double">
      <xsl:apply-templates select="*[1]" mode="#current"/>
    </negative>
  </xsl:template>
  <xsl:template match="pick[bits]" mode="eo:signed">
    <xsl:variable name="equality" select="eo:equality(.)"/>
    <xsl:choose>
      <xsl:when test="exists($equality)">
        <op λ="{$equality/@λ}" type="{$equality/@type}">
          <xsl:apply-templates select="$equality/*" mode="#current"/>
        </op>
      </xsl:when>
      <xsl:otherwise>
        <xsl:next-match/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="bits[count(const) = 2]" mode="eo:signed">
    <xsl:sequence select="eo:literal-of(if (const[1]/@bytes = const[2]/@bytes) then 'FF-' else '00-', 'boolean')"/>
  </xsl:template>
  <!--
  An "and" with true, or an "or" with false, is its other operand. An "and"
  or an "or" that starts with any other constant is that constant. One that
  ends with such a constant stays, since its first operand may fail.
  -->
  <xsl:template match="op[@λ = $eo:choices]" mode="eo:signed">
    <xsl:variable name="sides" as="element()*">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:variable name="idle" select="$sides[self::const][@bytes = (if (current()/@λ = 'L_bool_or') then '00-' else 'FF-')][1]"/>
    <xsl:choose>
      <xsl:when test="exists($idle)">
        <xsl:sequence select="$sides[not(. is $idle)]"/>
      </xsl:when>
      <xsl:when test="$sides[1]/self::const">
        <xsl:sequence select="$sides[1]"/>
      </xsl:when>
      <xsl:otherwise>
        <op λ="{@λ}" type="{@type}">
          <xsl:sequence select="$sides"/>
        </op>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <!--
  The equality of two doubles a choice computes, or nothing when it
  computes anything else. The table of operations has two lines for such a
  λ: the body of its formation, for operands of any bytes, and the operator
  of Java, for operands "eo:proven" tells are doubles. An input is no such
  operand, but the atom may turn it into a double later, as "eo:unboxed"
  does. So here we put the two doubles the choice compares first into that
  body again, and when this gives the very same choice, the choice is that
  operation, and the line for doubles spells it.
  -->
  <xsl:function name="eo:equality" as="element(op)?">
    <xsl:param name="choice" as="element(pick)"/>
    <xsl:variable name="sides" select="$choice/*[1]/self::bits/* ! eo:cast(., @type, 'double')"/>
    <xsl:for-each select="$eo:operations[count($sides) = 2][@proven = 'double']">
      <xsl:variable name="body" as="element()?">
        <xsl:apply-templates select="$eo:operations[@λ = current()/@λ][*][1] ! eo:operating(., for $i in (1, 2) return eo:cast($sides[$i], 'double', tokenize(@args, ' ')[$i]))" mode="eo:renamed">
          <xsl:with-param name="doubles" select="()" tunnel="yes"/>
          <xsl:with-param name="aliases" select="map {}" tunnel="yes"/>
        </xsl:apply-templates>
      </xsl:variable>
      <xsl:if test="deep-equal($body, $choice)">
        <op λ="{@λ}" type="{@type}">
          <xsl:sequence select="$sides"/>
        </op>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
  <!-- Whether a value is another one times minus one. -->
  <xsl:function name="eo:opposite" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value/self::op[@λ = 'L_number_neg' or @λ = 'L_number_times' and *[2][self::const][@bytes = 'BF-F0-00-00-00-00-00-00']])"/>
  </xsl:function>
</xsl:stylesheet>
