<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_differences" version="3.0">
  <!--
  Here we spell a difference as "x - y", and a comparison as "x &lt; y". EO
  has neither as an atom: "minus.eo" is a sum with the second number times
  minus one, and "lt.eo" asks whether zero is greater than a difference.
  In IEEE 754 both come to the same. A difference has other bits only when
  both of its numbers are a NaN and their payloads differ, which is what
  Java leaves open for a sum too. A product with minus one that is in no
  sum stays a product, since the negation of Java flips the sign of a NaN,
  while the product keeps it.
  -->
  <xsl:mode name="eo:differing" on-no-match="shallow-copy"/>
  <!-- The tree with every such sum and every such comparison made shorter. -->
  <xsl:function name="eo:differing" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:apply-templates select="$tree" mode="eo:differing"/>
  </xsl:function>
  <xsl:template match="op[@λ = 'L_number_plus'][eo:opposite(*[2])]" mode="eo:differing">
    <minus type="double">
      <xsl:apply-templates select="*[1], *[2]/*[1]" mode="#current"/>
    </minus>
  </xsl:template>
  <xsl:template match="op[@λ = 'L_number_gt'][*[1][self::const][@bytes = '00-00-00-00-00-00-00-00']]" mode="eo:differing">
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
  <!-- Whether a value is another one times minus one. -->
  <xsl:function name="eo:opposite" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value/self::op[@λ = 'L_number_neg' or @λ = 'L_number_times' and *[2][self::const][@bytes = 'BF-F0-00-00-00-00-00-00']])"/>
  </xsl:function>
</xsl:stylesheet>
