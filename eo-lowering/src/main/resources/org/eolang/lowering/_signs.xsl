<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_signs" version="3.0">
  <!--
  Here we spell a difference as "x - y", a comparison as "x &lt; y", and a
  negation as "-x". EO has none of them as an atom: "neg.eo" is a product
  with minus one, "minus.eo" is a sum with such a product, and "lt.eo" asks
  whether zero is greater than a difference. In IEEE 754 they come to the
  same, and only the bits of a NaN may differ: Java flips the sign of a NaN
  it negates, while a product keeps it, and a difference of two NaN may
  come out as either of them. A number an atom returns never shows it, since
  "Data.ToPhi" makes the same "nan" of any NaN, but raw bytes may.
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
  <!-- Whether a value is another one times minus one. -->
  <xsl:function name="eo:opposite" as="xs:boolean">
    <xsl:param name="value" as="element()"/>
    <xsl:sequence select="exists($value/self::op[@λ = 'L_number_neg' or @λ = 'L_number_times' and *[2][self::const][@bytes = 'BF-F0-00-00-00-00-00-00']])"/>
  </xsl:function>
</xsl:stylesheet>
