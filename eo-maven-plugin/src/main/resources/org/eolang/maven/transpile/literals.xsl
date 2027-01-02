<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:math="http://www.w3.org/2005/xpath-functions/math" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo math xs" id="literals" version="3.0">
  <!--
  Turns data into Java: an object made of nothing but bytes becomes a "ready"
  with the Java that makes the same object. So "5", which is "Φ.number" of
  "Φ.bytes" of "40-14-00-00-00-00-00-00", becomes "Literal.number(5.0)", and a
  text becomes "Literal.text("hello")".

  NaN and both infinities have no constant in Java, a number may also have more
  or less than eight bytes, and a text may be broken. All of them are given as
  bytes to "number" or "string". Bytes stay here in an element of their own,
  "bytes", because the next sheet decides how to write them.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/maven/transpile/_octets.xsl"/>
  <xsl:import href="/org/eolang/maven/transpile/_java-text.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The only argument of an object, if it is given by position or by the name that "dealpha" puts there. -->
  <xsl:function name="eo:sole" as="element(o)?">
    <xsl:param name="object" as="element(o)?"/>
    <xsl:sequence select="$object[count(o) = 1]/o[@as = (concat($eo:alpha, '0'), $eo:phi)]"/>
  </xsl:function>
  <!-- Whether it is "Φ.bytes" with data inside. -->
  <xsl:function name="eo:raw" as="xs:boolean">
    <xsl:param name="object" as="element(o)?"/>
    <xsl:sequence select="$object/@base = 'Φ.bytes' and exists(eo:sole($object)[eo:abstract(.) and eo:has-data(.)])"/>
  </xsl:function>
  <!--
  The Java constant for eight bytes of a number, or nothing if there is none.
  The bytes are a sign, eleven bits of an exponent, where 2047 is for NaN and
  infinity, and a fraction of 52 bits. XSLT writes a whole number without ".0",
  and some powers of two without their last digit: 2^64 is "1.844674407370955E19"
  there, which is another number, so all 17 digits are asked for such a one.
  -->
  <xsl:function name="eo:java-double" as="xs:string?">
    <xsl:param name="octets" as="xs:integer*"/>
    <xsl:variable name="bits" select="fold-left($octets, 0, function($sum, $octet) { $sum * 256 + $octet })"/>
    <xsl:variable name="exponent" select="$bits idiv 4503599627370496 mod 2048"/>
    <xsl:variable name="fraction" select="$bits mod 4503599627370496 + (if ($exponent = 0) then 0 else 4503599627370496)"/>
    <xsl:variable name="value" select="xs:double($fraction) * math:pow(2, max(($exponent, 1)) - 1075)"/>
    <xsl:variable name="exact" select="if (number(string($value)) eq $value) then string($value) else upper-case(format-number($value, '0.0###############e0'))"/>
    <xsl:if test="count($octets) = 8 and $exponent ne 2047">
      <xsl:sequence select="concat(if ($octets[1] ge 128) then '-' else '', replace($exact, '^\d+$', '$0.0'))"/>
    </xsl:if>
  </xsl:function>
  <xsl:template match="o[ancestor::class and eo:raw(.)]">
    <ready>
      <xsl:copy-of select="@as"/>
      <bytes>
        <xsl:value-of select="eo:read-data(eo:sole(.))"/>
      </bytes>
    </ready>
  </xsl:template>
  <xsl:template match="o[ancestor::class and @base = ('Φ.number', 'Φ.string') and eo:raw(eo:sole(.))]">
    <xsl:variable name="data" select="eo:read-data(eo:sole(o))"/>
    <xsl:variable name="octets" select="eo:octets($data)"/>
    <xsl:variable name="java" select="if (@base = 'Φ.string') then concat('Literal.text(', eo:java-text(eo:characters($octets)), ')')[eo:readable($octets)] else eo:java-double($octets) ! concat('Literal.number(', ., ')')"/>
    <ready>
      <xsl:copy-of select="@as"/>
      <xsl:choose>
        <xsl:when test="exists($java)">
          <xsl:value-of select="$java"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:value-of select="concat('Phi.Φ.take(&quot;', substring-after(@base, '.'), '&quot;).with(0, ')"/>
          <bytes>
            <xsl:value-of select="$data"/>
          </bytes>
          <xsl:text>)</xsl:text>
        </xsl:otherwise>
      </xsl:choose>
    </ready>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
