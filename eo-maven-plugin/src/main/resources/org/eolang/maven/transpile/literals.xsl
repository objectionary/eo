<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:math="http://www.w3.org/2005/xpath-functions/math" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo math xs" id="literals" version="3.0">
  <!--
  Turns data into Java: an object made of nothing but bytes becomes a "literal"
  with the Java that makes the same object. So "5", which is "Φ.number" of
  "Φ.bytes" of "40-14-00-00-00-00-00-00", becomes "Literal.number(5.0)".

  NaN and both infinities have no constant in Java, and a number may also have
  more or less than eight bytes. All of them are given as bytes to "number".
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The only argument of an object, if it is given by position or by the name that "dealpha" puts there. -->
  <xsl:function name="eo:sole" as="element(o)?">
    <xsl:param name="object" as="element(o)?"/>
    <xsl:sequence select="$object[count(o) = 1]/o[@as = (concat($eo:alpha, '0'), $eo:phi)]"/>
  </xsl:function>
  <!-- The bytes of the "Φ.bytes" that holds data, each as two hex digits, or nothing if it holds something else. -->
  <xsl:function name="eo:octets" as="xs:string*">
    <xsl:param name="bytes" as="element(o)"/>
    <xsl:sequence select="tokenize(eo:read-data(eo:sole($bytes)), '-')[. != '']"/>
  </xsl:function>
  <!-- Whether it is "Φ.bytes" with data inside. -->
  <xsl:function name="eo:raw" as="xs:boolean">
    <xsl:param name="object" as="element(o)?"/>
    <xsl:sequence select="$object/@base = 'Φ.bytes' and exists(eo:sole($object)[eo:abstract(.) and eo:has-data(.)])"/>
  </xsl:function>
  <!-- The Java that makes an object of these bytes. -->
  <xsl:function name="eo:java-bytes" as="xs:string">
    <xsl:param name="octets" as="xs:string*"/>
    <xsl:sequence select="concat('Literal.bytes(', string-join(for $octet in $octets return concat('(byte) 0x', $octet), ', '), ')')"/>
  </xsl:function>
  <!-- The integer that hex digits stand for. -->
  <xsl:function name="eo:integer" as="xs:integer">
    <xsl:param name="hex" as="xs:string"/>
    <xsl:iterate select="string-to-codepoints(upper-case($hex))">
      <xsl:param name="sum" as="xs:integer" select="0"/>
      <xsl:on-completion select="$sum"/>
      <xsl:next-iteration>
        <xsl:with-param name="sum" select="$sum * 16 + string-length(substring-before('0123456789ABCDEF', codepoints-to-string(.)))"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>
  <!--
  The Java constant for eight bytes of a number, or nothing if there is none.
  The bytes are a sign, eleven bits of an exponent, where 2047 is for NaN and
  infinity, and a fraction of 52 bits. XSLT writes a whole number without ".0".
  -->
  <xsl:function name="eo:java-double" as="xs:string?">
    <xsl:param name="hex" as="xs:string"/>
    <xsl:variable name="head" select="eo:integer(substring($hex, 1, 3))"/>
    <xsl:variable name="exponent" select="$head mod 2048"/>
    <xsl:variable name="fraction" select="eo:integer(substring($hex, 4)) + (if ($exponent = 0) then 0 else 4503599627370496)"/>
    <xsl:variable name="value" select="xs:double($fraction) * math:pow(2, max(($exponent, 1)) - 1075)"/>
    <xsl:if test="$exponent ne 2047">
      <xsl:sequence select="concat(if ($head ge 2048) then '-' else '', replace(string($value), '^\d+$', '$0.0'))"/>
    </xsl:if>
  </xsl:function>
  <xsl:template match="o[eo:raw(.)]">
    <literal>
      <xsl:copy-of select="@* except @base"/>
      <xsl:value-of select="eo:java-bytes(eo:octets(.))"/>
    </literal>
  </xsl:template>
  <xsl:template match="o[@base = 'Φ.number' and eo:raw(eo:sole(.))]">
    <xsl:variable name="octets" select="eo:octets(o)"/>
    <xsl:variable name="double" select="if (count($octets) = 8) then eo:java-double(string-join($octets, '')) else ()"/>
    <literal>
      <xsl:copy-of select="@* except @base"/>
      <xsl:value-of select="if (exists($double)) then concat('Literal.number(', $double, ')') else concat('Phi.Φ.take(&quot;number&quot;).with(0, ', eo:java-bytes($octets), ')')"/>
    </literal>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
