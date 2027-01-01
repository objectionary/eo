<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_java-text" version="3.0">
  <!--
  How a text becomes a string in Java. The text is a sequence of codes, one for
  each character, as "_octets.xsl" gives it.

  A class file has 65535 bytes for one constant, and a longer text is made of
  pieces when the program runs, as "data.xsl" does for bytes (#9344).
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- How many characters go into one piece. Each of them takes six bytes at most, so a piece always fits. -->
  <xsl:variable name="eo:piece" as="xs:integer" select="1024"/>
  <!-- The characters as Java counts them: one that doesn't fit into 16 bits, like the cactus, is two. -->
  <xsl:function name="eo:halves" as="xs:integer*">
    <xsl:param name="characters" as="xs:integer*"/>
    <xsl:sequence select="for $code in $characters return if ($code lt 65536) then $code else (55296 + ($code - 65536) idiv 1024, 56320 + ($code - 65536) mod 1024)"/>
  </xsl:function>
  <!-- One character between the quotes. Only the printable ones from ASCII stay as they are. -->
  <xsl:function name="eo:java-char" as="xs:string">
    <xsl:param name="code" as="xs:integer"/>
    <xsl:choose>
      <xsl:when test="$code = (34, 92)">
        <xsl:sequence select="concat('\', codepoints-to-string($code))"/>
      </xsl:when>
      <xsl:when test="$code = (9, 10, 13)">
        <xsl:sequence select="('\t', '\n', '\r')[index-of((9, 10, 13), $code)]"/>
      </xsl:when>
      <xsl:when test="$code ge 32 and $code le 126">
        <xsl:sequence select="codepoints-to-string($code)"/>
      </xsl:when>
      <xsl:when test="$code lt 256">
        <xsl:sequence select="concat('\', $code idiv 64, $code idiv 8 mod 8, $code mod 8)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="string-join(for $half in eo:halves($code) return ('\u', for $weight in (4096, 256, 16, 1) return substring('0123456789ABCDEF', $half idiv $weight mod 16 + 1, 1)), '')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:java-constant" as="xs:string">
    <xsl:param name="characters" as="xs:integer*"/>
    <xsl:sequence select="concat('&quot;', string-join(for $code in $characters return eo:java-char($code), ''), '&quot;')"/>
  </xsl:function>
  <!-- The same text in pieces. A piece has whole characters, so no escape and no pair is split between two of them. -->
  <xsl:function name="eo:java-pieces" as="xs:string">
    <xsl:param name="characters" as="xs:integer*"/>
    <xsl:sequence select="concat('String.join(&quot;&quot;, ', string-join(for $piece in 0 to (count($characters) - 1) idiv $eo:piece return eo:java-constant(subsequence($characters, $piece * $eo:piece + 1, $eo:piece)), ', '), ')')"/>
  </xsl:function>
  <!--
  A text of any length. In a class file the character 0 takes two bytes, and
  one that is two in Java takes six. The compiler doesn't accept 65535 bytes,
  the last size that the format of a class file allows.
  -->
  <xsl:function name="eo:java-text" as="xs:string">
    <xsl:param name="characters" as="xs:integer*"/>
    <xsl:variable name="size" select="sum(for $half in eo:halves($characters) return if ($half = 0) then 2 else if ($half lt 128) then 1 else if ($half lt 2048) then 2 else 3)"/>
    <xsl:sequence select="if ($size lt 65535) then eo:java-constant($characters) else eo:java-pieces($characters)"/>
  </xsl:function>
</xsl:stylesheet>
