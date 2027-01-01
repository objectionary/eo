<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_octets" version="3.0">
  <!--
  What is inside of data. Data comes as hex digits, and here it is a sequence
  of numbers: bytes, or codes of characters. It is never a string of XSLT,
  because XML has no place for some characters, like the one with the code 0.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The number that every two hex digits stand for. A map, because there may be a million of bytes. -->
  <xsl:variable name="eo:octets" as="map(xs:string, xs:integer)" select="map:merge(for $code in 0 to 255 return map:entry(string-join(for $digit in ($code idiv 16, $code mod 16) return substring('0123456789ABCDEF', $digit + 1, 1), ''), $code))"/>
  <!-- The bytes of "01-FF-20". -->
  <xsl:function name="eo:octets" as="xs:integer*">
    <xsl:param name="data" as="xs:string"/>
    <xsl:sequence select="for $octet in tokenize(upper-case($data), '-')[. != ''] return $eo:octets($octet)"/>
  </xsl:function>
  <!--
  The characters of a text in UTF-8, one for each byte that starts a
  character: 0xxxxxxx stands alone, 110xxxxx has one byte after it, 1110xxxx
  two, and 11110xxx three, and each of them is 10xxxxxx.

  Nothing is checked here. If the bytes are broken, the result makes no sense.
  -->
  <xsl:function name="eo:characters" as="xs:integer*">
    <xsl:param name="octets" as="xs:integer*"/>
    <xsl:for-each select="$octets">
      <xsl:variable name="place" select="position()"/>
      <xsl:variable name="more" select="if (. ge 240) then 3 else if (. ge 224) then 2 else 1"/>
      <xsl:if test=". lt 128">
        <xsl:sequence select="."/>
      </xsl:if>
      <xsl:if test=". ge 192">
        <xsl:sequence select="fold-left(subsequence($octets, $place + 1, $more), . mod (32, 16, 8)[$more], function($sum, $octet) { $sum * 64 + $octet mod 64 })"/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
  <!-- The bytes of these characters in UTF-8. -->
  <xsl:function name="eo:encoded" as="xs:integer*">
    <xsl:param name="characters" as="xs:integer*"/>
    <xsl:sequence select="for $code in $characters return if ($code lt 128) then $code else if ($code lt 2048) then (192 + $code idiv 64, 128 + $code mod 64) else (if ($code lt 65536) then 224 + $code idiv 4096 else (240 + $code idiv 262144, 128 + $code idiv 4096 mod 64), 128 + $code idiv 64 mod 64, 128 + $code mod 64)"/>
  </xsl:function>
  <!--
  Whether these bytes are a text in UTF-8. Broken ones come out different
  after the way to characters and back. Two things do not: a half of a pair,
  and a code after the last one that exists.
  -->
  <xsl:function name="eo:readable" as="xs:boolean">
    <xsl:param name="octets" as="xs:integer*"/>
    <xsl:variable name="characters" select="eo:characters($octets)"/>
    <xsl:sequence select="deep-equal(eo:encoded($characters), $octets) and not($characters[(. ge 55296 and . le 57343) or . gt 1114111])"/>
  </xsl:function>
</xsl:stylesheet>
