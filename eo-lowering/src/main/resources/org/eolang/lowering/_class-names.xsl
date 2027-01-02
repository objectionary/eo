<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_class-names" version="3.0">
  <!--
  How EO names become Java names, when every object is a Java class of its own.
  A name is written in one class and called from another, so all sheets that
  write Java must take it from here.

  | In EO                       | In Java                                 |
  | "inc"                       | class "EOinc", field and method "_inc"  |
  | "fast-fibo"                 | "EOfast_fibo", "_fast_fibo"             |
  | "a_b", "a%b"                | "EOa$u00005Fb", "_a$u000025b"           |
  | "a🌵7-2", named by a parser | "aα7_2", both for a class and a field   |
  | "v🌵x", a void              | field and method "_x"                   |
  | "φ" and "ρ"                 | fields and methods "φ" and "ρ"          |

  Every name that a person wrote gets "EO" or "_" in front, so it can't meet a
  name that is ours, such as "arg0", "take" or "get".

  This sheet imports nothing, because "eo-lowering" has no sheets of
  "eo-parser" to import.
  -->
  <!--
  The longest name of a class, in bytes. Linux doesn't accept a file name over
  255 bytes, and "λ.class" takes 8 of them after the name of a hand-written part.
  The other 7 are spare. The bytes of every letter are counted, so "α" takes two.
  -->
  <xsl:variable name="eo:longest" as="xs:integer" select="240"/>
  <!-- A character that Java doesn't accept, as "$u" and six hex digits. -->
  <xsl:function name="eo:java-escape" as="xs:string">
    <xsl:param name="char" as="xs:string"/>
    <xsl:sequence select="concat('$u', string-join(for $weight in (1048576, 65536, 4096, 256, 16, 1) return substring('0123456789ABCDEF', string-to-codepoints($char) idiv $weight mod 16 + 1, 1), ''))"/>
  </xsl:function>
  <!-- A piece of a Java name: letters and digits stay, "-" becomes "_", and the rest is escaped. -->
  <xsl:function name="eo:java-word" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="string-join(for $code in string-to-codepoints($name), $char in codepoints-to-string($code) return if ($char = '-') then '_' else if (matches($char, '[\p{L}\d]')) then $char else eo:java-escape($char), '')"/>
  </xsl:function>
  <!-- Whether a parser made this name, as in "a🌵7-2". A void is not one of them, since a person named it. -->
  <xsl:function name="eo:made-up" as="xs:boolean">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="matches($name, '^[^v]🌵')"/>
  </xsl:function>
  <!-- The name that a person wrote: "x" for the void "v🌵x". -->
  <xsl:function name="eo:written" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace($name, '^v🌵', '')"/>
  </xsl:function>
  <!-- The name of a field and of the method that fills it. -->
  <xsl:function name="eo:java-field" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="if ($name = ('φ', 'ρ')) then $name else if (eo:made-up($name)) then concat(substring($name, 1, 1), 'α', eo:java-word(substring($name, 3))) else concat('_', eo:java-word(eo:written($name)))"/>
  </xsl:function>
  <!-- The name of a class, without the classes around it. -->
  <xsl:function name="eo:java-class" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="if (eo:made-up($name)) then eo:java-field($name) else concat('EO', eo:java-word($name))"/>
  </xsl:function>
  <!-- How many bytes these characters take in the name of a file, which is in UTF-8. -->
  <xsl:function name="eo:bytes" as="xs:integer">
    <xsl:param name="codes" as="xs:integer*"/>
    <xsl:sequence select="sum(for $code in $codes return if ($code lt 128) then 1 else if ($code lt 2048) then 2 else if ($code lt 65536) then 3 else 4)"/>
  </xsl:function>
  <!--
  The name of a class that fits into the name of a file. What is cut off is
  replaced by two hashes of the complete name, so two long names with the same
  beginning stay different, and every sheet cuts a name in the same way. There
  are two of them, because one is the same for too many names (#7633).

  The beginning that stays is the longest one that leaves room for the hashes.
  It consists of whole characters, so a few bytes may stay unused.
  -->
  <xsl:function name="eo:java-file" as="xs:string">
    <xsl:param name="class" as="xs:string"/>
    <xsl:variable name="codes" select="string-to-codepoints($class)"/>
    <xsl:variable name="tail" select="concat('_', eo:hash($codes, 131, 1000000007), '_', eo:hash($codes, 137, 998244353))"/>
    <xsl:variable name="room" select="$eo:longest - string-length($tail)"/>
    <xsl:sequence select="if (eo:bytes($codes) le $eo:longest) then $class else concat(substring($class, 1, max((1 to $room)[eo:bytes(subsequence($codes, 1, .)) le $room])), $tail)"/>
  </xsl:function>
  <!-- A polynomial hash, which depends on the order of the codes. -->
  <xsl:function name="eo:hash" as="xs:integer">
    <xsl:param name="codes" as="xs:integer*"/>
    <xsl:param name="base" as="xs:integer"/>
    <xsl:param name="modulo" as="xs:integer"/>
    <xsl:iterate select="$codes">
      <xsl:param name="sum" as="xs:integer" select="0"/>
      <xsl:on-completion select="$sum"/>
      <xsl:next-iteration>
        <xsl:with-param name="sum" select="($sum * $base + .) mod $modulo"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>
  <!-- A Java string constant with this text. -->
  <xsl:function name="eo:java-string" as="xs:string">
    <xsl:param name="text" as="xs:string"/>
    <xsl:sequence select="concat('&quot;', replace($text, '([\\&quot;])', '\\$1'), '&quot;')"/>
  </xsl:function>
</xsl:stylesheet>
