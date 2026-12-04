<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" id="siting" version="3.0" exclude-result-prefixes="eo xs">
  <!--
  Here every "if" of one XMIR file says where it stands. The "if" of
  "bool" is its void "fork", and when phino can't work out the condition,
  the fork is a formation with the λ "L_fork", which phino fires. All such
  forks look the same to phino, so it can't see that a loop on an unknown
  condition runs one "if" inside itself, and it unrolls the loop until it
  runs out of time.
  So every application of "if" with the two sides "v🌵left" and
  "v🌵right" gets one more argument, "site🌵", with eight bytes that name
  the place of this "if": the 64-bit FNV-1a hash of its locator. One "if"
  always gets the same bytes, and two of them almost never do. The "site" key of
  the entry "L_fork" in "atoms.yaml" tells phino to read these bytes.
  Every formation that may stand in "v🌵fork", which is the formation with
  the two voids "v🌵left" and "v🌵right" that "true" and "false" give to
  "bool", gets the void "site🌵" too, since an application of "site🌵" to a
  formation without that void would give ⊥.
  The name ends with 🌵, so no program can spell it.
  Only an "if" that lands on "bool" may get the argument, since an object
  of a user may have an "if" with no such void. This is why nothing
  happens here when "sited" is not "true": the pruning sets it to
  "false" when some object other than "bool" has an attribute "if".
  Every other node is copied as it is.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:param name="sited" as="xs:string" select="'true'"/>
  <!-- The 64-bit FNV-1a hash of a text, taken over its code points, as sixteen hex digits. -->
  <xsl:function name="eo:site" as="xs:string">
    <xsl:param name="text" as="xs:string"/>
    <xsl:variable name="hash" as="xs:integer" select="fold-left(string-to-codepoints($text), 14695981039346656037, function($h as xs:integer, $c as xs:integer) as xs:integer { ((eo:xor($h, $c)) * 1099511628211) mod 18446744073709551616 })"/>
    <xsl:sequence select="string-join(for $i in reverse(0 to 7) return eo:hex(($hash idiv eo:power($i)) mod 256), '-')"/>
  </xsl:function>
  <!-- The exclusive or of two non-negative integers, bit by bit. -->
  <xsl:function name="eo:xor" as="xs:integer">
    <xsl:param name="a" as="xs:integer"/>
    <xsl:param name="b" as="xs:integer"/>
    <xsl:sequence select="if ($a = 0) then $b else if ($b = 0) then $a else (($a mod 2 + $b mod 2) mod 2) + 2 * eo:xor($a idiv 2, $b idiv 2)"/>
  </xsl:function>
  <!-- The number 256 to the power of a small non-negative number. -->
  <xsl:function name="eo:power" as="xs:integer">
    <xsl:param name="n" as="xs:integer"/>
    <xsl:sequence select="if ($n = 0) then 1 else 256 * eo:power($n - 1)"/>
  </xsl:function>
  <!-- One byte as two capital hex digits. -->
  <xsl:function name="eo:hex" as="xs:string">
    <xsl:param name="byte" as="xs:integer"/>
    <xsl:variable name="digits" as="xs:string" select="'0123456789ABCDEF'"/>
    <xsl:sequence select="concat(substring($digits, $byte idiv 16 + 1, 1), substring($digits, $byte mod 16 + 1, 1))"/>
  </xsl:function>
  <xsl:template match="o[$sited = 'true'][matches(@base, '(^|\.)if$')][o[@as = 'v🌵left']][o[@as = 'v🌵right']][not(o[@as = 'site🌵'])]">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
      <o as="site🌵">
        <xsl:value-of select="eo:site(string(@loc))"/>
      </o>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o[$sited = 'true'][not(@base)][(@as, @name) = 'v🌵fork'][o[@name = 'v🌵left' and @base = '∅']][o[@name = 'v🌵right' and @base = '∅']][not(o[@name = 'site🌵'])]/o[@name = 'v🌵right' and @base = '∅']">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
    <o base="∅" name="site🌵"/>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
