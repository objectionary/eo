<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="take-groups" version="3.0">
  <!--
  Splits a long "take" into groups, because Java doesn't inline a long method,
  and the program gets much slower. A name belongs to the group that Java
  counts as "name.hashCode() & mask". The @mask is the smallest one of 1, 3, 7,
  15 and so on that leaves at most seven names in every group.

  Names of one void share a "case" only when they are in one group. A group
  without names is not written at all.
  -->
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- With more names in one "switch" a method is over 325 bytes, the limit of Java. -->
  <xsl:variable name="limit" as="xs:integer" select="7"/>
  <!--
  The group of a name. Java counts the hash in two halves of a character that
  doesn't fit into 16 bits, like the cactus, and not in whole characters. A
  mask takes the last bits of the hash, so it doesn't matter that Java may
  have a negative number there.
  -->
  <xsl:function name="eo:group" as="xs:integer">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="mask" as="xs:integer"/>
    <xsl:variable name="codes" select="for $code in string-to-codepoints($name) return if ($code lt 65536) then $code else (55296 + ($code - 65536) idiv 1024, 56320 + ($code - 65536) mod 1024)"/>
    <xsl:sequence select="eo:hash($codes, 31, 4294967296) mod ($mask + 1)"/>
  </xsl:function>
  <!-- The smallest mask, starting from the given one, that is good for these names. -->
  <xsl:function name="eo:mask" as="xs:integer">
    <xsl:param name="names" as="xs:string*"/>
    <xsl:param name="mask" as="xs:integer"/>
    <xsl:variable name="groups" select="for $name in $names return eo:group($name, $mask)"/>
    <xsl:sequence select="if (every $group in distinct-values($groups) satisfies count($groups[. = $group]) le $limit) then $mask else eo:mask($names, $mask * 2 + 1)"/>
  </xsl:function>
  <xsl:template match="take[count(case/name) gt $limit]">
    <xsl:variable name="take" select="."/>
    <xsl:variable name="mask" select="eo:mask(case/name, 1)"/>
    <xsl:copy>
      <xsl:attribute name="mask" select="$mask"/>
      <xsl:for-each select="distinct-values(for $name in case/name return eo:group($name, $mask))">
        <xsl:sort select="."/>
        <xsl:variable name="group" select="."/>
        <group number="{$group}">
          <xsl:for-each select="$take/case[name[eo:group(., $mask) = $group]]">
            <case>
              <xsl:copy-of select="name[eo:group(., $mask) = $group]|gives"/>
            </case>
          </xsl:for-each>
          <xsl:copy-of select="$take/default"/>
        </group>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
