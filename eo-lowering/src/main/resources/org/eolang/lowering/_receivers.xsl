<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_receivers" version="3.0">
  <!--
  The inputs a parent does not need for this entry. Its original shape
  is retained so calls on it still find their definitions. Every excluded
  input is filled with a symbol, since an empty void can erase a branch.
  -->
  <xsl:function name="eo:unused" as="element(o)*" cache="yes">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:if test="eo:voids($formation)/@name = 'ρ'">
      <xsl:variable name="missing" select="eo:unknown(eo:voids($formation)[@name = 'ρ'])"/>
      <xsl:if test="exists($missing) and empty($missing[@name = 'ρ']) and eo:independent($formation/o[@name = 'φ'], (), $missing)">
        <xsl:sequence select="$missing"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:unused-argument" as="xs:boolean" cache="yes">
    <xsl:param name="void" as="element(o)"/>
    <xsl:sequence select="$void/@name != 'ρ' and eo:independent($void/../o[@name = 'φ'], (), $void)"/>
  </xsl:function>
  <!-- A parent itself must still have a known formation. -->
  <xsl:function name="eo:unknown" as="element(o)*">
    <xsl:param name="voids" as="element(o)*"/>
    <xsl:for-each select="$voids">
      <xsl:variable name="type" select="eo:holds(string(../@loc), string(@name))"/>
      <xsl:if test="not(eo:plantable($type, string(@name)))">
        <xsl:variable name="receiver" select="if (@name = 'ρ') then eo:held($type, 'ρ') else ()"/>
        <xsl:sequence select="if (exists($receiver)) then eo:unknown(eo:voids($receiver)) else ."/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
  <!--
  Follow lexical references, including calls to sibling formations, until
  all referenced definitions have been visited. A whole scope or a later
  hop through rho can expose attributes that the lexical reads do not name.
  -->
  <xsl:function name="eo:independent" as="xs:boolean">
    <xsl:param name="pending" as="element(o)*"/>
    <xsl:param name="visited" as="element(o)*"/>
    <xsl:param name="missing" as="element(o)+"/>
    <xsl:variable name="fresh" select="$pending except $visited"/>
    <xsl:choose>
      <xsl:when test="empty($fresh)">
        <xsl:sequence select="true()"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="local" select="$fresh/descendant-or-self::o[@base = 'ξ' or starts-with(@base, 'ξ.')]"/>
        <xsl:variable name="targets" select="$local ! eo:definition(.)"/>
        <xsl:sequence select="empty($fresh/descendant-or-self::o[@name = 'λ' or @base = '.ρ']) and count($local) = count($targets) and empty($targets intersect $missing) and (every $use in $local satisfies not(matches(replace($use/@base, '^ξ(\.ρ)*', ''), '\.(ρ|λ)(\.|$)'))) and eo:independent($targets, ($visited | $fresh), $missing)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:definition" as="element(o)?">
    <xsl:param name="use" as="element(o)"/>
    <xsl:sequence select="eo:own-formation($use)/o[@name = eo:own-name($use)][1]"/>
  </xsl:function>
  <!-- The definitions reached by the lexical references in one body. -->
  <xsl:function name="eo:dependencies" as="element(o)*" cache="yes">
    <xsl:param name="body" as="element(o)?"/>
    <xsl:sequence select="eo:dependencies($body, ())"/>
  </xsl:function>
  <xsl:function name="eo:dependencies" as="element(o)*">
    <xsl:param name="pending" as="element(o)*"/>
    <xsl:param name="visited" as="element(o)*"/>
    <xsl:variable name="fresh" select="$pending except $visited"/>
    <xsl:sequence select="if (empty($fresh)) then $visited else
      eo:dependencies($fresh/descendant-or-self::o[starts-with(@base, 'ξ.')] ! eo:definition(.), $visited | $fresh)"/>
  </xsl:function>
</xsl:stylesheet>
