<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="arguments" version="3.0">
  <!--
  Turns every argument into a "with" that holds the Java of this argument:

  a literal goes as it is, since it is ready
  a void goes as its reader, "this::_x"
  everything else waits, so it moves to an "arg" at the end of the class, which
  becomes a method, and goes as "this::arg0"

  An argument gets its number when it is met for the first time, before going
  inside of it: first the argument, then everything in it, then the next one.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:mode use-accumulators="#all"/>
  <!-- How many waiting arguments of this class are met so far. -->
  <xsl:accumulator name="met" as="xs:integer" initial-value="0">
    <xsl:accumulator-rule match="class" select="0"/>
    <xsl:accumulator-rule match="o[eo:waits(.)]" select="$value + 1"/>
  </xsl:accumulator>
  <!-- The void that this object reads and does nothing else with, or nothing. -->
  <xsl:function name="eo:read-void" as="element(void)?">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="$object[not(*)]/ancestor::class/void[concat($eo:xi, '.', @name) = $object/@base]"/>
  </xsl:function>
  <xsl:function name="eo:waits" as="xs:boolean">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="exists($object/@as) and empty(eo:read-void($object))"/>
  </xsl:function>
  <xsl:template match="class">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
      <xsl:for-each select=".//o[eo:waits(.)]">
        <arg java="{eo:method(.)}">
          <o>
            <xsl:apply-templates select="(@* except @as)|node()"/>
          </o>
        </arg>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>
  <!-- The method that a waiting argument becomes. -->
  <xsl:function name="eo:method" as="xs:string">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="concat('arg', $object/accumulator-before('met') - 1)"/>
  </xsl:function>
  <xsl:template match="literal[@as]">
    <with as="{@as}">
      <xsl:value-of select="."/>
    </with>
  </xsl:template>
  <xsl:template match="o[@as]">
    <with as="{@as}">
      <xsl:value-of select="concat('this::', if (eo:waits(.)) then eo:method(.) else eo:read-void(.)/@java)"/>
    </with>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
