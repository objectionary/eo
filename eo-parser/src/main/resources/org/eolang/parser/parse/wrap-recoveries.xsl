<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" id="wrap-recoveries" version="3.0">
  <!--
  A `<T` line (R-3.17) emits its object as a child of the expression it
  recovers, marked with @alternative:

  <o name="r" base=".read">
  <o base="x"/>
  <o base="Φ.number">100</o>
  <o alternative="" base="Φ.bytes">00-11-22</o>
  </o>

  We rewrite the holder into an application of Φ.recovered, whose first
  argument is the holder without the alternative and whose second
  argument is the alternative without the marker:

  <o name="r" base="Φ.recovered">
  <o base=".read">
  <o base="x"/>
  <o base="Φ.number">100</o>
  </o>
  <o base="Φ.bytes">00-11-22</o>
  </o>

  The name of the holder binds the whole recovered object, so @name,
  @local, @const, @as and @float-up move to the wrapper, while the rest
  of the attributes stay on the value. The sheet runs right after
  "wrap-method-calls", when every dispatch already holds its receiver,
  so the value is the whole expression, chain included.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="//o[@alternative]">
        <xsl:copy>
          <xsl:apply-templates select="node()"/>
        </xsl:copy>
      </xsl:when>
      <xsl:otherwise>
        <xsl:copy-of select="."/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="o[o[@alternative]]">
    <o>
      <xsl:apply-templates select="@name|@local|@const|@as|@float-up"/>
      <xsl:attribute name="base" select="'Φ.recovered'"/>
      <xsl:apply-templates select="@line|@pos"/>
      <xsl:copy>
        <xsl:apply-templates select="@* except (@name|@local|@const|@as|@float-up)"/>
        <xsl:apply-templates select="node() except o[@alternative]"/>
      </xsl:copy>
      <xsl:apply-templates select="o[@alternative]"/>
    </o>
  </xsl:template>
  <xsl:template match="@alternative"/>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
