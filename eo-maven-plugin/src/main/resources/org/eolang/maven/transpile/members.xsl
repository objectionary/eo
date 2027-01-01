<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="members" version="3.0">
  <!--
  Sorts out what a class consists of. Each "o" right under a "class" becomes:

  "parent", the void "^"
  "void", any other void
  "nested", a formation inside, which has a class of its own
  "attr", everything else, with the object it is bound to

  @name is the name in EO, and @java is the field and the method in Java.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="class/o">
    <xsl:element name="{if (not(eo:void(.))) then if (@class) then 'nested' else 'attr' else if (@name = $eo:rho) then 'parent' else 'void'}">
      <xsl:attribute name="java" select="eo:java-field(@name)"/>
      <xsl:copy-of select="@name"/>
      <xsl:choose>
        <xsl:when test="eo:void(.) or @class">
          <xsl:copy-of select="@* except @base"/>
        </xsl:when>
        <xsl:otherwise>
          <o>
            <xsl:copy-of select="(@* except @name)|node()"/>
          </o>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:element>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
