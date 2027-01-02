<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="take-cases" version="3.0">
  <!--
  Adds "take" to every class: what it answers to each name it knows, and what
  it answers to the rest. A "case" has one "name" or more, if it is a void with
  several names, and "gives" has the Java of the answer.

  An unknown name is looked for in the object behind: the one that "@" is bound
  to, or the result of an atom. If there is none, the name is absent at once.
  But "^" is never looked for, so a class that has an object behind and doesn't
  declare "^" answers to "^" itself.

  "Q" is inside of nothing, so its failure only says which object is not there.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="class">
    <xsl:variable name="title" select="eo:java-string(@eo)"/>
    <xsl:variable name="cases" as="element(case)*">
      <xsl:apply-templates select="parent|void|attr|nested" mode="case"/>
    </xsl:variable>
    <xsl:variable name="behind" select="if (lambda) then 'this.lambda()' else $cases[name = $eo:phi]/gives"/>
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
      <take>
        <xsl:if test="$behind and not(parent)">
          <case>
            <name>
              <xsl:value-of select="$eo:rho"/>
            </name>
            <gives>
              <xsl:value-of select="concat('PhTerminator.absent(this, ', $title, ', ', eo:java-string($eo:rho), ')')"/>
            </gives>
          </case>
        </xsl:if>
        <xsl:copy-of select="$cases"/>
        <default>
          <xsl:choose>
            <xsl:when test="@made = 'at-start'">
              <xsl:value-of select="concat('PhTerminator.sealed(', eo:java-string('The object &quot;%s&quot; is not found in Q'), ', name)')"/>
            </xsl:when>
            <xsl:when test="$behind">
              <xsl:value-of select="concat('Decorated.take(this, ', $title, ', ', $behind, ', name)')"/>
            </xsl:when>
            <xsl:otherwise>
              <xsl:value-of select="concat('PhTerminator.absent(this, ', $title, ', name)')"/>
            </xsl:otherwise>
          </xsl:choose>
        </default>
      </take>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="*" mode="case">
    <case>
      <xsl:for-each select="@name|alias/@name">
        <name>
          <xsl:value-of select="."/>
        </name>
      </xsl:for-each>
      <gives>
        <xsl:apply-templates select="." mode="gives"/>
      </gives>
    </case>
  </xsl:template>
  <xsl:template match="parent" mode="gives">
    <xsl:value-of select="concat('this.', @java)"/>
  </xsl:template>
  <xsl:template match="void|attr" mode="gives">
    <xsl:value-of select="concat('this.', @java, '()')"/>
  </xsl:template>
  <xsl:template match="nested" mode="gives">
    <xsl:value-of select="."/>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
