<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="name-classes" version="3.0">
  <!--
  Gives two names to every formation, while it is still inside its owner:
  @java, the class it becomes, and @eo, how failures call it. For "kid" in
  "host" they are "EOhost$EOkid" and "host.kid".

  A long name is cut here. The names inside are made from the complete one, so
  the cut never happens twice to the same piece.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="o[eo:abstract(.) and not(eo:has-data(.))]">
    <xsl:param name="eo" as="xs:string?" tunnel="yes"/>
    <xsl:param name="java" as="xs:string?" tunnel="yes"/>
    <xsl:variable name="title" select="string-join(($eo, @name), '.')"/>
    <xsl:variable name="class" select="string-join(($java, eo:java-class(@name)), '$')"/>
    <xsl:copy>
      <xsl:attribute name="eo" select="$title"/>
      <xsl:attribute name="java" select="eo:java-file($class)"/>
      <xsl:apply-templates select="node()|@*">
        <xsl:with-param name="eo" select="$title" tunnel="yes"/>
        <xsl:with-param name="java" select="$class" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
