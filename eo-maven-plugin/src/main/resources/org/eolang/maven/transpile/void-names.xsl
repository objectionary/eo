<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="void-names" version="3.0">
  <!--
  Brings together the names of one void. In "msg > message", where "msg" is a
  void, nothing has to be calculated and remembered: "message" is the same void.
  So it stops being an attribute and becomes an "alias" inside the void, and
  whoever reads "message" in this class reads "msg" from now on. The same
  happens to other names of "^".
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The void that the attribute is another name of, or nothing. -->
  <xsl:function name="eo:same-void" as="element()?">
    <xsl:param name="attr" as="element(attr)?"/>
    <xsl:sequence select="$attr/../(void|parent)[concat($eo:xi, '.', @name) = $attr/o[not(o)]/@base]"/>
  </xsl:function>
  <xsl:template match="class/void|class/parent">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:for-each select="../attr[eo:same-void(.) is current()]">
        <alias name="{@name}"/>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="class/attr[eo:same-void(.)]"/>
  <xsl:template match="o/@base[starts-with(., concat($eo:xi, '.'))]">
    <xsl:variable name="names" select="tokenize(., '\.')"/>
    <xsl:variable name="void" select="eo:same-void(ancestor::class/attr[@name = $names[2]])"/>
    <xsl:attribute name="base" select="string-join(($eo:xi, ($void/@name, $names[2])[1], subsequence($names, 3)), '.')"/>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
