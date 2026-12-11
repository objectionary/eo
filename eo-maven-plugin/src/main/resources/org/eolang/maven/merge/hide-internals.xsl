<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="hide-internals" version="3.0">
  <!--
  Here we hide every member that says "+internal" from the readers outside
  of its package, the way the parser hides an attribute written with ">>"
  (#10172). The member "lt" of "number" becomes "a🌵lt" and keeps "lt" in
  "@local". Every read of the member inside the merged object is renamed
  with it: a path that starts at "ξ" and climbs only through "ρ"
  hops to the object, like "ξ.ρ.lt" in a sibling member or "ξ.ρ.ρ.lt" deep
  inside the object's own file, a dispatch of "lt" made on such a path, and
  the full name "Φ.number.lt". A path is followed the way the parser
  follows a read of a void: each hop climbs to the formation around, and
  only a read that lands on the object is renamed.
  A read that lands anywhere else, like a read of an inner attribute that
  happens to be called "lt", stays as written. So does a read from outside
  the package: it finds no attribute "lt" and fails with the error a typo
  gets.
  The locators stay as the parser set them, "Φ.number.lt" and everything
  under it, just like the locators of the tests the merge lifts. Inference
  reads every file as the parser wrote it, keys what it learns on those
  locators, and dealpha finds it again by them, so a moved locator would
  lose every answer about the member. Inference learns that the member is
  internal from its "+internal" meta instead.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:param name="internals" as="xs:string"/>
  <xsl:variable name="names" as="xs:string*" select="tokenize($internals, ' ')"/>
  <xsl:variable name="mark" select="concat('a', $eo:cactoos)"/>
  <xsl:variable name="top" as="element(o)" select="/object/o"/>
  <xsl:variable name="home" select="concat($top/@loc, '.')"/>
  <!-- The full name of an object of the package, once its member is hidden. -->
  <xsl:function name="eo:moved" as="xs:string">
    <xsl:param name="loc" as="xs:string"/>
    <xsl:variable name="rest" select="substring-after($loc, $home)"/>
    <xsl:sequence select="if (starts-with($loc, $home) and tokenize($rest, '\.')[1] = $names) then concat($home, $mark, $rest) else $loc"/>
  </xsl:function>
  <xsl:template match="/object/o/o[not(@base) and @name = $names]">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:attribute name="name" select="concat($mark, @name)"/>
      <xsl:attribute name="local" select="@name"/>
      <xsl:apply-templates select="node()"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o/@base[starts-with(., $home)]">
    <xsl:attribute name="base" select="eo:moved(string(.))"/>
  </xsl:template>
  <xsl:template match="o/@base[starts-with(., concat($eo:xi, '.')) or starts-with(., '.')]">
    <xsl:choose>
      <xsl:when test="eo:own-name(..) = $names and eo:own-formation(..) is $top">
        <xsl:attribute name="base" select="replace(., '^((' || $eo:xi || '(\.' || $eo:rho || ')*)?\.)', '$1' || $mark)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:copy/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
