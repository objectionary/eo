<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" id="patching" version="3.0" exclude-result-prefixes="eo xs">
  <!--
  Here we put an atom in the place of the body of every formation of one
  XMIR file whose entry was rendered into Java. The "φ" of such a formation
  becomes the atom itself, standing where the old "φ" stood, so the
  transpiler names its class after the formation, with "φ" at the end.
  Under an anonymous argument the atom carries the original locator so
  that the transpiler can name its class even after lifting the argument.
  Every other binding of the formation, its voids, its nested formations and
  its tests, stays as it was written, and so does every formation whose entry
  was not rendered. An argument the atom takes by name moves beside the
  body, so that its own voids and bindings survive the patch. The "λ" of
  the atom has no "@atom" type, unlike the "λ" of an atom written by hand,
  and this is how the patching tells the atoms it made from all the others.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:include href="/org/eolang/lowering/_branching.xsl"/>
  <xsl:param name="rendered" as="xs:string"/>
  <xsl:variable name="eo:locators" as="xs:string*" select="for $row in tokenize(unparsed-text($rendered, 'UTF-8'), '\r?\n')[. != ''] return tokenize($row, '\t')[2]"/>
  <xsl:variable name="eo:numeric" as="xs:string*" select="for $row in unparsed-text-lines($rendered) return tokenize($row, '\t')[3][. = 'numeric'] ! tokenize($row, '\t')[2]"/>
  <xsl:variable name="eo:choices" as="xs:string*" select="for $row in unparsed-text-lines($rendered) return tokenize($row, '\t')[3][. = 'choice'] ! tokenize($row, '\t')[2]"/>
  <xsl:variable name="eo:plan" select="if (exists($eo:locators[contains(., '.s🌵')])) then doc(resolve-uri('versions.xml', $rendered))/versions else ()"/>
  <xsl:variable name="eo:live" select="$eo:plan/version[(@loc, method/@loc) = $eo:locators]"/>
  <xsl:template match="object/o[@loc = $eo:live/@host]">
    <xsl:copy>
      <xsl:apply-templates select="@* | node()"/>
      <xsl:apply-templates select="$eo:plan/o[@loc = $eo:live[@host = current()/@loc]/@loc]"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o[@loc = $eo:live/site[@caller = '']/@loc]/@base">
    <xsl:attribute name="base" select="$eo:live/site[@caller = ''][@loc = current()/../@loc]/@base"/>
  </xsl:template>
  <xsl:template match="o[not(@base)][@loc = $eo:locators]/o[@name = 'φ']">
    <o>
      <xsl:copy-of select="@line | @pos"/>
      <xsl:attribute name="loc" select="concat(../@loc, '.φ')"/>
      <xsl:attribute name="name" select="'φ'"/>
      <xsl:if test="../@loc = $eo:numeric">
        <xsl:attribute name="numeric" select="''"/>
      </xsl:if>
      <xsl:if test="../@loc = $eo:choices">
        <xsl:attribute name="choice" select="''"/>
      </xsl:if>
      <xsl:if test="ancestor::o[not(@name)]">
        <xsl:attribute name="lowered" select="../@loc"/>
      </xsl:if>
      <o>
        <xsl:copy-of select="@line | @pos"/>
        <xsl:attribute name="loc" select="concat(../@loc, '.φ.λ')"/>
        <xsl:attribute name="name" select="'λ'"/>
      </o>
    </o>
    <xsl:for-each select="eo:lifted(.)">
      <o name="arg🌵{position()}">
        <xsl:copy-of select="@* except @as, o"/>
      </o>
    </xsl:for-each>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
