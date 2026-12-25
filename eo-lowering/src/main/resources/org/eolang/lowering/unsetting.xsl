<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" id="unsetting" version="3.0">
  <!--
  Here every "φ" of one XMIR file that is a formation written beside it,
  with no argument at all, gets a terminator for every void of that
  formation. In EO, nobody can fill such a void any more: an object passes
  to its "φ" the attributes a reader takes off it, but never an argument.
  So reading the void terminates, and an argument the void is applied to,
  as "cant-parse" is in "cant-parse "no digits"", becomes the reason.
  The calculus makes a bare "⊥" of an empty void, and nothing is left of
  that reason then, so an atom that keeps such a branch for later could
  not tell what it says.
  The terminator is a formation of "Φ.l🌵.unset", which the lowering keeps
  next to "throw", with the same λ no rule answers. It has the name of the
  void, since EO says which one is not set when no other reason is given.
  The "ρ" is no such void, because the runtime fills it. A formation that
  is an argument, or is bound to any other name, is a function, whose
  voids somebody else may fill, so it is left alone, as every other node.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="o[@name = 'φ'][starts-with(@base, 'ξ.')][not(node())]">
    <xsl:variable name="name" select="substring-after(@base, 'ξ.')"/>
    <xsl:copy>
      <xsl:copy-of select="@*"/>
      <xsl:for-each select="../o[@name = $name][not(@base)]/o[@base = '∅'][@name != 'ρ']">
        <o as="{@name}" base="Φ.l🌵.unset.{@name}"/>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
