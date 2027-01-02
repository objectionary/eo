<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="owners" version="3.0">
  <!--
  Says in @made when a new object of a formation is made:

  "per-take", each time it is taken, if it declares "^": taking it sets this
  void, and a void that is set means a new object.

  "per-owner", once in each of its owners, if there are many of them. One more
  owner appears each time a void is set in it or in anything around it, so a
  single void above is enough. The class of the tests, which is the only "class"
  at this point, has no voids, but JUnit makes a new object of it for every test.

  "once", one for the whole program, in all other cases.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="o[@java]">
    <xsl:copy>
      <xsl:attribute name="made" select="if (o[eo:void(.)]/@name = $eo:rho) then 'per-take' else if (ancestor::class or ancestor::o/o[eo:void(.)]) then 'per-owner' else 'once'"/>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
