<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="ready-objects" version="3.0">
  <!--
  Finds the objects that are there already, when nobody has asked for them yet:

  the object itself, "$"
  its parent, "^", if the object declares it
  a terminator without a reason, "T"
  a formation without a name that is one for the whole program

  Each of them becomes a "ready" with its Java, as data does. Nothing is
  calculated to get a "ready", so it can be an argument as it is.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The Java of an object that is ready, or nothing. -->
  <xsl:function name="eo:at-hand" as="xs:string?">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="if ($object/*) then () else if ($object/@base = $eo:xi) then 'this' else if ($object/@base = $eo:bottom) then 'PhTerminator.ORIGINAL' else if ($object/@made = 'once') then $object/@gives else $object/ancestor::class/parent[concat($eo:xi, '.', @name) = $object/@base]/concat('this.', @java)"/>
  </xsl:function>
  <xsl:template match="o[ancestor::class and eo:at-hand(.)]">
    <ready>
      <xsl:copy-of select="@as"/>
      <xsl:value-of select="eo:at-hand(.)"/>
    </ready>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
