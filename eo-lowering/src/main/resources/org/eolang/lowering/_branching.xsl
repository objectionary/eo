<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_branching" version="3.0">
  <!--
  A body delegates to a local helper, directly or inside the carrier it
  returns. When that helper calls itself on several branches, the entry
  can leave the calls on the receiver and lower each body separately.
  -->
  <xsl:function name="eo:branching" as="xs:boolean" cache="yes">
    <xsl:param name="form" as="element(o)"/>
    <xsl:variable name="body" select="$form/o[@name = 'φ']"/>
    <xsl:variable name="calls" select="($body, $body/o[@as = 'φ'])[o[@as]]/@base"/>
    <xsl:sequence select="some $helper in $form/o[concat('ξ.', @name) = $calls] satisfies exists(eo:recursions($helper)[2])"/>
  </xsl:function>
  <!-- A call in a nested formation has a different receiver. -->
  <xsl:function name="eo:recursions" as="element(o)*">
    <xsl:param name="form" as="element(o)"/>
    <xsl:sequence select="$form/o[@name = 'φ']/descendant-or-self::o[o[@as]][@base = concat('ξ.ρ.', $form/@name)][ancestor::o[not(@base)][1] is $form]"/>
  </xsl:function>
  <!--
  Preserve an inline argument as a whole. It has its own ξ and may be
  needed long after the patch has replaced the enclosing body.
  -->
  <xsl:function name="eo:lifted" as="element(o)*">
    <xsl:param name="body" as="element(o)"/>
    <xsl:if test="exists($body/ancestor::o[eo:branching(.)])">
      <xsl:sequence select="$body//o[@as][not(@base)][o][ancestor::o[not(@base)][1] is $body/..]"/>
    </xsl:if>
  </xsl:function>
</xsl:stylesheet>
