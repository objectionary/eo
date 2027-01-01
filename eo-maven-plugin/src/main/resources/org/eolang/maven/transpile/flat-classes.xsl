<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" id="flat-classes" version="3.0">
  <!--
  Makes a "class" out of every formation and puts all of them right under the
  "object", an owner before what is inside of it. In the place where the
  formation was, its owner keeps an "o" with @class, the name of that class.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="object">
    <xsl:copy>
      <xsl:apply-templates select="@*|node() except o[@java]"/>
      <xsl:for-each select=".//o[@java]">
        <class>
          <xsl:apply-templates select="node()|@*"/>
        </class>
      </xsl:for-each>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o[@java]">
    <o class="{@java}">
      <xsl:apply-templates select="@* except (@java, @eo)"/>
    </o>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
