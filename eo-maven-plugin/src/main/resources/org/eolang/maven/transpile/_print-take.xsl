<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="_print-take" version="3.0">
  <!--
  Prints how a class answers to a name: the method "take", and the methods
  "part0", "part1" and so on, if its names are in groups. A part of
  "print-classes.xsl", which imports the names of Java for it.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="take" mode="method" expand-text="yes">
    <xsl:text>
    @Override
    public Phi take(final String name) {{
</xsl:text>
    <xsl:apply-templates select="." mode="switch"/>
    <xsl:text>    }}
</xsl:text>
  </xsl:template>
  <xsl:template match="group" mode="method" expand-text="yes">
    <xsl:text>
    private Phi part{@number}(final String name) {{
</xsl:text>
    <xsl:apply-templates select="." mode="switch"/>
    <xsl:text>    }}
</xsl:text>
  </xsl:template>
  <!-- The last group is for its own names and for those that are in no group. -->
  <xsl:template match="take[group]" mode="switch" expand-text="yes">
    <xsl:text>        return switch (name.hashCode() &amp; {@mask}) {{
</xsl:text>
    <xsl:for-each select="group">
      <xsl:text>            {if (position() = last()) then 'default' else concat('case ', @number)} -&gt; this.part{@number}(name);
</xsl:text>
    </xsl:for-each>
    <xsl:text>        }};
</xsl:text>
  </xsl:template>
  <xsl:template match="take|group" mode="switch" expand-text="yes">
    <xsl:text>        return switch (name) {{
</xsl:text>
    <xsl:for-each select="case">
      <xsl:text>            case {string-join(name/eo:java-string(.), ', ')} -&gt; {gives};
</xsl:text>
    </xsl:for-each>
    <xsl:text>            default -&gt; {default};
        }};
</xsl:text>
  </xsl:template>
</xsl:stylesheet>
