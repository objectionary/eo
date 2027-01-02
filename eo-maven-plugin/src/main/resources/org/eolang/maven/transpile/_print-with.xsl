<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="_print-with" version="3.0">
  <!--
  Prints how a class takes an argument, by position and by name. It makes a new
  object where one more void is set. A void that is set stays as it is, and a
  class without voids refuses everything. A part of "print-classes.xsl", which
  imports the names of Java for it.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:template match="class" mode="with" expand-text="yes">
    <xsl:text>
    @Override
    public Phi with(final int pos, final Later obj) {{
        return Voids.refused(pos, {eo:java-string(@eo)});
    }}

    @Override
    public Phi with(final String name, final Later obj) {{
        return Voids.refused(name, {eo:java-string(@eo)});
    }}
</xsl:text>
  </xsl:template>
  <!-- An argument goes to the first empty void from its position on, so the argument 0 goes to the second void if the first one is set. -->
  <xsl:template match="class[void]" mode="with" expand-text="yes">
    <xsl:text>
    @Override
    public Phi with(final int pos, final Later obj) {{
        final Phi result;
        </xsl:text>
    <xsl:for-each select="void">
      <xsl:text>if ({if (position() = 1) then 'pos == 0' else concat('pos &lt; ', position())} &amp;&amp; this.{@java} == null) {{
            result = new {../@java}({string-join((../parent/concat('this.', @java), ../void/(if (. is current()) then 'obj' else concat('this.', @java))), ', ')});
        }} else </xsl:text>
    </xsl:for-each>
    <xsl:text>{{
            result = Voids.refused(pos, {eo:java-string(@eo)});
        }}
        return result;
    }}

    @Override
    public Phi with(final String name, final Later obj) {{
        final Phi result;
        </xsl:text>
    <xsl:for-each select="void">
      <xsl:text>if ({eo:java-string(@name)}.equals(name) &amp;&amp; this.{@java} == null) {{
            result = this.with({position() - 1}, obj);
        }} else </xsl:text>
    </xsl:for-each>
    <xsl:text>{{
            result = Voids.refused(name, {eo:java-string(@eo)});
        }}
        return result;
    }}
</xsl:text>
  </xsl:template>
</xsl:stylesheet>
