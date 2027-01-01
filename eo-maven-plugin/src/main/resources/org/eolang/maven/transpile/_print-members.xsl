<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="_print-members" version="3.0">
  <!--
  Prints the method of each member of a class. A part of "print-classes.xsl",
  which imports the names of Java for it.
  -->
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The body of an atom runs each time, because it may do something besides giving a result. -->
  <xsl:template match="lambda" mode="method" expand-text="yes">
    <xsl:text>
    @Override
    public Phi lambda() {{
        return Executed.phi(this, {@java}::lambda);
    }}
</xsl:text>
  </xsl:template>
  <!-- An attribute is calculated once and kept. -->
  <xsl:template match="attr" mode="method" expand-text="yes">
    <xsl:text>
    private Phi {@java}() {{
        if (this.{@java} == null) {{
            this.{@java} = {.};
        }}
        return this.{@java};
    }}
</xsl:text>
  </xsl:template>
  <!-- An argument is calculated each time, and who gets it keeps it. -->
  <xsl:template match="arg" mode="method" expand-text="yes">
    <xsl:text>
    private Phi {@java}() {{
        return {.};
    }}
</xsl:text>
  </xsl:template>
  <!-- A void asks what it was given for an object, and keeps the object. -->
  <xsl:template match="void" mode="method" expand-text="yes">
    <xsl:text>
    private Phi {@java}() {{
        final Phi result;
        if (this.{@java} == null) {{
            result = Voids.empty({eo:java-string(eo:written(@name))}, {eo:java-string(../@eo)});
        }} else {{
            result = this.{@java}.get();
            if (result != this.{@java}) {{
                this.{@java} = result;
            }}
        }}
        return result;
    }}
</xsl:text>
  </xsl:template>
</xsl:stylesheet>
