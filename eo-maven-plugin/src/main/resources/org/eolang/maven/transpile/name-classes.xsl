<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="name-classes" version="3.0">
  <!--
  Gives two names to every formation, while it is still inside its owner:
  @java, the class it becomes, and @eo, how failures call it. For "kid" in
  "host" they are "EOhost$EOkid" and "host.kid".

  A directory is an owner too, so "abs" with "+package hello" is
  "EOhello$EOabs" and "hello.abs".

  The parser names a helper after the place where it is, "a🌵7-2", and keeps
  the name that a person gave to it in @local. Failures need the second one, and
  the name of a test without its mark. A formation without any name is "arg0",
  "arg1" and so on, in both names.

  A top object that is not a formation gets no class, but it gives its name to
  the formations inside, because "arg0" alone would be in many files.

  A long name is cut here. The names inside are made from the complete one, so
  the cut never happens twice to the same piece.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- Whether it becomes a class. Data and the body of an atom have no base, as a formation, but they are not formations. -->
  <xsl:function name="eo:formation" as="xs:boolean">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="eo:abstract($object) and not(eo:has-data($object) or $object/@name = $eo:lambda)"/>
  </xsl:function>
  <!-- Whether the names of the formations inside start with the name of this object. -->
  <xsl:function name="eo:owner" as="xs:boolean">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="eo:formation($object) or exists($object/parent::object)"/>
  </xsl:function>
  <!-- The name of a formation that has none: its number among the others like it in the same owner, in the order they are written. -->
  <xsl:function name="eo:numbered" as="xs:string">
    <xsl:param name="object" as="element(o)"/>
    <xsl:variable name="owner" select="$object/ancestor::o[eo:owner(.)][1]"/>
    <xsl:sequence select="concat('arg', count($owner//o[not(@name) and eo:formation(.)][. &lt;&lt; $object][ancestor::o[eo:owner(.)][1] is $owner]))"/>
  </xsl:function>
  <xsl:template match="object">
    <xsl:variable name="directories" select="metas/meta[head = 'package']/tokenize(tail, '\.')"/>
    <xsl:copy>
      <xsl:apply-templates select="node()|@*">
        <xsl:with-param name="eo" select="$directories" tunnel="yes"/>
        <xsl:with-param name="java" select="for $directory in $directories return eo:java-class($directory)" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o[eo:owner(.)]">
    <xsl:param name="eo" as="xs:string*" tunnel="yes"/>
    <xsl:param name="java" as="xs:string*" tunnel="yes"/>
    <xsl:variable name="titles" select="$eo, (@local, @name/eo:unmarked(.), eo:numbered(.))[1]"/>
    <xsl:variable name="classes" select="$java, if (@name) then eo:java-class(@name) else eo:numbered(.)"/>
    <xsl:copy>
      <xsl:if test="eo:formation(.)">
        <xsl:attribute name="eo" select="string-join($titles, '.')"/>
        <xsl:attribute name="java" select="eo:java-file(string-join($classes, '$'))"/>
      </xsl:if>
      <xsl:apply-templates select="node()|@*">
        <xsl:with-param name="eo" select="$titles" tunnel="yes"/>
        <xsl:with-param name="java" select="$classes" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
