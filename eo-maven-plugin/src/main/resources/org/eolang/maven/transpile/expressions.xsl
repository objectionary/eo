<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="expressions" version="3.0">
  <!--
  Replaces the objects inside "attr", "arg" and "nested" with the Java that
  makes them. Every dispatch is a "take", and every argument is a "with":

  "x.plus 1" becomes "this._x().take("plus").with(0, Literal.number(1.0))".

  An object inside that is made once in each owner has to stay in a field, and
  that is what an attribute does, so such a "nested" becomes an "attr". One
  without a name has no field, because whoever gets it as an argument keeps it.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <xsl:function name="eo:taken" as="xs:string">
    <xsl:param name="names" as="xs:string*"/>
    <xsl:sequence select="string-join(for $name in $names return concat('.take(', eo:java-string($name), ')'), '')"/>
  </xsl:function>
  <!-- What goes first in "with": a position, if it is "α0", or a name. -->
  <xsl:function name="eo:place" as="xs:string">
    <xsl:param name="as" as="xs:string"/>
    <xsl:sequence select="if (matches($as, concat('^', $eo:alpha, '\d+$'))) then substring-after($as, $eo:alpha) else eo:java-string($as)"/>
  </xsl:function>
  <!--
  The Java of an own read, where the names go after "ξ". A void and an
  attribute have a method. An object inside is taken by its name, because its
  owner has to make it, and so is a name that the class itself doesn't know.
  -->
  <xsl:function name="eo:own" as="xs:string">
    <xsl:param name="class" as="element(class)"/>
    <xsl:param name="names" as="xs:string*"/>
    <xsl:variable name="member" select="$class/(parent|void|attr)[@name = $names[1]]"/>
    <xsl:sequence select="if ($member) then concat('this.', $member/@java, if ($member/self::parent) then '' else '()', eo:taken(tail($names))) else concat('this', eo:taken($names))"/>
  </xsl:function>
  <!-- The Java of an object, without its arguments. -->
  <xsl:function name="eo:head" as="xs:string">
    <xsl:param name="object" as="element()"/>
    <xsl:variable name="names" select="tokenize($object/@base, '\.')"/>
    <xsl:choose>
      <xsl:when test="$object/(self::ready|@gives)">
        <xsl:sequence select="string($object/(self::ready|@gives))"/>
      </xsl:when>
      <xsl:when test="$names[1] = ''">
        <xsl:sequence select="concat(eo:java($object/*[1]), eo:taken(tail($names)))"/>
      </xsl:when>
      <xsl:when test="$names[1] = $eo:program">
        <xsl:sequence select="concat('Phi.Φ', eo:taken(tail($names)))"/>
      </xsl:when>
      <xsl:when test="$names[1] = $eo:bottom">
        <xsl:sequence select="concat('PhTerminator.ORIGINAL', eo:taken(tail($names)))"/>
      </xsl:when>
      <xsl:when test="$names[1] = $eo:xi">
        <xsl:sequence select="eo:own($object/ancestor::class, tail($names))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:message terminate="yes">
          <xsl:value-of select="concat('There is no Java for the object &quot;', $object/@base, '&quot; at ', $object/@loc)"/>
        </xsl:message>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The Java of an object, with all its arguments in the order they are written. -->
  <xsl:function name="eo:java" as="xs:string">
    <xsl:param name="object" as="element()"/>
    <xsl:sequence select="concat(eo:head($object), string-join(for $with in $object/with return concat('.with(', eo:place($with/@as), ', ', $with, ')'), ''))"/>
  </xsl:function>
  <xsl:template match="class/attr|class/arg">
    <xsl:copy>
      <xsl:copy-of select="@*"/>
      <xsl:value-of select="eo:java(*)"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="class/nested">
    <xsl:element name="{if (@made = 'per-owner') then 'attr' else 'nested'}">
      <xsl:copy-of select="@* except @gives"/>
      <xsl:value-of select="@gives"/>
    </xsl:element>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
