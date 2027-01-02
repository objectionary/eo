<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="junit-class" version="3.0">
  <!--
  Takes the tests out of a top object and puts them into a class of their own,
  which JUnit runs: "++> can-add" of "number" goes to "TestEOnumber". After
  that the object knows nothing about its tests.

  The new class is an object too, the one around the tests, and it has nothing
  but them. So "^" of a test gives other tests and never an attribute of the
  tested object, which a test has to take from "Q", as everybody does.

  The parser moves a helper out of a test that is not a formation, and the
  nearest place for it is the object. Such a helper goes with the tests, unless
  the object reads it too.

  For every test there is a "test" with the name of its method in @java, and
  with what JUnit expects in @expects, "true" or "failure". Everything that only
  tests need has for="tests", and its Java doesn't go where the rest goes.

  The name of this class has no "$", because Maven silently skips every test
  class that has it. So "abs" in "hello" has "TestEOhello_EOabs".
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- Whether the parser gave this name, as in "a🌵7-2". A member with "+internal" has the same mark, "a🌵lt", but it is taken from "Q". -->
  <xsl:function name="eo:helper" as="xs:boolean">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="matches($object/@name, concat('^a', $eo:cactoos, '\d'))"/>
  </xsl:function>
  <!-- These attributes of an object and all its helpers that they read, one through another too. -->
  <xsl:function name="eo:with-helpers" as="element(o)*">
    <xsl:param name="attrs" as="element(o)*"/>
    <xsl:variable name="more" select="($attrs/../o[eo:helper(.) and @name = $attrs//@base/tokenize(., '\.')]) except $attrs"/>
    <xsl:sequence select="if ($more) then eo:with-helpers($attrs | $more) else $attrs"/>
  </xsl:function>
  <!-- The attributes of an object that only its tests need, and they are first of all the tests. -->
  <xsl:function name="eo:for-tests" as="element(o)*">
    <xsl:param name="object" as="element(o)"/>
    <xsl:sequence select="eo:with-helpers($object/o[eo:test-attr(.)]) except eo:with-helpers($object/o[not(eo:helper(.) or eo:test-attr(.))])"/>
  </xsl:function>
  <xsl:template match="object">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
      <xsl:apply-templates select="o[o[eo:test-attr(.)]]" mode="junit"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="object/o[o[eo:test-attr(.)]]">
    <xsl:copy>
      <xsl:apply-templates select="@*|(node() except eo:for-tests(.))"/>
    </xsl:copy>
  </xsl:template>
  <xsl:template match="o" mode="junit">
    <class java="Test{translate(@java, '$', '_')}" eo="tests of {@eo}" made="by-junit" for="tests">
      <xsl:copy-of select="@loc"/>
      <xsl:for-each-group select="o[eo:test-attr(.)]" group-by="eo:java-word(eo:unmarked(@name))">
        <xsl:if test="count(current-group()) gt 1">
          <xsl:message terminate="yes">
            <xsl:value-of select="concat('The object &quot;', ../@eo, '&quot; has ', count(current-group()), ' tests that are &quot;', current-grouping-key(), '&quot; in Java, at ', string-join(current-group()/@loc, ' and '))"/>
          </xsl:message>
        </xsl:if>
        <test name="{eo:unmarked(@name)}" java="{current-grouping-key()}" expects="{if (starts-with(@name, $eo:positive)) then 'true' else 'failure'}"/>
      </xsl:for-each-group>
      <xsl:apply-templates select="eo:for-tests(.)" mode="inside"/>
    </class>
  </xsl:template>
  <!-- A formation that only tests need. -->
  <xsl:template match="o[@java]" mode="inside">
    <o for="tests">
      <xsl:apply-templates select="@*|node()" mode="inside"/>
    </o>
  </xsl:template>
  <xsl:template match="@name[eo:test-attr(..)]" mode="inside">
    <xsl:attribute name="name" select="eo:unmarked(.)"/>
  </xsl:template>
  <xsl:template match="node()|@*" mode="#default inside">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*" mode="#current"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
