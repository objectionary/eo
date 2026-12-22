<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_names" version="3.0">
  <!--
  Here we take out of the tree every slot that computes nothing and only
  gives a new name to a value that has one already. A slot that hands on
  another slot, a constant or a local is that value in every reader. A
  fork of true and false is its condition. A slot of bytes that are always
  the eight bytes of a double is that double.
  -->
  <!-- The tree with no such slot left, and with no slot nobody reads. -->
  <xsl:function name="eo:named" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="doubles" select="eo:encoded($tree, ())"/>
    <xsl:variable name="aliases" as="map(xs:string, element())" select="eo:renames($tree)"/>
    <xsl:variable name="next" as="document-node()">
      <xsl:apply-templates select="$tree" mode="eo:renamed">
        <xsl:with-param name="doubles" select="$doubles" tunnel="yes"/>
        <xsl:with-param name="aliases" select="$aliases" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:sequence select="if (deep-equal($tree, $next)) then eo:alive($tree) else eo:named($next)"/>
  </xsl:function>
  <!-- The tree without the slots nobody reads, all the way from its main. -->
  <xsl:function name="eo:alive" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="live" select="eo:touching($tree, $tree/tree/main//read/@of ! string(.), ())"/>
    <xsl:sequence select="eo:planting(($tree/tree/main, $tree/tree/slot[@name = $live]))"/>
  </xsl:function>
  <!-- The slots these ones are, and every slot one of them reads, again and again. -->
  <xsl:function name="eo:touching" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="seen" as="xs:string*"/>
    <xsl:variable name="next" select="distinct-values($fresh)[not(. = $seen)]"/>
    <xsl:sequence select="if (empty($next)) then $seen else eo:touching($tree, key('eo:slots', $next, $tree)//read/@of ! string(.), ($seen, $next))"/>
  </xsl:function>
  <!--
  The slots of bytes that every return of them makes of a double: of the
  bytes of one, of another such slot, or of eight constant bytes. One of
  them must be more than a constant, since constant bytes alone say
  nothing about what they are.
  -->
  <xsl:function name="eo:encoded" as="xs:string*">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:param name="found" as="xs:string*"/>
    <xsl:variable name="fresh" select="$tree/tree/slot[@type = 'byte[]'][@params = ''][not(@name = $found)][.//return[cast[@from = 'double'] or read[@of = $found]]][every $value in .//return/* satisfies ($value/self::cast[@from = 'double'] or $value/self::read[@of = $found] or $value/self::const[matches(@bytes, '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')])]/@name ! string(.)"/>
    <xsl:sequence select="if (empty($fresh)) then $found else eo:encoded($tree, ($found, $fresh))"/>
  </xsl:function>
  <!-- The value every slot that only renames one stands for, by its name. -->
  <xsl:function name="eo:renames" as="map(xs:string, element())">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:sequence select="map:merge($tree/tree/slot[@params = ''][count(*) = 1]/return/(read[@params = ''] | const | local)[@type = ../../@type] ! map {string(../../@name): .})"/>
  </xsl:function>
  <xsl:mode name="eo:renamed" on-no-match="shallow-copy"/>
  <xsl:template match="slot" mode="eo:renamed">
    <xsl:param name="doubles" as="xs:string*" tunnel="yes"/>
    <xsl:param name="aliases" as="map(xs:string, element())" tunnel="yes"/>
    <xsl:if test="not(map:contains($aliases, @name))">
      <slot name="{@name}" type="{if (@name = $doubles) then 'double' else @type}" params="{@params}">
        <xsl:apply-templates select="*" mode="#current"/>
      </slot>
    </xsl:if>
  </xsl:template>
  <xsl:template match="slot/fork" mode="eo:renamed">
    <xsl:variable name="test" as="element()">
      <xsl:apply-templates select="test/*" mode="#current"/>
    </xsl:variable>
    <xsl:variable name="bits" select="string-join((left/return/const, right/return/const)[@type = 'boolean']/@bytes, ' ')"/>
    <xsl:choose>
      <xsl:when test="$bits = ('FF- 00-', '00- FF-')">
        <return>
          <xsl:sequence select="if ($bits = 'FF- 00-') then $test else eo:negated($test)"/>
        </return>
      </xsl:when>
      <xsl:otherwise>
        <fork>
          <test>
            <xsl:sequence select="$test"/>
          </test>
          <xsl:apply-templates select="left, right" mode="#current"/>
        </fork>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="slot//return" mode="eo:renamed">
    <xsl:param name="doubles" as="xs:string*" tunnel="yes"/>
    <xsl:variable name="value" as="element()">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <return>
      <xsl:sequence select="if (ancestor::slot/@name = $doubles) then eo:cast($value, 'byte[]', 'double') else $value"/>
    </return>
  </xsl:template>
  <xsl:template match="read" mode="eo:renamed">
    <xsl:param name="doubles" as="xs:string*" tunnel="yes"/>
    <xsl:param name="aliases" as="map(xs:string, element())" tunnel="yes"/>
    <xsl:variable name="alias" select="$aliases(string(@of))"/>
    <xsl:choose>
      <xsl:when test="exists($alias)">
        <xsl:apply-templates select="$alias" mode="#current"/>
      </xsl:when>
      <xsl:when test="@of = $doubles">
        <xsl:variable name="value" as="element(read)">
          <read of="{@of}" type="double" params=""/>
        </xsl:variable>
        <xsl:sequence select="eo:cast($value, 'double', 'byte[]')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="."/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <xsl:template match="cast" mode="eo:renamed">
    <xsl:variable name="value" as="element()">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:sequence select="eo:cast($value, @from, @to)"/>
  </xsl:template>
  <xsl:template match="pick" mode="eo:renamed">
    <xsl:variable name="parts" as="element()*">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:sequence select="eo:picking($parts[1], $parts[2], $parts[3])"/>
  </xsl:template>
  <!--
  Bytes compared with bytes, where one side is a double turned into its
  eight bytes and the other is such a double too, or eight constant bytes.
  The bytes of a double are its raw bits, so the raw bits are compared
  instead, with no array made. This still tells the two zeros apart and
  a NaN from a NaN of another payload, since no bit is lost, unlike in
  "==" of two doubles.
  -->
  <xsl:template match="op[@λ = 'L_bytes_eq']" mode="eo:renamed">
    <xsl:variable name="sides" as="element()*">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="$sides/self::cast[@from = 'double'] and (every $side in $sides satisfies ($side/self::cast[@from = 'double'] or $side/self::const[matches(@bytes, '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')]))">
        <bits type="boolean">
          <xsl:sequence select="$sides ! (if (self::cast) then * else .)"/>
        </bits>
      </xsl:when>
      <xsl:otherwise>
        <op λ="{@λ}" type="{@type}">
          <xsl:sequence select="$sides"/>
        </op>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>
  <!-- The negation of a condition. -->
  <xsl:function name="eo:negated" as="element()">
    <xsl:param name="test" as="element()"/>
    <xsl:choose>
      <xsl:when test="$test/self::not">
        <xsl:sequence select="$test/*"/>
      </xsl:when>
      <xsl:otherwise>
        <not type="boolean">
          <xsl:sequence select="$test"/>
        </not>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
