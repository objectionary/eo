<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_versions" version="3.0">
  <xsl:key name="eo:application" match="o[o[@as]]" use="@base"/>
  <xsl:variable name="eo:tops" select="$eo:sources ! document(.)/object/o[eo:formation(.)]"/>
  <xsl:variable name="eo:candidates" select="$eo:tops[@loc = $eo:skipped[@reason = 'opaque']/@loc][empty(o[@name = 'ρ'])][empty(o[not(@base = '∅' or @name = 'φ')])][empty(.//o[eo:formation(.)])]"/>
  <xsl:variable name="eo:versions" as="element(version)*" select="eo:ordered($eo:candidates, ())"/>
  <xsl:function name="eo:ordered" as="element(version)*">
    <xsl:param name="pending" as="element(o)*"/>
    <xsl:param name="known" as="element(version)*"/>
    <xsl:variable name="called" select="$pending//o[o[@as]]/@base"/>
    <xsl:variable name="ready" select="$pending[not(@loc = $called)]"/>
    <xsl:sequence select="if (empty($ready)) then $known else eo:ordered($pending except $ready, ($known, $ready ! eo:versions(., $known)))"/>
  </xsl:function>
  <xsl:function name="eo:versions" as="element(version)*">
    <xsl:param name="form" as="element(o)"/>
    <xsl:param name="known" as="element(version)*"/>
    <xsl:variable name="loc" select="$form/@loc"/>
    <xsl:variable name="calls" select="$eo:sources ! key('eo:application', $loc, document(.))"/>
    <xsl:variable name="requests" as="element(request)*">
      <xsl:for-each select="$calls[count(o) = count(eo:voids($form))]">
        <xsl:variable name="site" select="."/>
        <xsl:variable name="direct" select="eo:request($form, ., ())"/>
        <xsl:variable name="callers" select="$known[@owner = $site/ancestor::o/@loc]"/>
        <xsl:sequence select="if (exists($direct)) then $direct else $callers ! eo:request($form, $site, .)"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:for-each-group select="$requests" group-by="arg/@type" composite="yes">
      <xsl:if test="last() le 8">
        <version owner="{$loc}" loc="{$loc}.s🌵{position()}" name="s🌵{position()}">
          <xsl:sequence select="arg, current-group()/site"/>
        </version>
      </xsl:if>
    </xsl:for-each-group>
  </xsl:function>
  <xsl:function name="eo:request" as="element(request)?">
    <xsl:param name="form" as="element(o)"/>
    <xsl:param name="call" as="element(o)"/>
    <xsl:param name="caller" as="element(version)?"/>
    <xsl:variable name="args" as="element(arg)*">
      <xsl:for-each select="eo:voids($form)">
        <xsl:variable name="arg" select="$call/o[@as = current()/@name][last() = 1]"/>
        <xsl:variable name="bound" select="$caller/arg['ξ.' || @name = $arg[empty(o)]/@base]/@type"/>
        <xsl:variable name="type" select="($bound, $arg/@loc[empty(key('eo:row', ., $eo:answers)/(terminator | set/terminator))] ! eo:exact(.))[1]"/>
        <xsl:if test="$type = ('Φ.number', 'Φ.string', 'Φ.bytes') or exists($eo:tops[@loc = $type][empty(eo:voids(.))][not(eo:stubbed(.))])">
          <arg name="{@name}" type="{$type}"/>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:if test="count($args) = count(eo:voids($form))">
      <request>
        <xsl:sequence select="$args"/>
        <site loc="{$call/@loc}" caller="{$caller/@loc}"/>
      </request>
    </xsl:if>
  </xsl:function>
  <xsl:variable name="eo:copies" as="element(o)*">
    <xsl:for-each select="$eo:versions">
      <o name="{@name}" loc="{@loc}">
        <xsl:apply-templates select="$eo:tops[@loc = current()/@owner]/(@line | @pos | o)" mode="eo:version">
          <xsl:with-param name="version" select="." tunnel="yes"/>
        </xsl:apply-templates>
      </o>
    </xsl:for-each>
  </xsl:variable>
  <xsl:mode name="eo:version" on-no-match="shallow-copy"/>
  <xsl:template match="o/@loc" mode="eo:version">
    <xsl:param name="version" as="element(version)" tunnel="yes"/>
    <xsl:attribute name="loc" select="$version/@loc || substring-after(., $version/@owner)"/>
  </xsl:template>
  <xsl:template match="o/@base" mode="eo:version">
    <xsl:param name="version" as="element(version)" tunnel="yes"/>
    <xsl:variable name="target" select="$eo:versions[site[@loc = current()/../@loc][@caller = $version/@loc]]"/>
    <xsl:attribute name="base" select="($target/@loc, .)[1]"/>
  </xsl:template>
  <xsl:template match="object/o[@loc = $eo:versions/@owner]" mode="eo:stubbing">
    <xsl:copy>
      <xsl:sequence select="@*, node(), $eo:copies[@loc = $eo:versions[@owner = current()/@loc]/@loc]"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
