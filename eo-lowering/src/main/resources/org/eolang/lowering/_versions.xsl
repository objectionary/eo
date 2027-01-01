<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_versions" version="3.0">
  <xsl:key name="eo:application" match="o[o[@as]]" use="eo:target(.)"/>
  <xsl:variable name="eo:tops" select="$eo:sources ! document(.)/object/o[eo:formation(.)]"/>
  <xsl:variable name="eo:methods" select="$eo:tops[not(eo:stubbed(.))]/o[o[@name = 'ρ'][@base = '∅']][@loc = $eo:skipped[@reason = 'opaque']/@loc]"/>
  <xsl:variable name="eo:candidates" select="($eo:tops[empty(o[@name = 'ρ'])][@loc = $eo:skipped[@reason = 'opaque']/@loc], $eo:methods[eo:plantable(../@loc, 'ρ')])[empty(o[not(@base = '∅' or @name = 'φ' or (../../self::o and starts-with(@name, 'a🌵')))])][empty(.//o[eo:formation(.)])]"/>
  <xsl:variable name="eo:blocked" select="$eo:methods[not(eo:plantable(../@loc, 'ρ'))][empty(../o[@name = 'ρ'] | ..//o[@name = 'λ'])][empty(eo:unknown(eo:voids(.)[@name != 'ρ']))]"/>
  <xsl:variable name="eo:owners" select="$eo:blocked/.."/>
  <xsl:function name="eo:target" as="xs:string?">
    <xsl:param name="call" as="element(o)"/>
    <xsl:variable name="read" select="key('eo:read', $call/@loc, $eo:facts)[1]"/>
    <xsl:variable name="receiver" select="$read/@of ! eo:exact(.)"/>
    <xsl:sequence select="if ($call/@base = $eo:tops/@loc) then $call/@base else if (exists($receiver) and ends-with($call/@base, '.' || $read/@name)) then $receiver || '.' || $read/@name else ()"/>
  </xsl:function>
  <xsl:variable name="eo:versions" as="element(version)*" select="eo:ordered($eo:candidates, ()), $eo:owners ! eo:versions(., ())"/>
  <xsl:variable name="eo:sites" select="$eo:versions[@λ]/site[@caller = '']"/>
  <xsl:function name="eo:ordered" as="element(version)*">
    <xsl:param name="pending" as="element(o)*"/>
    <xsl:param name="known" as="element(version)*"/>
    <xsl:variable name="called" select="$pending//o[o[@as]] ! eo:target(.)"/>
    <xsl:variable name="ready" select="$pending[not(@loc = $called)]"/>
    <xsl:sequence select="if (empty($ready)) then $known else eo:ordered($pending except $ready, ($known, $ready ! eo:versions(., $known)))"/>
  </xsl:function>
  <xsl:function name="eo:versions" as="element(version)*">
    <xsl:param name="form" as="element(o)"/>
    <xsl:param name="known" as="element(version)*"/>
    <xsl:variable name="loc" select="$form/@loc"/>
    <xsl:variable name="host" select="($form/parent::o/@loc, $loc)[1]"/>
    <xsl:variable name="voids" select="eo:voids($form)[@name != 'ρ']"/>
    <xsl:variable name="calls" select="$eo:sources ! key('eo:application', $loc, document(.))"/>
    <xsl:variable name="requests" as="element(request)*">
      <xsl:for-each select="$calls[count(o[@as]) = count($voids)]">
        <xsl:variable name="site" select="."/>
        <xsl:variable name="direct" select="eo:request($voids, ., ())"/>
        <xsl:variable name="callers" select="$known[@owner = $site/ancestor::o/@loc]"/>
        <xsl:sequence select="if (exists($direct)) then $direct else $callers ! eo:request($voids, $site, .)"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:for-each-group select="$requests" group-by="arg/@type" composite="yes">
      <xsl:if test="last() le 8">
        <xsl:variable name="name" select="'s🌵' || (if ($form/parent::o) then $form/@name || '-' else '') || position()"/>
        <version owner="{$loc}" host="{$host}" loc="{$host}.{$name}" name="{$name}">
          <xsl:if test="$loc = 'Φ.number.eq' and $host = 'Φ.number' and count(arg) = 1 and arg[@name = 'v🌵b'][@type = 'Φ.number'] and eo:answer($loc) = 'bool' and not('L_number_eq' = $eo:declared-lambdas)">
            <xsl:attribute name="λ">L_number_eq</xsl:attribute>
          </xsl:if>
          <xsl:sequence select="arg"/>
          <xsl:for-each select="$eo:blocked[../@loc = $loc]">
            <method loc="{$host}.{$name}.{@name}" name="{@name}" owner="{@loc}">
              <xsl:for-each select="eo:voids(.)[@name != 'ρ']">
                <arg name="{@name}" type="{eo:holds(../@loc, @name)}"/>
              </xsl:for-each>
            </method>
          </xsl:for-each>
          <xsl:for-each select="current-group()/site">
            <site loc="{@loc}" caller="{@caller}" base="{if ($form/parent::o) then replace(@base, '[^.]+$', $name) else $host || '.' || $name}"/>
          </xsl:for-each>
        </version>
      </xsl:if>
    </xsl:for-each-group>
  </xsl:function>
  <xsl:function name="eo:request" as="element(request)?">
    <xsl:param name="voids" as="element(o)*"/>
    <xsl:param name="call" as="element(o)"/>
    <xsl:param name="caller" as="element(version)?"/>
    <xsl:variable name="args" as="element(arg)*">
      <xsl:for-each select="$voids">
        <xsl:variable name="arg" select="$call/o[@as = current()/@name][last() = 1]"/>
        <xsl:variable name="bound" select="$caller/arg['ξ.' || @name = $arg[empty(o)]/@base]/@type"/>
        <xsl:variable name="type" select="($bound, $arg/@loc[empty(key('eo:row', ., $eo:answers)/(terminator | set/terminator))] ! eo:exact(.))[1]"/>
        <xsl:if test="$type = ('Φ.number', 'Φ.string', 'Φ.bytes') or (if (../@loc = $eo:owners/@loc) then $type = 'Φ.tuple' and exists(eo:tuple()) else exists($eo:tops[@loc = $type][empty(eo:voids(.))][not(eo:stubbed(.))]))">
          <arg name="{@name}" type="{$type}"/>
        </xsl:if>
      </xsl:for-each>
    </xsl:variable>
    <xsl:if test="count($args) = count($voids)">
      <request>
        <xsl:sequence select="$args"/>
        <site loc="{$call/@loc}" caller="{$caller/@loc}" base="{$call/@base}"/>
      </request>
    </xsl:if>
  </xsl:function>
  <xsl:variable name="eo:copies" as="element(o)*">
    <xsl:for-each select="$eo:versions">
      <o name="{@name}" loc="{@loc}">
        <xsl:apply-templates select="($eo:candidates, $eo:owners)[@loc = current()/@owner]/(@line | @pos | o)" mode="eo:version">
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
    <xsl:variable name="target" select="$eo:versions/site[@loc = current()/../@loc][@caller = $version/@loc]"/>
    <xsl:attribute name="base" select="($target/@base, .)[1]"/>
  </xsl:template>
  <xsl:template match="object/o[@loc = $eo:versions/@host]" mode="eo:stubbing">
    <xsl:copy>
      <xsl:apply-templates select="@* | node()" mode="eo:stubbing"/>
      <xsl:apply-templates select="$eo:copies[@loc = $eo:versions[@host = current()/@loc]/@loc]" mode="eo:stubbing"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
