<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" exclude-result-prefixes="eo" id="const-to-dataized" version="3.0">
  <!--
  Replace @const with dataized.as-bytes
  1. a > b!     => (dataized a).as-bytes > b
  2. x.y z > m! => (dataized (x.y z)).as-bytes > m
  3. 42.plus a! => a nameless const argument; the wrapper gets a cactus
  auto-name (as AutoName does in Java) so vars-float-up floats it up and
  leaves a proper reference, not an empty name that fails to round-trip.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- Generate unique name for an abstract object -->
  <xsl:function name="eo:unique-name">
    <xsl:param name="name"/>
    <xsl:param name="scope"/>
    <xsl:param name="counter"/>
    <xsl:variable name="owner" select="$scope/ancestor-or-self::o[eo:abstract(.)][1]"/>
    <xsl:variable name="unique">
      <xsl:choose>
        <xsl:when test="$counter=0">
          <xsl:value-of select="$name"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:value-of select="concat($name, '-', $counter)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="$scope/o[@name=$unique] or $owner/descendant::o[@name=$unique][ancestor::o[eo:abstract(.)][1] is $owner]">
        <xsl:value-of select="eo:unique-name($name, $scope, $counter + 1)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:value-of select="$unique"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- Template -->
  <xsl:template match="o[@const]">
    <!--
    The name to carry onto the floated .as-bytes wrapper. A const on a
    named binding (a > b!) already has one; a const on an anonymous
    inline argument (42.plus a!) has none, so we synthesise a cactus
    auto-name from the source coordinates (mirrors AutoName in Java).
    -->
    <xsl:variable name="cname">
      <xsl:choose>
        <xsl:when test="@name and @name != ''">
          <xsl:value-of select="@name"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:value-of select="concat('a🌵', @line, '-', @pos)"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <o>
      <xsl:attribute name="base" select="'.as-bytes'"/>
      <xsl:attribute name="name" select="$cname"/>
      <xsl:attribute name="line" select="@line"/>
      <xsl:attribute name="pos" select="@pos"/>
      <xsl:if test="@as">
        <xsl:attribute name="as" select="@as"/>
      </xsl:if>
      <!--
      "float-up" (put here by "wrap-applications" on the formation that
      precedes a pipe inside an argument block) names the slot of the
      enclosing application, and after this template that slot holds the
      wrapper, not the object inside it. Sending the marker down with the
      rest of the attributes would make "vars-float-up" hoist the object
      out of "Φ.dataized" and leave the wrapper with no argument, while
      the slot stayed where it was (#9299).
      -->
      <xsl:if test="@float-up">
        <xsl:attribute name="float-up"/>
      </xsl:if>
      <o>
        <xsl:attribute name="base" select="'Φ.dataized'"/>
        <xsl:attribute name="line" select="@line"/>
        <xsl:attribute name="pos" select="@pos"/>
        <o>
          <!--
          @local (the file-local handle, R-3.10.12) belongs to the object
          the author actually marked with ">> name" - here, the reference
          nested inside Φ.dataized - not to the synthetic .as-bytes wrapper
          this template floats above it. resolve-local-names has already
          run and resolved every reference against that handle by the time
          this template fires, but it deliberately leaves the "@local"
          marker itself in place on the declaring object so that later
          passes (the printer, see #5563) can recover the readable handle;
          moving it up to the wrapper would strand it on a node the handle
          was never written on. So "local" is left out of this exclusion
          list and travels with the rest of the node's attributes onto the
          nested copy below.
          -->
          <xsl:for-each select="@*[name()!='const' and name()!='name' and name()!='as' and name()!='float-up']">
            <xsl:attribute name="{name()}">
              <xsl:value-of select="."/>
            </xsl:attribute>
          </xsl:for-each>
          <xsl:if test="eo:abstract(.)">
            <!--
            Phi stays on the wrapper: appending a suffix to it would make
            an invalid XMIR name. Give its hidden formation a cactus name,
            as for other anonymous formations, so the printer can inline it.
            -->
            <xsl:variable name="hidden" select="if ($cname = $eo:phi) then concat('a', $eo:cactoos, @line, '-', @pos) else $cname"/>
            <xsl:attribute name="name">
              <xsl:value-of select="eo:unique-name($hidden, ./parent::o, if (@name and @name != '') then 0 else 1)"/>
            </xsl:attribute>
          </xsl:if>
          <xsl:for-each select="o">
            <xsl:apply-templates select="."/>
          </xsl:for-each>
        </o>
      </o>
    </o>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
