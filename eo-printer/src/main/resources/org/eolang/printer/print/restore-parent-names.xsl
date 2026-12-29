<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="restore-parent-names" version="3.0">
  <!--
  Puts the names of parents back into references (#8227). A parent written
  as "^s" is the void "ρ" that carries the handle "s" in "@local", and the
  parser turns "s.bar" into "ξ.ρ.bar". Here "ξ.ρ.bar" reads "ξ.s.bar" again.

  This runs after every pass that moves an object, such as "inline-cactoos".
  A moved object may land in another formation, and then its "ρ" is another
  parent, which has another name or no name at all. While a reference is all
  "ρ", a pass can move it by counting the "ρ" in it. Once a "ρ" has a name,
  the count is wrong, and "s" silently means the new parent (#10496).
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!--
  Whether some formation of this file names its parent, "[^s …]"
  (R-3.4.13, #8227). Most files name none, so "eo:parent-handled" below
  hands their references back untouched without climbing their ancestors.
  -->
  <xsl:variable name="eo:parents" as="xs:boolean" select="exists(//o[@name=$eo:rho and @base=$eo:empty and @local])"/>
  <!--
  The segments of a reference with the parent handle put back. A reference
  reaches the parent through a run of "ρ" hops: "ξ.ρ" from the
  formation that declares it, one "ρ" more from each formation nested inside
  that one. The hop that leaves such a formation becomes its handle, so
  "ξ.ρ.ρ.bar" reads "ξ.s.ρ.bar" where it is declared and "ξ.ρ.s.bar" one
  formation further in, the way a nested reference to any other handle keeps
  its "ρ" hops in front of the handle. When the run leaves several formations
  that name their parents, each of them takes its own handle, so
  "ξ.ρ.ρ.bar" reads "ξ.t.s.bar" from a formation "[^t]" inside "[^s]": the
  parser reads a chain of handles back one formation per handle (#9245).
  -->
  <xsl:function name="eo:parent-handled" as="xs:string*">
    <xsl:param name="ref" as="element()"/>
    <xsl:param name="segments" as="xs:string*"/>
    <xsl:variable name="scopes" as="element()*" select="if ($eo:parents and $segments[1] = $eo:xi and $segments[2] = $eo:rho) then reverse($ref/ancestor::o[not(@base)]) else ()"/>
    <xsl:sequence select="if (empty($scopes)) then $segments else for $at in 1 to count($segments) return if ($at gt 1 and $at le count($scopes) + 1 and (every $seg in subsequence($segments, 2, $at - 1) satisfies $seg = $eo:rho) and exists($scopes[$at - 1]/o[@name=$eo:rho and @base=$eo:empty and @local])) then string($scopes[$at - 1]/o[@name=$eo:rho and @base=$eo:empty and @local][1]/@local) else $segments[$at]"/>
  </xsl:function>
  <xsl:template match="@base">
    <xsl:attribute name="base" select="string-join(eo:parent-handled(.., tokenize(., '\.')), '.')"/>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
