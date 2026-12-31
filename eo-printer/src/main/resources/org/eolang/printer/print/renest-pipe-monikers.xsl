<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="xs eo" id="renest-pipe-monikers" version="3.0">
  <!--
  Puts a named formation back right above the one `| args` pipe that applies
  it (#5732). A pipe applies the line right above it, and the parser turns
  it into an application whose "@base" names that line and that keeps a
  "@pipe" marker (#5684). The parser also lifts every `> name` binding into
  the formation that encloses it, wherever the binding is written, so a
  formation written right above its pipe inside an argument block ends up in
  the owner's body, away from the pipe. The pipe then prints as an ordinary
  application `name args`, and the compact spelling is lost.
  "to-eo-tree" prints the `|` only when the formation is the sibling right
  above the pipe. This pass makes it one: a formation read by nothing but one
  pipe, and not standing right above that pipe already, is copied in front
  of the pipe, and the lifted original is dropped. Both spellings parse to
  the same XMIR, since the parser lifts the copy back.
  Only a formation with a single reader, the pipe itself, is moved: a second
  reader would stay in the body of the owner and would read the copy from
  outside the argument block it landed in. A `>>` handle, a const and a
  formation with an auto-generated name are left where they are, since
  "inline-cactoos" and "merge-monikers" place those two themselves and
  inline the third at its use.
  -->
  <xsl:import href="/org/eolang/parser/_funcs.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The prefix of every auto-generated name, as in "merge-monikers". -->
  <xsl:variable name="eo:cactus-name" select="concat('a', $eo:cactoos)"/>
  <!-- The `ξ.` root every local reference carries. -->
  <xsl:variable name="eo:xi-dot" select="concat($eo:xi, '.')"/>
  <!--
  The first name of a reference rooted at `ξ`, or an empty string for any
  other base: `ξ.hello` gives `hello`, while `ξ.ρ.hello` and `ξ.hello.tail`
  give `ρ` and `hello.tail`, so neither reads as a reference to `hello`.
  -->
  <xsl:function name="eo:ref-name" as="xs:string">
    <xsl:param name="base" as="xs:string"/>
    <xsl:sequence select="if (starts-with($base, $eo:xi-dot)) then tokenize(substring-after($base, $eo:xi-dot), '\.')[1] else ''"/>
  </xsl:function>
  <!--
  Every reference, indexed by the formation that owns it directly and by the
  name it reads, so a formation asks for its readers once, as in
  "merge-monikers". A reference inside a nested formation belongs to that
  formation in the index, not to the owner, so it is not a reader.
  -->
  <xsl:key name="pipe-reader" match="o[exists(@base)]" use="concat(generate-id(ancestor::o[eo:abstract(.)][1]), ' ', eo:ref-name(@base))"/>
  <!--
  Whether `$attr` is a named formation this pass may move: abstract, named
  by the author rather than by the compiler, and neither `φ`, a void, a
  test, a `>>` handle nor a const, inside a formation.
  -->
  <xsl:function name="eo:pipe-binding" as="xs:boolean">
    <xsl:param name="attr" as="element()"/>
    <xsl:sequence select="eo:abstract($attr/..) and not(starts-with($attr/@name, $eo:cactus-name)) and $attr/@name != $eo:phi and not(eo:void($attr)) and not(eo:test-attr($attr)) and empty($attr/(@local, @const))"/>
  </xsl:function>
  <!--
  The pipe that `$attr` was lifted away from: the only reader of a formation
  this pass may move, when that reader is a pipe not standing right below the
  formation. Nothing, when the formation has other readers or no pipe.
  -->
  <xsl:function name="eo:lost-pipe" as="element()?">
    <xsl:param name="attr" as="element()"/>
    <xsl:variable name="readers" select="if (eo:abstract($attr) and exists($attr/@name) and eo:pipe-binding($attr)) then key('pipe-reader', concat(generate-id($attr/..), ' ', $attr/@name), root($attr)) else ()"/>
    <xsl:sequence select="if (count($readers) = 1 and exists($readers[1]/@pipe) and not($readers[1]/preceding-sibling::o[1] is $attr)) then $readers[1] else ()"/>
  </xsl:function>
  <!--
  The formation `$ref` is the lost pipe of, or nothing when `$ref` is none:
  looked for among the attributes of the formation that owns `$ref`, since
  the pipe may sit deep inside an argument block of that formation.
  -->
  <xsl:function name="eo:lifted-formation" as="element()?">
    <xsl:param name="ref" as="element()"/>
    <xsl:variable name="owner" select="$ref/ancestor::o[eo:abstract(.)][1]"/>
    <xsl:for-each select="$owner/o[eo:abstract(.) and exists(@name)]">
      <xsl:if test="eo:lost-pipe(.) is $ref">
        <xsl:sequence select="."/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
  <!-- The formation goes right in front of its pipe, and the pipe follows it. -->
  <xsl:template match="o[@pipe and exists(eo:lifted-formation(.))]" priority="1">
    <xsl:variable name="formation" select="eo:lifted-formation(.)"/>
    <xsl:for-each select="$formation">
      <xsl:copy>
        <xsl:apply-templates select="@*|node()"/>
      </xsl:copy>
    </xsl:for-each>
    <xsl:copy>
      <xsl:apply-templates select="@*|node()"/>
    </xsl:copy>
  </xsl:template>
  <!-- The lifted original is dropped, since its copy stands above the pipe. -->
  <xsl:template match="o[eo:abstract(.) and exists(@name) and exists(eo:lost-pipe(.))]" priority="1"/>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
