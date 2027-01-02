<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="directories" version="3.0">
  <!--
  Makes a "class" out of "Q", and out of every directory that has no object of
  its own name. Inside are the objects it knows, and the next sheets make Java
  out of it, as they do for a formation.

  The "objects" are the top objects of all files of a program, as the sheets
  for one file left them. One that has a class is an "o" with @gives, and any
  other is an "o" with everything that is inside of it.

  A directory that has an object is not here, because its files are parts of
  this object by now. A directory inside a directory is an object of the outer
  one: "Q" knows "a", "a" knows "b", and "b" knows what is in "a/b".

  The objects go by the alphabet, so the result doesn't depend on the order in
  which the files came. The runtime makes "Q" when a program starts, and this
  is what "at-start" in @made means.
  -->
  <xsl:import href="/org/eolang/lowering/_class-names.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The directory of a file, like "a.b", or an empty name if the file is in no directory. -->
  <xsl:function name="eo:directory" as="xs:string">
    <xsl:param name="file" as="element(object)"/>
    <xsl:sequence select="string($file/metas/meta[head = 'package']/tail)"/>
  </xsl:function>
  <!-- The directory and all those around it: "", "a" and "a.b" for "a.b". -->
  <xsl:function name="eo:around" as="xs:string+">
    <xsl:param name="directory" as="xs:string"/>
    <xsl:variable name="names" select="tokenize($directory, '\.')"/>
    <xsl:sequence select="for $depth in 0 to count($names) return string-join(subsequence($names, 1, $depth), '.')"/>
  </xsl:function>
  <xsl:function name="eo:directory-class" as="xs:string">
    <xsl:param name="directory" as="xs:string"/>
    <xsl:sequence select="eo:java-file(string-join(for $name in tokenize($directory, '\.') return eo:java-class($name), '$'))"/>
  </xsl:function>
  <xsl:template match="objects">
    <xsl:variable name="files" select="object"/>
    <xsl:variable name="directories" select="distinct-values(('', $files/eo:around(eo:directory(.))))"/>
    <object>
      <xsl:for-each select="$directories">
        <xsl:sort select="."/>
        <xsl:variable name="directory" select="."/>
        <xsl:variable name="objects" as="element(o)*">
          <xsl:sequence select="$files[eo:directory(.) = $directory]/o"/>
          <xsl:for-each select="$directories[. != '' and eo:around(.)[last() - 1] = $directory]">
            <o name="{tokenize(., '\.')[last()]}" made="once" gives="{eo:directory-class(.)}.ORIGINAL"/>
          </xsl:for-each>
        </xsl:variable>
        <class eo="{if (. = '') then 'Q' else .}" java="{if (. = '') then 'Q' else eo:directory-class(.)}" made="{if (. = '') then 'at-start' else 'once'}">
          <xsl:perform-sort select="$objects">
            <xsl:sort select="@name"/>
          </xsl:perform-sort>
        </class>
      </xsl:for-each>
    </object>
  </xsl:template>
</xsl:stylesheet>
