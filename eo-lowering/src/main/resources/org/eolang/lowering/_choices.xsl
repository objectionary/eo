<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="_choices" version="3.0">
  <!--
  Here we find an atom that only chooses one of two objects, as the body
  "if." of a list does. The lambda of such an atom makes a lazy object and
  nothing else, and the first reader of that object makes the choice. In
  EO all readers of a body share one object, so the transpiler may keep
  the lazy object for all of them, and the attribute "choice" of the atom
  tells it so. Any other atom gets no such mark, since it may keep the
  data it reads, and a reader that comes later would get old data.
  -->
  <!--
  Whether the atom of this tree only chooses an object: its lambda returns
  the lazy fork of the root and does nothing else, and neither side of the
  fork reads data. The condition does read data, but only once, when the
  first reader comes, and so does EO.
  -->
  <xsl:function name="eo:choosing-only" as="xs:boolean">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:variable name="sides" select="$tree/tree/main[count(*) = 1]/return/lazy/pick/*[position() gt 1]"/>
    <xsl:variable name="slots" select="key('eo:slots', eo:touching($tree, $sides/descendant-or-self::read/@of ! string(.), ()), $tree)"/>
    <xsl:sequence select="exists($sides) and exists((eo:object-root($eo:run), eo:choice-root($eo:run))) and (every $slot in $slots satisfies $slot[@params = ''][count(*) = 1]/return) and (every $node in ($sides, $slots/return/*)/descendant-or-self::* satisfies eo:building($node))"/>
  </xsl:function>
  <!-- Whether a node of a value only builds an object, and reads no data for it. -->
  <xsl:function name="eo:building" as="xs:boolean">
    <xsl:param name="node" as="element()"/>
    <xsl:sequence select="exists($node/(self::call | self::take | self::lazy | self::self | self::raw | self::const | self::read[@type = 'Phi']))"/>
  </xsl:function>
  <!--
  The tree where an attribute is taken off an object only when a reader
  asks for it, as EO does. Otherwise the choice would take the attribute
  right away, and all readers would share what the object was back then. A
  void of the formation and an object of the world are the same at any time,
  so they are taken as before, and so is an attribute that is dataized at
  the very place it is taken.
  -->
  <xsl:function name="eo:dispatching" as="document-node()">
    <xsl:param name="tree" as="document-node()"/>
    <xsl:apply-templates select="$tree" mode="eo:dispatching"/>
  </xsl:function>
  <xsl:mode name="eo:dispatching" on-no-match="shallow-copy"/>
  <xsl:template match="take[not(self | raw)][not(ancestor::cast)]" mode="eo:dispatching">
    <xsl:variable name="object" as="element()">
      <xsl:apply-templates select="*" mode="#current"/>
    </xsl:variable>
    <xsl:sequence select="eo:calling('new PhDispatch', ($object, eo:quoted(@name)))"/>
  </xsl:template>
</xsl:stylesheet>
