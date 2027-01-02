<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo xs" id="long-bytes" version="3.0">
  <!--
  Turns the "bytes" inside a "ready" into Java. Usually it is a list, such as
  "Literal.bytes((byte) 0x01, (byte) 0x02)".

  Java needs seven bytes of code for each byte of this list and has 65535 of
  them for one method. If all lists of a method don't fit there together, they
  become strings, where every byte is a character. A string isn't a part of the
  method, and it is turned back into bytes when the program runs.
  -->
  <xsl:import href="/org/eolang/maven/transpile/_octets.xsl"/>
  <xsl:import href="/org/eolang/maven/transpile/_java-text.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- How many bytes of data one method may have. Java stops at about 9300 of them if nothing else is there, and the rest is for everything else. -->
  <xsl:variable name="limit" as="xs:integer" select="9000"/>
  <xsl:key name="together" match="bytes" use="generate-id(eo:place(.))"/>
  <!-- The object whose Java goes to the same method: an argument that has something inside always waits in a method of its own. -->
  <xsl:function name="eo:place" as="element()">
    <xsl:param name="bytes" as="element(bytes)"/>
    <xsl:sequence select="$bytes/ancestor::*[self::attr or self::o[@as]][1]"/>
  </xsl:function>
  <xsl:template match="ready/bytes">
    <xsl:variable name="octets" select="eo:octets(.)"/>
    <xsl:variable name="all" select="sum(key('together', generate-id(eo:place(.)))/count(eo:octets(.)))"/>
    <xsl:value-of select="concat('Literal.bytes(', if ($all gt $limit) then concat(eo:java-pieces($octets), '.getBytes(java.nio.charset.StandardCharsets.ISO_8859_1)') else string-join(for $octet in tokenize(., '-')[. != ''] return concat('(byte) 0x', $octet), ', '), ')')"/>
  </xsl:template>
  <xsl:template match="node()|@*">
    <xsl:copy>
      <xsl:apply-templates select="node()|@*"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
