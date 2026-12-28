<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_literals" version="3.0">
  <!--
  Here we write data as nodes: bytes as a constant of the type a reader
  wants, a value of one type read as another one, and the bytes of a
  message as a Java string, which must be text in UTF-8.
  -->
  <!--
  The bytes of a message the protocol names by the meta of its record, as
  phino writes bytes, or nothing when the message is not the record that
  applies "Φ.string" to the record of literal bytes alone, which is how
  phino writes a string literal. Either meta may also be an alias of the
  meta of its record.
  -->
  <xsl:function name="eo:octets" as="xs:string?">
    <xsl:param name="message" as="xs:string"/>
    <xsl:variable name="string" select="eo:record($message)[@of = 'Φ.string' and count(*) = 1]/meta[@attr = 'φ']"/>
    <xsl:variable name="bytes" select="normalize-space((if (exists($string)) then eo:record(normalize-space($string)) else ())[@of = 'Φ.bytes' and count(*) = 1]/datum[@attr = 'φ'])"/>
    <xsl:if test="matches($bytes, '^(--|[0-9A-F]{2}-|[0-9A-F]{2}(-[0-9A-F]{2})+)$')">
      <xsl:sequence select="$bytes"/>
    </xsl:if>
  </xsl:function>
  <!-- The value of a byte written as two hexadecimal digits. -->
  <xsl:function name="eo:octet" as="xs:integer">
    <xsl:param name="octet" as="xs:string"/>
    <xsl:sequence select="fold-left(string-to-codepoints(upper-case($octet)), 0, function($n, $c) { $n * 16 + string-length(substring-before('0123456789ABCDEF', codepoints-to-string($c))) })"/>
  </xsl:function>
  <!-- The code points of bytes read as text in UTF-8, with -1 where they are no such text. -->
  <xsl:function name="eo:text" as="xs:integer*">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:sequence select="eo:utf8(tokenize($bytes, '-')[. != ''] ! eo:octet(.))"/>
  </xsl:function>
  <!--
  The code points of octets in UTF-8, ending with -1 where the octets stop
  being such text: an octet that starts no character, a character cut short
  or written longer than it needs, a surrogate, or a code point past the
  last one.
  -->
  <xsl:function name="eo:utf8" as="xs:integer*">
    <xsl:param name="octets" as="xs:integer*"/>
    <xsl:variable name="lead" select="head($octets)"/>
    <xsl:variable name="size" select="if (empty($lead)) then 0 else if ($lead lt 128) then 1 else if ($lead lt 192) then -1 else if ($lead lt 224) then 2 else if ($lead lt 240) then 3 else if ($lead lt 248) then 4 else -1"/>
    <xsl:choose>
      <xsl:when test="$size = 0"/>
      <xsl:when test="$size = -1">
        <xsl:sequence select="-1"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="rest" select="subsequence($octets, 2, $size - 1)"/>
        <xsl:variable name="code" select="fold-left($rest, $lead mod (128, 32, 16, 8)[$size], function($c, $o) { $c * 64 + $o mod 64 })"/>
        <xsl:choose>
          <xsl:when test="count($rest) lt $size - 1 or (some $o in $rest satisfies $o idiv 64 != 2) or $code lt (0, 128, 2048, 65536)[$size] or $code gt 1114111 or ($code ge 55296 and $code le 57343)">
            <xsl:sequence select="-1"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:sequence select="($code, eo:utf8(subsequence($octets, $size + 1)))"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The escapes of the characters a Java string literal cannot hold as they
  are: a quote, a backslash, the ends of a line, a tab, and the two
  characters XML cannot hold, which Java reads as escapes before anything
  else, where they do no harm.
  -->
  <xsl:variable name="eo:escapes" as="map(xs:integer, xs:string)" select="map {9: '\t', 10: '\n', 13: '\r', 34: '\&quot;', 92: '\\', 65534: '\uFFFE', 65535: '\uFFFF'}"/>
  <!--
  The bytes of a message, as the body of a Java string literal. Any other
  control character becomes an octal escape of three digits, since Java
  reads a "\u" escape before it splits the source into lines.
  -->
  <xsl:function name="eo:message" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:sequence select="string-join(eo:text($bytes) ! (if (map:contains($eo:escapes, .)) then $eo:escapes(.) else if (. lt 32 or . = 127) then concat('\', . idiv 64, . idiv 8 mod 8, . mod 8) else codepoints-to-string(.)), '')"/>
  </xsl:function>
  <!--
  The longest data written as an array literal. Java compiles every element
  of such an array to about seven bytes of bytecode, and a method can hold
  no more than 64KB of it, so a longer one goes into string constants and is
  turned back into bytes at runtime, the way the transpiler does it (#9344).
  -->
  <xsl:variable name="eo:inline" select="256"/>
  <!--
  How many bytes go into one string constant. A constant takes at most two
  bytes of the class file per byte of data, and must fit into 65535 of them.
  -->
  <xsl:variable name="eo:chunk" select="1024"/>
  <!--
  One byte of data, written as a character of a Java string literal. Any
  character the source cannot hold becomes an octal escape of three digits,
  since Java reads a "\u" escape before it splits the source into lines.
  -->
  <xsl:function name="eo:java-char" as="xs:string">
    <xsl:param name="octet" as="xs:string"/>
    <xsl:variable name="code" select="eo:octet($octet)"/>
    <xsl:sequence select="if ($code = (34, 92)) then '\' || codepoints-to-string($code) else if ($code ge 32 and $code le 126) then codepoints-to-string($code) else '\' || $code idiv 64 || $code idiv 8 mod 8 || $code mod 8"/>
  </xsl:function>
  <!--
  The Java literal of bytes, as a value of a type. A double is the number
  phino wrote next to the same bytes in the protocol, the shortest decimal
  that reads back as the same double, with the suffix "d", so that a reader
  sees at once that it is a double. It is the bits themselves when phino
  wrote no such number, or wrote one that is not finite.
  -->
  <xsl:function name="eo:literal-of" as="element()">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:param name="want" as="xs:string"/>
    <xsl:variable name="octets" select="tokenize($bytes, '-')[. != '']"/>
    <xsl:choose>
      <xsl:when test="not(matches($bytes, '^(--|([0-9A-Fa-f]{2}-)+|[0-9A-Fa-f]{2}(-[0-9A-Fa-f]{2})+)$'))">
        <xsl:sequence select="eo:taint('literal', concat('The constant ', $bytes, ' of the entry ', $number, ' is not bytes'))"/>
      </xsl:when>
      <xsl:when test="$want = 'Phi'">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:literal-of($bytes, 'byte[]'))"/>
      </xsl:when>
      <xsl:when test="$want = 'double' and count($octets) = 8">
        <xsl:variable name="number" select="string(key('eo:number', upper-case($bytes), $eo:doc)[1]/@number)"/>
        <xsl:sequence select="eo:const($want, $bytes, if (matches($number, '^-?[0-9]+\.[0-9]+(e-?[0-9]+)?$')) then $number || 'd' else 'Double.longBitsToDouble(0x' || upper-case(string-join($octets, '')) || 'L)')"/>
      </xsl:when>
      <xsl:when test="$want = 'boolean' and upper-case($bytes) = ('FF-', '00-')">
        <xsl:sequence select="eo:const($want, $bytes, if (upper-case($bytes) = 'FF-') then 'true' else 'false')"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]' and empty($octets)">
        <xsl:sequence select="eo:const($want, $bytes, 'new byte[0]')"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]' and count($octets) gt $eo:inline">
        <xsl:sequence select="eo:const($want, $bytes, 'String.join(&quot;&quot;, ' || string-join((0 to (count($octets) - 1) idiv $eo:chunk) ! ('&quot;' || string-join(subsequence($octets, . * $eo:chunk + 1, $eo:chunk) ! eo:java-char(.), '') || '&quot;'), ', ') || ').getBytes(java.nio.charset.StandardCharsets.ISO_8859_1)')"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]'">
        <xsl:sequence select="eo:const($want, $bytes, 'new byte[] {' || string-join($octets ! ('(byte) 0x' || upper-case(.)), ', ') || '}')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('literal', concat('The constant ', $bytes, ' of the entry ', $number, ' is no ', $want))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The node of a value of one type, read as a value of another one. A
  double read as an object becomes the object of its eight bytes, not a
  number, since a symbol stands for the bytes an object dataizes to. A
  constant is written as a constant of the other type, and a value read
  back as the type it was turned out of is that value, since no bit is
  lost on the way.
  -->
  <xsl:function name="eo:cast" as="element()">
    <xsl:param name="value" as="element()"/>
    <xsl:param name="from" as="xs:string"/>
    <xsl:param name="to" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$from = $to">
        <xsl:sequence select="$value"/>
      </xsl:when>
      <xsl:when test="$to = 'Phi'">
        <xsl:sequence select="eo:calling('new Data.ToPhi', eo:cast($value, $from, 'byte[]'))"/>
      </xsl:when>
      <xsl:when test="$from = 'boolean' and $to = 'double'">
        <xsl:sequence select="eo:cast(eo:cast($value, $from, 'byte[]'), 'byte[]', $to)"/>
      </xsl:when>
      <xsl:when test="$value[self::cast][@from = $to][@to = $from][@from = ('double', 'boolean')]">
        <xsl:sequence select="$value/*"/>
      </xsl:when>
      <xsl:when test="$value[self::const][$to = 'byte[]' or ($to = 'double' and matches(@bytes, '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')) or ($to = 'boolean' and @bytes = ('FF-', '00-'))]">
        <xsl:sequence select="eo:literal-of($value/@bytes, $to)"/>
      </xsl:when>
      <xsl:when test="$from = 'Phi' or ($from = 'byte[]' and $to = ('double', 'boolean')) or ($from = ('double', 'boolean') and $to = 'byte[]')">
        <cast from="{$from}" to="{$to}" type="{$to}">
          <xsl:sequence select="$value"/>
        </cast>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint('literal', concat('The ', $from, ' ', eo:printed($value), ' of the entry ', $number, ' is read as a ', $to))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
</xsl:stylesheet>
