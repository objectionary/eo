<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:xs="http://www.w3.org/2001/XMLSchema" xmlns:map="http://www.w3.org/2005/xpath-functions/map" exclude-result-prefixes="eo xs map" id="_numeric" version="3.0">
  <xsl:variable name="eo:named-call" select="'this\.([𝜎𝑛𝑒][0-9_]+)\(\)'"/>
  <xsl:variable name="eo:numeric-read" select="'new (BytesOf|Dataized)\(' || $eo:named-call || '\)\.asNumber\(\)|' || $eo:named-call"/>
  <xsl:variable name="eo:numeric-return" select="'^        return (.+);&#10;$'"/>
  <!--
  Arithmetic pieces whose readers all stay in one straight-line region
  can give up their fields. Count readers even outside arithmetic, so
  a branch or another method can still share a value through its cache.
  The members of a recursive level and the methods shared by the levels
  have different lifetimes, so keep the boundary between them.
  -->
  <xsl:function name="eo:locals" as="map(xs:string, xs:string)">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:param name="owned" as="xs:string*"/>
    <xsl:variable name="java" select="map:merge((map{'': $body}, $pieces))"/>
    <xsl:variable name="expressions" as="map(xs:string, xs:string)" select="map:merge(for $name in map:keys($java) return eo:arithmetic($java($name), $name) ! map{$name: .})"/>
    <xsl:variable name="invocations" as="map(xs:string, xs:string)" select="map:merge(for $name in map:keys($java)[. != ''] return eo:calculation($java($name), $name)[contains(., '.number(() -&gt; ')] ! map{$name: .})"/>
    <xsl:variable name="readers" as="map(xs:string, xs:string*)" select="map:merge(for $name in map:keys($java) return eo:calls($java($name)) ! map{.: $name}, map{'duplicates': 'combine'})"/>
    <xsl:variable name="parents" as="map(xs:string, xs:string)" select="map:merge(for $name in (map:keys($expressions)[. != ''], map:keys($invocations)) return $readers($name)[count($readers($name)) = 1][map:contains($expressions, .)][analyze-string($expressions(.), $eo:numeric-read)/*:match = 'this.' || $name || '()'][(. = $owned) = ($name = $owned)] ! map{$name: .})"/>
    <xsl:variable name="joined" select="if (count(map:keys($parents)) = 1 and $parents?* = '') then map{} else $parents"/>
    <!-- Keep large methods away from the class-file limit on bytecode per method. -->
    <xsl:sequence select="if (map:size($joined) gt 256) then $java else map:merge(for $name in map:keys($java)[not(map:contains($joined, .))] return map{$name: if (map:contains($expressions, $name) and $name = $joined?*) then eo:linear($java($name), $name, map:merge(($invocations, $expressions)), $joined) else $java($name)})"/>
  </xsl:function>
  <!--
  Only strict, non-throwing floating-point operations may have their
  operands lifted out of their expression. Keep all calls that can
  evaluate EO in the order in which the original expression made them.
  -->
  <xsl:function name="eo:arithmetic" as="xs:string?">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="eo:calculation($java, $name)[not(contains(., 'new Dataized('))][matches(replace(replace(., $eo:numeric-read, '0'), 'Double\.longBitsToDouble\(0x[0-9A-F]+L\)|Math\.(abs|floor)|this\.[𝜎𝑛𝑒][0-9_]+|[0-9]+(\.[0-9]+(e-?[0-9]+)?d)?', '0'), '^[0\s()+*/-]+$')]"/>
  </xsl:function>
  <!-- The sole return expression of a double method. -->
  <xsl:function name="eo:calculation" as="xs:string?">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="returns" select="if ($name = '') then $eo:numeric-return else '^[\s\S]*        return this\.' || $name || ' = ([^&#10;]+);&#10;    \}&#10;$'"/>
    <xsl:sequence select="if (matches($java, $returns) and ($name = '' or contains($java, 'private double ' || $name || '()'))) then replace($java, $returns, '$1') else ()"/>
  </xsl:function>
  <!-- Expand a single region, leaving its cache in place if it has one. -->
  <xsl:function name="eo:linear" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="expressions" as="map(xs:string, xs:string)"/>
    <xsl:param name="parents" as="map(xs:string, xs:string)"/>
    <xsl:variable name="region" select="eo:arithmetic-body($name, $expressions, $parents, map{}, ())"/>
    <xsl:variable name="prefix" select="if ($name = '') then '' else substring-before($java, '        return this.' || $name || ' = ')"/>
    <xsl:sequence select="$prefix || string-join($region?lines, '') || '        return ' || (if ($name = '') then '' else 'this.' || $name || ' = ') || $region?expression || ';&#10;' || (if ($name = '') then '' else '    }&#10;')"/>
  </xsl:function>
  <!-- Visit complete operand reads in textual Java evaluation order. -->
  <xsl:function name="eo:arithmetic-body" as="map(*)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="expressions" as="map(xs:string, xs:string)"/>
    <xsl:param name="parents" as="map(xs:string, xs:string)"/>
    <xsl:param name="values" as="map(xs:string, xs:string)"/>
    <xsl:param name="lines" as="xs:string*"/>
    <xsl:variable name="expression" select="$expressions($name)"/>
    <xsl:variable name="parts" select="if (contains($expression, '.number(() -&gt; ')) then () else analyze-string($expression, $eo:numeric-read)/*"/>
    <xsl:iterate select="$parts">
      <xsl:param name="state" select="map{'values': $values, 'lines': $lines}"/>
      <xsl:param name="java" as="xs:string*" select="()"/>
      <xsl:on-completion select="map:put($state, 'expression', if (empty($parts)) then eo:captured($expression, $state?values) else string-join($java, ''))"/>
      <xsl:variable name="read" select="if (self::*:match) then eo:local(string(.), $expressions, $parents, $state) else map:put($state, 'expression', string(.))"/>
      <xsl:next-iteration>
        <xsl:with-param name="state" select="$read"/>
        <xsl:with-param name="java" select="($java, $read?expression)"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>
  <!-- A complete read, including its dataization or conversion, is a local. -->
  <xsl:function name="eo:local" as="map(*)">
    <xsl:param name="read" as="xs:string"/>
    <xsl:param name="expressions" as="map(xs:string, xs:string)"/>
    <xsl:param name="parents" as="map(xs:string, xs:string)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="name" select="eo:calls($read)[1]"/>
    <xsl:variable name="inline" select="$read = 'this.' || $name || '()' and map:contains($parents, $name)"/>
    <xsl:choose>
      <xsl:when test="$inline and map:contains($state?values, $read)">
        <xsl:sequence select="map:put($state, 'expression', $state?values($read))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="region" select="if ($inline) then eo:arithmetic-body($name, $expressions, $parents, $state?values, $state?lines) else map:put($state, 'expression', $read)"/>
        <xsl:variable name="local" select="if ($inline) then $name else 'operand' || count($region?lines)"/>
        <xsl:sequence select="map{'values': if ($read = 'this.' || $name || '()' and not(map:contains($region?values, $read))) then map:put($region?values, $read, $local) else $region?values, 'lines': ($region?lines, '        final double ' || $local || ' = ' || $region?expression || ';&#10;'), 'expression': $local}"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  A numeric helper takes its capture as a double when the region has
  already read it, since every line of a region runs before the next.
  -->
  <xsl:function name="eo:captured" as="xs:string">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="values" as="map(xs:string, xs:string)"/>
    <xsl:sequence select="string-join(analyze-string($expression, '\.number\(\(\) -&gt; (this\.[𝜎𝑛𝑒][0-9_]+\(\)), ')/* ! (if (self::*:match and map:contains($values, string(*:group[@nr = 1]))) then '.number(' || $values(string(*:group[@nr = 1])) || ', ' else string(.)), '')"/>
  </xsl:function>
  <!--
  A helper can keep a double or a boolean in a primitive
  field. Every successful return sets its own flag after computing the
  value, including the returns on different sides of a fork.
  -->
  <xsl:function name="eo:primitive-cache" as="xs:string">
    <xsl:param name="java" as="xs:string?"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="eo:primitive-cache($java, $name, if (contains($java, 'private Double ' || $name || ';')) then 'Double' else 'Boolean')"/>
  </xsl:function>
  <xsl:function name="eo:primitive-cache" as="xs:string">
    <xsl:param name="java" as="xs:string?"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:variable name="field" select="'private ' || $type || ' ' || $name || ';'"/>
    <xsl:variable name="ready" select="$name || 'Ready'"/>
    <xsl:variable name="access" select="'this.' || $name"/>
    <xsl:sequence select="if (contains($java, $field)) then replace(replace(replace($java, $field, 'private ' || lower-case($type) || ' ' || $name || ';&#10;    private boolean ' || $ready || ';', 'q'), $access || ' != null', 'this.' || $ready, 'q'), '^( +)return this\.' || $name || ' = (.+);$', '$1' || $access || ' = $2;&#10;$1this.' || $ready || ' = true;&#10;$1return ' || $access || ';', 'm') else string($java)"/>
  </xsl:function>
  <!-- ByteBuffer writes and reads exactly the same double bits. -->
  <xsl:function name="eo:round-trip" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:variable name="strings" select="'&quot;([^&quot;\\]|\\.)*&quot;'"/>
    <xsl:choose>
      <xsl:when test="not(contains($java, 'new BytesOf(') and contains($java, '.putDouble('))">
        <xsl:sequence select="$java"/>
      </xsl:when>
      <xsl:when test="matches($java, $strings)">
        <xsl:sequence select="string-join(analyze-string($java, $strings)/* ! (if (self::*:match) then string(.) else eo:round-trip(string(.))), '')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="literals" select="analyze-string($java, '\.putDouble\((-?[0-9]+\.[0-9]+(e-?[0-9]+)?d|Double\.longBitsToDouble\(0x[0-9A-F]{16}L\))\)')//*:group[@nr = 1] ! string(.)"/>
        <xsl:variable name="terms" select="distinct-values((eo:calls($java) ! ('this.' || . || '()', 'new Dataized(this.' || . || '()).asNumber()'), $literals))"/>
        <xsl:variable name="rewritten" select="fold-left($terms, $java, function($code, $term) { fold-left(0 to 3, $code, function($text, $depth) { replace($text, 'new BytesOf(' || string-join((1 to $depth) ! '(', '') || eo:cast($term, 'double', 'byte[]') || string-join((1 to $depth) ! ')', '') || ').asNumber()', $term, 'q') }) })"/>
        <xsl:sequence select="if ($java = $rewritten) then $java else eo:round-trip($rewritten)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  Bytes compared with bytes, where one side is a double turned into its
  eight bytes and the other is such a double too, or eight constant bytes.
  The bytes of a double are its raw bits, so the raw bits are compared
  instead, with no array made. This still tells the two zeros apart and
  a NaN from a NaN of another payload, since no bit is lost, unlike in
  "==" of two doubles.
  -->
  <xsl:function name="eo:raw-bits" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:variable name="side" select="'java\.nio\.ByteBuffer\.allocate\(8\)\.putDouble\((this\.input|this\.[𝜎𝑛𝑒][0-9_]+\(\))\)\.array\(\)|new byte\[\] \{(\(byte\) 0x[0-9A-F]{2}, ){7}\(byte\) 0x[0-9A-F]{2}\}'"/>
    <xsl:sequence select="string-join(analyze-string($java, 'java\.util\.Arrays\.equals\((' || $side || '), (' || $side || ')\)')/* ! (if (self::*:match and contains(., '.putDouble(')) then '(' || string-join(.//*:group[@nr = (1, 4)] ! (if (starts-with(., 'new byte')) then '0x' || string-join(analyze-string(., '0x([0-9A-F]{2})')//*:group[@nr = 1], '') || 'L' else 'Double.doubleToRawLongBits(' || *:group[@nr = (2, 5)] || ')'), ' == ') || ')' else string(.)), '')"/>
  </xsl:function>
  <!-- The successful returns of a cached byte method, including the arms of a join. -->
  <xsl:function name="eo:literal-returns" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="'^( +return this\.' || $name || ' = )([^&#10;]+);$'"/>
  </xsl:function>
  <!-- Only encodings, known identities and constants of exactly eight bytes can lose a read. -->
  <xsl:function name="eo:literal-double" as="xs:string?">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="encoding" select="'^java\.nio\.ByteBuffer\.allocate\(8\)\.putDouble\((.+)\)\.array\(\)$'"/>
    <xsl:choose>
      <xsl:when test="matches($expression, $encoding)">
        <xsl:sequence select="replace($expression, $encoding, '$1')"/>
      </xsl:when>
      <xsl:when test="matches($expression, '^' || $eo:named-call || '$')">
        <xsl:sequence select="$known(eo:calls($expression)[1])"/>
      </xsl:when>
      <xsl:when test="matches($expression, '^new byte\[\] \{(\(byte\) 0x[0-9A-F]{2}, ){7}\(byte\) 0x[0-9A-F]{2}\}$')">
        <xsl:sequence select="'Double.longBitsToDouble(0x' || string-join(analyze-string($expression, '0x([0-9A-F]{2})')//*:group[@nr = 1], '') || 'L)'"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- Propagate the representation through every successful arm without evaluating any arm. -->
  <xsl:function name="eo:literal-known" as="map(xs:string, xs:string)">
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="fresh" as="map(xs:string, xs:string)" select="map:merge(for $name in map:keys($pieces)[not(map:contains($known, .))][contains($pieces(.), 'private byte[] ' || . || '()')] return eo:literal-representation($name, $pieces($name), $known))"/>
    <xsl:sequence select="if (map:size($fresh) = 0) then $known else eo:literal-known($pieces, map:merge(($known, $fresh)))"/>
  </xsl:function>
  <xsl:function name="eo:literal-representation" as="map(xs:string, xs:string)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="returns" select="analyze-string($java, eo:literal-returns($name), 'm')//*:group[@nr = 2] ! string(.)"/>
    <xsl:variable name="numbers" select="$returns ! eo:literal-double(., $known)"/>
    <xsl:if test="exists($returns) and count($numbers) = count($returns)">
      <xsl:sequence select="map{$name: if (count($returns) = 1 and $numbers = 'this.input' and $java = eo:cached('byte[]', $name, $returns[1])) then 'this.input' else 'this.' || $name || '()'}"/>
    </xsl:if>
  </xsl:function>
  <!-- Re-encode a known double where the reader observes its bytes. -->
  <xsl:function name="eo:literal-code" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="reads" select="'&quot;([^&quot;\\]|\\.)*&quot;|new BytesOf\(\(*' || $eo:named-call || '\)*\)\.asNumber\(\)|' || $eo:named-call"/>
    <xsl:sequence select="string-join(for $part in analyze-string($java, $reads)/* return if ($part/self::*:match and not(starts-with($part, '&quot;'))) then eo:literal-read-code(string($part), $known) else string($part), '')"/>
  </xsl:function>
  <xsl:function name="eo:literal-read-code" as="xs:string">
    <xsl:param name="read" as="xs:string"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="number" select="$known(eo:calls($read)[1])"/>
    <xsl:sequence select="if (empty($number)) then $read else if (starts-with($read, 'new BytesOf(')) then $number else eo:cast($number, 'double', 'byte[]')"/>
  </xsl:function>
  <!-- Change the cache type and each successful return together, preserving throws. -->
  <xsl:function name="eo:literal-piece" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="known" as="map(xs:string, xs:string)"/>
    <xsl:variable name="code" select="eo:literal-code($java, $known)"/>
    <xsl:choose>
      <xsl:when test="map:contains($known, $name)">
        <xsl:variable name="typed" select="replace(replace($code, 'private byte[] ' || $name || ';', 'private Double ' || $name || ';', 'q'), 'private byte[] ' || $name || '()', 'private double ' || $name || '()', 'q')"/>
        <xsl:sequence select="string-join(analyze-string($typed, eo:literal-returns($name), 'm')/* ! (if (self::*:match) then *:group[@nr = 1] || eo:literal-double(string(*:group[@nr = 2]), map{}) || ';' else string(.)), '')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$code"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- A structural key for pure arithmetic over the same numeric inputs. -->
  <xsl:function name="eo:signature" as="xs:string?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="lambda" select="key('eo:minted', $symbol, $eo:doc)[1] ! eo:lambda($symbol)"/>
    <xsl:choose>
      <xsl:when test="eo:constant($symbol)">
        <xsl:sequence select="upper-case(eo:bytes($symbol))[matches(., '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')]"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $symbol)">
        <xsl:variable name="binding" select="$eo:voids($symbol)"/>
        <xsl:sequence select="if ($binding[2] = 'number' and starts-with($binding[1], $prefix)) then 'input(' || substring($binding[1], string-length($prefix) + 1) || ')' else ()"/>
      </xsl:when>
      <xsl:when test="$lambda = ('L_bytes_as_bytes', 'L_dataized') and count(eo:operands($symbol)) = 1">
        <xsl:sequence select="eo:signature(eo:operands($symbol), $prefix)"/>
      </xsl:when>
      <xsl:when test="$lambda = ('L_number_plus', 'L_number_minus', 'L_number_times', 'L_number_div', 'L_number_abs', 'L_number_floor', 'L_number_neg') and eo:type($symbol) = 'double'">
        <xsl:variable name="operands" select="eo:operands($symbol)"/>
        <xsl:variable name="parts" select="$operands ! eo:signature(., $prefix)"/>
        <xsl:sequence select="if (count($parts) = count($operands) and sum($parts ! string-length(.)) lt 65536) then concat($lambda, '(', string-join($parts, ','), ')') else ()"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java with every read of the capture as a double, when the capture
  gives bytes, written as a plain call of its method, so that the level
  takes the double the call gives right where it reads the capture.
  -->
  <xsl:function name="eo:unwrapped" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="capture" as="xs:string*"/>
    <xsl:sequence select="if (count($capture) = 1 and eo:type($capture) = 'byte[]') then replace($java, eo:cast('this.' || $capture || '()', 'byte[]', 'double'), 'this.' || $capture || '()', 'q') else $java"/>
  </xsl:function>
  <!--
  Schedule the numeric level in one invocation, keeping branch scopes.
  Bound the resulting method size to stay below the Java bytecode limit.
  -->
  <xsl:function name="eo:scheduled" as="xs:string?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:if test="map:size($pieces) le 128 and matches($body, $eo:numeric-return)">
      <xsl:variable name="state" select="eo:schedule-expression(replace($body, $eo:numeric-return, '$1'), $pieces, $voids, $capture, map{'known': (), 'blocked': (), 'busy': (), 'lines': ()})"/>
      <xsl:if test="exists($state)">
        <xsl:variable name="java" select="string-join($state?lines, '') || '        return ' || $state?expression || ';&#10;'"/>
        <xsl:sequence select="$java[string-length(.) le 32768]"/>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-schedule" as="map(*)?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:if test="map:size($pieces) le 256 and matches($body, $eo:numeric-return)">
      <xsl:sequence select="eo:literal-region(replace($body, $eo:numeric-return, '$1'), $pieces, ())"/>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-region" as="map(*)?">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="retained" as="xs:string*"/>
    <xsl:variable name="state" select="eo:schedule-expression($expression, $pieces, (), (), map{'literal': true(), 'retained': $retained, 'known': (), 'blocked': (), 'busy': (), 'lines': ()})"/>
    <xsl:if test="exists($state)">
      <xsl:variable name="body" select="string-join($state?lines, '') || '        return ' || $state?expression || ';&#10;'"/>
      <xsl:variable name="calls" select="map:for-each($pieces, function($name, $java) {map{$name: eo:calls($java)}}) =&gt; map:merge()"/>
      <xsl:variable name="live" select="eo:called($calls, distinct-values(($retained, $state?shared, eo:calls($body))))"/>
      <xsl:choose>
        <xsl:when test="exists($live[not(. = $retained)])">
          <xsl:sequence select="eo:literal-region($expression, $pieces, $live)"/>
        </xsl:when>
        <xsl:when test="string-length($body) le 32768">
          <xsl:sequence select="map{'body': $body, 'retained': $live}"/>
        </xsl:when>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <!--
  Only expressions with strict operands can move their reads to locals.
  A comparison reads both operands, and a recursive call occupies
  the entire expression. All other Java stays in the original frame.
  -->
  <xsl:function name="eo:schedule-expression" as="map(*)?">
    <xsl:param name="expression" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="read" select="'this\.([𝜎𝑛𝑒][0-9_]+)(\(\))?'"/>
    <xsl:variable name="recursive" select="matches($expression, '^new Level\(.+\)\.lambda\(\)$')"/>
    <xsl:variable name="args" select="if ($recursive) then replace($expression, '^new Level\((.+)\)\.lambda\(\)$', '$1') else $expression"/>
    <xsl:variable name="plain" select="replace(replace(replace(if ($state?literal) then replace($args, 'this.input', '0', 'q') else $args, $read, '0'), 'Double\.longBitsToDouble\(0x[0-9A-F]+L\)|Math\.(abs|floor)', '0'), '[0-9]+(\.[0-9]+(e-?[0-9]+)?d)?', '0')"/>
    <xsl:variable name="strict" select="matches($plain, '^[0\s()+*/-]+$') or matches($plain, '^[0\s()+*/-]+ [&lt;&gt;] [0\s()+*/-]+$') or $args = ('true', 'false') or ($recursive and matches($plain, '^[0\s()+*/,-]+$')) or matches($plain, '^0\[0\] == -0$') or ($state?literal and (matches($args, '^new BytesOf\(' || $eo:named-call || '\)\.asNumber\(\)$') or matches($args, '^java\.nio\.ByteBuffer\.allocate\(8\)\.putDouble\(' || $eo:named-call || '\)\.array\(\)$')))"/>
    <xsl:if test="count($state?lines) lt 512 and $strict">
      <xsl:iterate select="analyze-string($args, $read)/*">
        <xsl:param name="region" select="$state"/>
        <xsl:param name="java" as="xs:string" select="''"/>
        <xsl:on-completion select="map:put($region, 'expression', if ($recursive) then 'number(' || (if (exists($capture)) then 'capture, ' else '') || $java || ')' else $java)"/>
        <xsl:variable name="name" select="string(*:group[@nr = 1])"/>
        <xsl:variable name="next" as="map(*)?">
          <xsl:choose>
            <xsl:when test="not(self::*:match)">
              <xsl:sequence select="map:put($region, 'expression', string(.))"/>
            </xsl:when>
            <xsl:when test="$name = $voids and string(.) = 'this.' || $name">
              <xsl:sequence select="map:put($region, 'expression', $name)"/>
            </xsl:when>
            <xsl:when test="$name = $capture and string(.) = 'this.' || $name || '()'">
              <xsl:variable name="local" select="'operand' || count($region?lines)"/>
              <xsl:sequence select="map:merge(($region, map{'lines': ($region?lines, '        final double ' || $local || ' = capture.getAsDouble();&#10;'), 'expression': $local}), map{'duplicates': 'use-last'})"/>
            </xsl:when>
            <xsl:when test="string(.) = 'this.' || $name || '()'">
              <xsl:sequence select="eo:schedule-slot($name, $pieces, $voids, $capture, $region)"/>
            </xsl:when>
          </xsl:choose>
        </xsl:variable>
        <xsl:choose>
          <xsl:when test="empty($next)">
            <xsl:break select="()"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:next-iteration>
              <xsl:with-param name="region" select="$next"/>
              <xsl:with-param name="java" select="$java || $next?expression"/>
            </xsl:next-iteration>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:iterate>
    </xsl:if>
    <xsl:if test="$state?literal and not($strict)">
      <xsl:sequence select="map:put($state, 'expression', $expression)"/>
    </xsl:if>
  </xsl:function>
  <!-- Read a cached slot at its first use, rejecting cycles and out-of-scope reads. -->
  <xsl:function name="eo:schedule-slot" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:choose>
      <xsl:when test="$name = $state?known">
        <xsl:sequence select="map:put($state, 'expression', $name)"/>
      </xsl:when>
      <xsl:when test="map:contains($pieces, $name) and not($name = ($state?blocked, $state?busy, $state?retained))">
        <xsl:variable name="java" select="$pieces($name)"/>
        <xsl:variable name="type" select="(('double', 'boolean', 'byte[]')[contains($java, 'private ' || . || ' ' || $name || '()')], '')[1]"/>
        <xsl:variable name="prefix" select="'        if (this.' || $name || ' != null) {&#10;            return this.' || $name || ';&#10;        }&#10;'"/>
        <xsl:variable name="body" select="substring-after($java, $prefix)"/>
        <xsl:variable name="single" select="'^        return this\.' || $name || ' = ([^&#10;]+);&#10;    \}&#10;$'"/>
        <xsl:variable name="fork" select="'^        if \(([^&#10;]+)\) \{&#10;            return this\.' || $name || ' = ([^&#10;]+);&#10;        \} else \{&#10;            return this\.' || $name || ' = ([^&#10;]+);&#10;        \}&#10;    \}&#10;$'"/>
        <xsl:variable name="region" select="map:put($state, 'busy', ($state?busy, $name))"/>
        <xsl:variable name="result" as="map(*)?">
          <xsl:choose>
            <xsl:when test="$type != '' and matches($body, $single)">
              <xsl:sequence select="eo:schedule-expression(replace($body, $single, '$1'), $pieces, $voids, $capture, $region) ! map:put(., 'lines', (?lines, '        final ' || $type || ' ' || $name || ' = ' || ?expression || ';&#10;'))"/>
            </xsl:when>
            <xsl:when test="($type = ('double', 'boolean') or ($state?literal and $type = 'byte[]')) and matches($body, $fork)">
              <xsl:sequence select="eo:schedule-fork($name, $type, replace($body, $fork, '$1'), replace($body, $fork, '$2'), replace($body, $fork, '$3'), $pieces, $voids, $capture, $region)"/>
            </xsl:when>
          </xsl:choose>
        </xsl:variable>
        <xsl:sequence select="if (exists($result) and (not($state?literal) or string-length(string-join($result?lines, '')) le 32768)) then map:merge(($result, map{'known': ($result?known, $name), 'busy': $state?busy, 'expression': $name}), map{'duplicates': 'use-last'}) else if ($state?literal) then eo:literal-read($name, $pieces, $state) else ()"/>
      </xsl:when>
      <xsl:when test="$state?literal and map:contains($pieces, $name) and not($name = $state?busy)">
        <xsl:sequence select="eo:literal-read($name, $pieces, $state)"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <xsl:function name="eo:literal-read" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="type" select="(('double', 'boolean', 'byte[]')[contains($pieces($name), 'private ' || . || ' ' || $name || '()')], '')[1]"/>
    <xsl:if test="$type != ''">
      <xsl:variable name="local" select="'operand' || count($state?lines)"/>
      <xsl:sequence select="map:merge(($state, map{'lines': ($state?lines, '        final ' || $type || ' ' || $local || ' = this.' || $name || '();&#10;'), 'expression': $local}), map{'duplicates': 'use-last'})"/>
    </xsl:if>
  </xsl:function>
  <!--
  Values first read inside either arm cannot be read after the merge.
  Keep the cache representation if later reads would need those values.
  -->
  <xsl:function name="eo:schedule-fork" as="map(*)?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="condition" as="xs:string"/>
    <xsl:param name="left" as="xs:string"/>
    <xsl:param name="right" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="capture" as="xs:string?"/>
    <xsl:param name="state" as="map(*)"/>
    <xsl:variable name="test" select="eo:schedule-expression($condition, $pieces, $voids, $capture, $state)"/>
    <xsl:variable name="yes" select="$test ! eo:schedule-expression($left, $pieces, $voids, $capture, .)"/>
    <xsl:variable name="no" select="if (exists($yes)) then eo:schedule-expression($right, $pieces, $voids, $capture, if ($state?literal) then $test else map:put($test, 'lines', $yes?lines)) else ()"/>
    <xsl:if test="exists($no)">
      <xsl:variable name="start" select="count($test?lines)"/>
      <xsl:variable name="middle" select="count($yes?lines)"/>
      <xsl:choose>
        <xsl:when test="$state?literal">
          <xsl:sequence select="eo:literal-fork($name, $type, $test, $yes, $no)"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="map:merge(($test, map{'blocked': distinct-values(($yes?blocked, $no?blocked, ($yes?known, $no?known)[not(. = $test?known)])), 'lines': ($test?lines, '        final ' || $type || ' ' || $name || ';&#10;', '        if (' || $test?expression || ') {&#10;', subsequence($yes?lines, $start + 1) ! ('    ' || .), '            ' || $name || ' = ' || $yes?expression || ';&#10;', '        } else {&#10;', subsequence($no?lines, $middle + 1) ! ('    ' || .), '            ' || $name || ' = ' || $no?expression || ';&#10;', '        }&#10;')}), map{'duplicates': 'use-last'})"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:if>
  </xsl:function>
  <xsl:function name="eo:literal-fork" as="map(*)">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="test" as="map(*)"/>
    <xsl:param name="yes" as="map(*)"/>
    <xsl:param name="no" as="map(*)"/>
    <xsl:variable name="left" select="subsequence($yes?lines, count($test?lines) + 1)"/>
    <xsl:variable name="right" select="subsequence($no?lines, count($test?lines) + 1)"/>
    <xsl:variable name="length" select="min((count($left) + 1, count($right) + 1, for $index in 1 to min((count($left), count($right))) return $index[$left[$index] != $right[$index]])) - 1"/>
    <xsl:variable name="common" select="subsequence($left, 1, $length)"/>
    <xsl:variable name="known" select="($test?known, ($yes?known[. = $no?known])[some $line in $common satisfies some $type in ('double', 'boolean', 'byte[]') satisfies (starts-with($line, '        final ' || $type || ' ' || . || ' ') or starts-with($line, '        final ' || $type || ' ' || . || ';'))])"/>
    <xsl:variable name="condition" select="$name || 'Condition'"/>
    <xsl:variable name="java" select="'        final ' || $type || ' ' || $name || ';&#10;        if (' || $condition || ') {&#10;' || string-join(subsequence($left, $length + 1) ! replace(., '^ +', '    $0', 'm'), '') || '            ' || $name || ' = ' || $yes?expression || ';&#10;        } else {&#10;' || string-join(subsequence($right, $length + 1) ! replace(., '^ +', '    $0', 'm'), '') || '            ' || $name || ' = ' || $no?expression || ';&#10;        }&#10;'"/>
    <xsl:sequence select="map:merge(($test, map{'known': distinct-values($known), 'shared': distinct-values(($yes?shared, $no?shared, $yes?known[. = $no?known][not(. = $known)])), 'blocked': distinct-values(($yes?blocked, $no?blocked, ($yes?known, $no?known)[not(. = $known)])), 'lines': ($test?lines, '        final boolean ' || $condition || ' = ' || $test?expression || ';&#10;', $common, $java)}), map{'duplicates': 'use-last'})"/>
  </xsl:function>
  <!--
  The level depends on the enclosing atom through one numeric expression.
  Pass that expression as a primitive supplier, at the place where the
  level already reads it. A base case can finish without touching it.
  A caller that has already read the expression passes its double.
  -->
  <xsl:function name="eo:closure" as="element()+">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="capture" as="xs:string"/>
    <xsl:param name="signature" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="parameters" as="xs:string"/>
    <xsl:param name="arguments" as="xs:string"/>
    <xsl:param name="scheduled" as="xs:string?"/>
    <xsl:variable name="supplier" select="'java.util.function.DoubleSupplier'"/>
    <xsl:variable name="outer" select="substring-before($java, '    private final class Level {')"/>
    <xsl:variable name="inner" select="substring-after($java, '    private final class Level {')"/>
    <xsl:variable name="passed" select="string-join($voids, ', ')"/>
    <xsl:variable name="setup" select="replace($inner, '        Level\(', '        Level(final ' || $supplier || ' capture, ')"/>
    <xsl:variable name="body" select="replace($setup, '            this\.' || $voids[1] || ' = ', '            this.capture = capture;&#10;            this.' || $voids[1] || ' = ')"/>
    <java>
      <xsl:value-of select="replace($outer, 'new Level(' || $arguments || ').lambda()', 'number(() -&gt; ' || eo:cast('this.' || $capture || '()', eo:type($capture), 'double') || ', ' || $arguments || ')', 'q')"/>
      <xsl:choose>
        <xsl:when test="exists($scheduled)">
          <xsl:value-of select="'    static double number(final ' || $supplier || ' capture, ' || $parameters || ') {&#10;' || $scheduled || '    }&#10;&#10;'"/>
          <xsl:value-of select="'    static double number(final double capture, ' || $parameters || ') {&#10;' || replace($scheduled, 'capture.getAsDouble()', 'capture', 'q') || '    }&#10;}&#10;'"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:value-of select="'    static double number(final ' || $supplier || ' capture, ' || $parameters || ') {&#10;        return new Level(capture, ' || $passed || ').lambda();&#10;    }&#10;&#10;'"/>
          <xsl:value-of select="'    static double number(final double capture, ' || $parameters || ') {&#10;        return number(() -&gt; capture, ' || $passed || ');&#10;    }&#10;&#10;'"/>
          <xsl:value-of select="'    private static final class Level {&#10;        private final ' || $supplier || ' capture;'"/>
          <xsl:value-of select="replace(replace($body, 'new Level(', 'new Level(this.capture, ', 'q'), eo:cast(eo:class() || '.this.' || $capture || '()', eo:type($capture), 'double'), 'this.capture.getAsDouble()', 'q')"/>
        </xsl:otherwise>
      </xsl:choose>
    </java>
    <closure name="{tokenize($locator, '\.')[last()]}" class="{eo:class()}" signature="{$signature}" arguments="{string-join($voids ! $eo:voids(.)[1], ' ')}"/>
  </xsl:function>
  <!-- Replace only calls whose consumers dataize the entire result. -->
  <xsl:function name="eo:linked" as="map(xs:string, xs:string)*">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:choose>
      <xsl:when test="empty($eo:closures)">
        <xsl:sequence select="$pieces"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="names" select="$pieces ! map:keys(.)"/>
        <xsl:variable name="java" select="$body || string-join($pieces ! .?*, '')"/>
        <xsl:variable name="linked" as="map(xs:string, xs:string)" select="map:merge(for $name in $names return key('eo:deferred', $name, $eo:doc)[1][self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')][eo:dataized($name, $java)][not(eo:calls($body) = $name)] ! eo:primitive(string(@object), $names) ! map{$name: .})"/>
        <xsl:variable name="cuts" select="map:keys($linked)"/>
        <xsl:variable name="updated" as="map(xs:string, xs:string)*" select="for $piece in $pieces return map:for-each($piece, function($name, $code) {map{$name: if (map:contains($linked, $name)) then eo:cached('double', $name, $linked($name)) else eo:unboxed($code, (), $cuts)}})"/>
        <xsl:variable name="fresh" select="if (exists($cuts)) then eo:pieces(string-join($linked?*, ''), $names) else ()"/>
        <xsl:variable name="retained" select="($updated, $fresh)"/>
        <xsl:variable name="used" select="eo:called(map:merge($retained ! map{map:keys(.): eo:calls(.?*)}), eo:calls($body))"/>
        <xsl:sequence select="if (empty($cuts)) then $pieces else $retained[map:keys(.) = $used]"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  A direct application of a compiled child on this entry's receiver, or
  a numeric operation that dataizes such an application as its operand.
  A capture is reused only when its full arithmetic and input paths
  agree with a computation already available in the caller.
  -->
  <xsl:function name="eo:primitive" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="names" as="xs:string*"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="attribute" select="eo:spelled(substring-after($record/@of, '.'))"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="operation" select="eo:folding($meta)[@λ = ('L_number_plus', 'L_number_times', 'L_number_div')]"/>
    <xsl:variable name="closure" select="$eo:closures[@name = $attribute][deep-equal(sort(tokenize(@arguments, ' ')), sort($binds/@attr ! string(.)))][starts-with(eo:application($meta), 'new PhApplication(this.take(&quot;ρ&quot;).take(&quot;' || eo:literal($attribute) || '&quot;), ')]"/>
    <xsl:choose>
      <xsl:when test="count($closure) = 1">
        <xsl:variable name="capture" select="$names[starts-with(., '𝜎')][eo:signature(., '') = $closure/@signature][1]"/>
        <xsl:if test="exists($capture)">
          <xsl:variable name="args" select="for $arg in tokenize($closure/@arguments, ' ') return $binds[@attr = $arg] ! (if (self::meta) then eo:figure(normalize-space(.), 'The numeric helper ' || $meta, true()) else 'new Dataized(' || eo:bound(., 'The numeric helper ' || $meta) || ').asNumber()')"/>
          <xsl:if test="every $argument in $args satisfies not(contains($argument, 'new Dataized('))">
            <xsl:sequence select="$closure/@class || '.number(() -&gt; ' || eo:cast(eo:call($capture), eo:type($capture), 'double') || ', ' || string-join($args, ', ') || ')'"/>
          </xsl:if>
        </xsl:if>
      </xsl:when>
      <xsl:when test="exists($operation) and $binds[self::meta]">
        <xsl:variable name="right" select="eo:primitive(normalize-space($binds), $names)"/>
        <xsl:if test="exists($right)">
          <xsl:variable name="receiver" select="substring-before($record/@of, '.')"/>
          <xsl:variable name="payload" select="eo:number-payload($receiver)"/>
          <xsl:if test="exists($payload) and eo:type($payload) = 'double'">
            <xsl:sequence select="replace(replace(string($operation), '⟨1⟩', eo:call($payload), 'q'), '⟨2⟩', '(' || $right || ')', 'q')"/>
          </xsl:if>
        </xsl:if>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- A numeric lambda exposes the primitive calculation through the EO adapter. -->
  <xsl:function name="eo:localized" as="xs:string">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:variable name="numeric" select="matches($body, '^        return new Data\.ToPhi\([^&#10;]+\);&#10;$') and eo:numbered()"/>
    <xsl:variable name="entry" select="if ($numeric) then replace($body, '^        return new Data\.ToPhi\(([^&#10;]+)\);&#10;$', '        return $1;&#10;') else $body"/>
    <xsl:variable name="locals" select="eo:locals($entry, $pieces, ())"/>
    <xsl:variable name="changed" select="$numeric and $locals('') != $entry"/>
    <xsl:variable name="methods" select="string-join(for $piece in $pieces return eo:primitive-cache($locals(map:keys($piece)), map:keys($piece), 'Boolean'), '')"/>
    <xsl:variable name="literal" select="if ($numeric) then eo:numeric-literal($locals(''), string-join(for $piece in $pieces return eo:primitive-cache($locals(map:keys($piece)), map:keys($piece)), ''), $pieces, $locals) else ''"/>
    <xsl:sequence select="if ($changed) then eo:java('        if (!this.computed) {&#10;            this.result = this.number();&#10;            this.computed = true;&#10;        }&#10;        return new Data.ToPhi(this.result);&#10;', '&#10;    private volatile boolean computed;&#10;    private double result;&#10;&#10;    private double number() {&#10;' || $locals('') || '    }&#10;' || $methods || $literal) else eo:java($body, $methods || $literal)"/>
  </xsl:function>
  <!--
  A direct numeric member whose only input is the receiver's data can
  compute the same result without building the receiver or the result.
  -->
  <xsl:function name="eo:numeric-literal" as="xs:string?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="methods" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:param name="locals" as="map(xs:string, xs:string)"/>
    <xsl:variable name="input" select="'new Dataized(this.take(&quot;ρ&quot;).take(&quot;ρ&quot;)).take()'"/>
    <xsl:variable name="kernel" select="replace($methods, $input, 'java.nio.ByteBuffer.allocate(8).putDouble(this.input).array()', 'q')"/>
    <xsl:variable name="operations" select="('L_number_plus', 'L_number_minus', 'L_number_times', 'L_number_div', 'L_number_abs', 'L_number_floor', 'L_number_neg', 'L_number_gt', 'L_number_lt', 'L_number_eq', 'L_number_is_nan', 'L_number_is_finite', 'L_bool_and', 'L_bool_or', 'L_dataized', 'L_bytes_as_bytes', 'L_bytes_eq')"/>
    <xsl:variable name="pure" select="every $piece in $pieces satisfies (map:keys($piece) = map:keys($eo:voids) or exists(key('eo:joined', map:keys($piece), $eo:doc)) or eo:lambda(map:keys($piece)) = $operations or contains($piece?*, '.number(() -&gt; '))"/>
    <xsl:if test="matches($locator, '^Φ\.number\.[^.]+$') and map:size($eo:voids) = 1 and deep-equal($eo:voids?*, ('ρ', 'number')) and $pure and contains($methods, $input) and not(matches($body || $kernel, 'new (Dataized|Ph\w+|Data\.ToPhi)|this\.take\(|Phi\.Φ|Phi\s'))">
      <xsl:variable name="replacement" select="'java.nio.ByteBuffer.allocate(8).putDouble(this.input).array()'"/>
      <xsl:variable name="encoded" select="map:merge(for $name in map:keys($locals)[. != ''] return map{$name: replace($locals($name), $input, $replacement, 'q')})"/>
      <xsl:variable name="known" select="eo:literal-known($encoded, map{})"/>
      <xsl:variable name="entry" select="eo:literal-code($body, $known)"/>
      <xsl:variable name="rewritten" select="map:merge(for $name in map:keys($encoded) return map{$name: eo:literal-piece($name, $encoded($name), $known)})"/>
      <xsl:variable name="used" select="eo:called(map:merge(for $name in map:keys($rewritten) return map{$name: eo:calls($rewritten($name))}), eo:calls($entry))"/>
      <xsl:variable name="scheduled" select="if (some $piece in $pieces satisfies contains($piece?*, '        } else {')) then eo:literal-schedule($entry, $rewritten) else ()"/>
      <xsl:sequence select="eo:raw-bits('&#10;    static Phi literal(final double value, final java.util.function.Supplier&lt;Phi&gt; origin) {&#10;        final Phi ordinary = new PhLazy(origin);&#10;        return new PhApplication(() -&gt; ordinary, () -&gt; {&#10;            try {&#10;                final double result = new Literal(value).number();&#10;                if (Double.isFinite(result)) {&#10;                    return java.nio.ByteBuffer.allocate(8).putDouble(result).array();&#10;                }&#10;            } catch (final ExFailure failure) {&#10;                return ordinary.delta();&#10;            }&#10;            return ordinary.delta();&#10;        });&#10;    }&#10;&#10;    private static final class Literal {&#10;        private final double input;&#10;&#10;        Literal(final double input) {&#10;            this.input = input;&#10;        }&#10;&#10;        double number() {&#10;' || replace(if (exists($scheduled)) then $scheduled?body else $entry, '^ +', '    $0', 'm') || '        }&#10;' || replace(string-join(for $piece in $pieces[map:keys(.) = (if (exists($scheduled)) then $scheduled?retained else $used)] return eo:primitive-cache($rewritten(map:keys($piece)), map:keys($piece)), ''), '^ +', '    $0', 'm') || '    }&#10;')"/>
    </xsl:if>
  </xsl:function>
</xsl:stylesheet>
