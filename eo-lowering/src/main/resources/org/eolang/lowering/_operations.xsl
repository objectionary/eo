<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_operations" version="3.0">
  <!--
  Here we say what every λ the atom can spell computes, in the table
  "eo:operations", and spell it: the Java type of every symbol, the type
  a reader wants its operands in, and the Java of an operation with its
  operands put in. Here we also fold the stub of the formation of the entry
  into one expression over its operands, when Java can spell it so.
  -->
  <!--
  What every λ the atom can spell is: the Java type of what its operation
  computes, the Java types its operation reads its operands as, in the
  order phino lists them, and the Java of the operation with a numbered
  hole for each operand. The Java computes a value of exactly that type,
  so a count, which Java gives as an int, is cast to a double. The symbol
  an operation mints is of that type only when it is a double, as
  "eo:type" explains, and bytes otherwise. Out of its range, the atom of
  "L_bytes_slice" gives what the caller binds to its "cant-slice". No
  object of eo-runtime binds it, so reading it fails, and "Slice" fails
  the same way. When the protocol holds the bytes the bound fallback
  carries, the atom checks the bounds of the slice and returns those
  bytes only when the check fails. When the fallback is bound to anything
  the protocol does not spell as bytes, the atom cannot say what to give
  instead, and the entry stays in EO as written. The atom of
  "L_chunk_read" does the same with its "cant-read" out of the bounds of
  its block, the size of which the "size" attribute spells.
  An operation with "fields" is a call that answers a record, such as a
  system call that fills several fields at once. Its one firing mints one
  symbol for every field, in the order the fields are listed, and its Java
  computes the whole record as an object, by calling the atom of eo-runtime
  that makes it. The atom keeps that object, so that the system is called
  once for all the fields, and each symbol reads its own field off it.
  The λ of a stub is here too when Java computes the bits its formation
  computes in EO, so that its symbol is computed with no object built and
  no attribute dispatched, as it would be when the atom dataized the stub.
  So "neg" is the number times minus one, as "neg.eo" has it, and not the
  number negated, since EO keeps the bits of a NaN it negates, while Java
  flips its sign; and "and" and "or" read their second bool only when the
  first does not decide, as "bool.eo" reads "x". Only a NaN with a payload
  comes out with other bits than in EO, the way it does out of "plus".
  An operation with "proven" spells its λ only for a symbol whose every
  operand is proven to be of that type, as "eo:proven" tells, and leaves
  any other symbol of the λ to the next line that spells it, or to the
  stub. So "eq" of two doubles is the equality of Java, since "eq.eo"
  follows IEEE 754 the way "==" does: a NaN, whatever its payload, equals
  nothing, and the two zeros equal each other. Bytes of another width are
  no double, and "eq.eo" tells they equal no number, while Java could not
  read them as a double at all, so they keep the body of "eq.eo". This is
  no equality of bytes, which tells the two zeros apart and finds a NaN
  equal to its own bits, so "L_bytes_eq" stays "Arrays.equals", which
  "eo:raw-bits" turns into an equality of raw bits when both of its sides
  are doubles turned into bytes, or one of them is eight constant bytes.
  The λ of a stub that no line here spells is here too when the protocol of
  its own formation came down to one expression of these operations over
  the operands of the stub, as "eo:fold" tells: such a stub is computed by
  the body of its formation, the way that body computes it. "minus", for
  example, is "plus" over "neg", so a symbol its stub minted is the first
  number plus the second one times minus one, and no object is built.
  -->
  <xsl:variable name="eo:operations" as="element()*">
    <op λ="L_number_plus" type="double" args="double double">⟨1⟩ + ⟨2⟩</op>
    <op λ="L_number_times" type="double" args="double double">⟨1⟩ * ⟨2⟩</op>
    <op λ="L_number_div" type="double" args="double double">⟨1⟩ / ⟨2⟩</op>
    <op λ="L_number_gt" type="boolean" args="double double">⟨1⟩ &gt; ⟨2⟩</op>
    <op λ="L_number_eq" type="boolean" args="double double" proven="double">⟨1⟩ == ⟨2⟩</op>
    <op λ="L_number_neg" type="double" args="double">⟨1⟩ * -1.0d</op>
    <op λ="L_number_abs" type="double" args="double">Math.abs(⟨1⟩)</op>
    <op λ="L_number_floor" type="double" args="double">Math.floor(⟨1⟩)</op>
    <op λ="L_number_is_nan" type="boolean" args="double">Double.isNaN(⟨1⟩)</op>
    <op λ="L_number_is_finite" type="boolean" args="double">Double.isFinite(⟨1⟩)</op>
    <op λ="L_bool_and" type="boolean" args="boolean boolean">⟨1⟩ &amp;&amp; ⟨2⟩</op>
    <op λ="L_bool_or" type="boolean" args="boolean boolean">⟨1⟩ || ⟨2⟩</op>
    <op λ="L_bytes_as_bytes" type="byte[]" args="byte[]">⟨1⟩</op>
    <op λ="L_bytes_size" type="double" args="byte[]">(double) ⟨1⟩.length</op>
    <op λ="L_bytes_eq" type="boolean" args="byte[] byte[]">java.util.Arrays.equals(⟨1⟩, ⟨2⟩)</op>
    <op λ="L_bytes_and" type="byte[]" args="byte[] byte[]">new BytesOf(⟨1⟩).and(new BytesOf(⟨2⟩)).take()</op>
    <op λ="L_bytes_or" type="byte[]" args="byte[] byte[]">new BytesOf(⟨1⟩).or(new BytesOf(⟨2⟩)).take()</op>
    <op λ="L_bytes_not" type="byte[]" args="byte[]">new BytesOf(⟨1⟩).not().take()</op>
    <op λ="L_bytes_right" type="byte[]" args="byte[] double">new BytesOf(⟨1⟩).shift(new Int("b", new Data.ToPhi(⟨2⟩)).it()).take()</op>
    <op λ="L_bytes_left" type="byte[]" args="byte[] double">new BytesOf(⟨1⟩).shift(-new Int("b", new Data.ToPhi(⟨2⟩)).it()).take()</op>
    <op λ="L_bytes_concat" type="byte[]" args="byte[] byte[]">java.nio.ByteBuffer.allocate(⟨1⟩.length + ⟨2⟩.length).put(⟨1⟩).put(⟨2⟩).array()</op>
    <op λ="L_bytes_slice" type="byte[]" args="byte[] double double" fallback="v🌵cant-slice" size="⟨1⟩.length">new Slice(⟨1⟩, ⟨2⟩, ⟨3⟩).delta()</op>
    <op λ="L_dataized" type="byte[]" args="byte[]">⟨1⟩</op>
    <op λ="L_os_name" type="byte[]" args="">System.getProperty("os.name").getBytes(java.nio.charset.StandardCharsets.UTF_8)</op>
    <op λ="L_posix_close" type="double" args="double">(double) org.eolang.posix.CStdLib.INSTANCE.close(new Int("descriptor", new Data.ToPhi(⟨1⟩)).it())</op>
    <op λ="L_win32_close" type="double" args="double">(double) org.eolang.sys.win32.Msvcrt.INSTANCE._close(new Int("descriptor", new Data.ToPhi(⟨1⟩)).it())</op>
    <op λ="L_chunk_size" type="double" args="double">(double) Heaps.INSTANCE.size(new Natural(new Expect&lt;&gt;("id", () -&gt; new Data.ToPhi(⟨1⟩))).it())</op>
    <op λ="L_chunk_read" type="byte[]" args="double double double" fallback="v🌵cant-read" size="Heaps.INSTANCE.size(new Natural(new Expect&lt;&gt;(&quot;id&quot;, () -&gt; new Data.ToPhi(⟨1⟩))).it())">Heaps.INSTANCE.fetched(new Natural(new Expect&lt;&gt;("id", () -&gt; new Data.ToPhi(⟨1⟩))).it(), new Natural(new Expect&lt;&gt;("offset", () -&gt; new Data.ToPhi(⟨2⟩))).it(), new Natural(new Expect&lt;&gt;("length", () -&gt; new Data.ToPhi(⟨3⟩))).it()).bytes().get()</op>
    <op λ="L_posix_gettimeofday" type="Phi" args="" fields="code seconds micros">new EOposix$EOgettimeofday().take(Phi.LAMBDA)</op>
    <op λ="L_win32_ftime64_s" type="Phi" args="" fields="code seconds micros">new EOwin32$EOftime64_s().take(Phi.LAMBDA)</op>
    <op λ="L_posix_env" type="Phi" args="byte[]" fields="code value">new PhApplication(new EOposix$EOenv(), "name", new Data.ToPhi(⟨1⟩)).take(Phi.LAMBDA)</op>
    <op λ="L_win32_env" type="Phi" args="byte[]" fields="code value">new PhApplication(new EOwin32$EOenv(), "name", new Data.ToPhi(⟨1⟩)).take(Phi.LAMBDA)</op>
    <op λ="L_posix_open" type="Phi" args="byte[] double double" fields="code message">new PhApplication(new EOposix$EOopen(), new Bind("pathname", new Data.ToPhi(⟨1⟩)), new Bind("flags", new Data.ToPhi(⟨2⟩)), new Bind("mode", new Data.ToPhi(⟨3⟩))).take(Phi.LAMBDA)</op>
    <op λ="L_win32_open" type="Phi" args="byte[] double double" fields="code message">new PhApplication(new EOwin32$EOopen(), new Bind("pathname", new Data.ToPhi(⟨1⟩)), new Bind("flags", new Data.ToPhi(⟨2⟩)), new Bind("mode", new Data.ToPhi(⟨3⟩))).take(Phi.LAMBDA)</op>
    <op λ="L_posix_read" type="Phi" args="double double" fields="code data">new PhApplication(new EOposix$EOread(), new Bind("descriptor", new Data.ToPhi(⟨1⟩)), new Bind("size", new Data.ToPhi(⟨2⟩))).take(Phi.LAMBDA)</op>
    <op λ="L_win32_read" type="Phi" args="double double" fields="code data">new PhApplication(new EOwin32$EOread(), new Bind("descriptor", new Data.ToPhi(⟨1⟩)), new Bind("size", new Data.ToPhi(⟨2⟩))).take(Phi.LAMBDA)</op>
    <xsl:for-each select="tokenize($folds, '\r?\n')[. != '']">
      <xsl:variable name="cells" select="tokenize(., '&#9;')"/>
      <op λ="{$cells[1]}" type="{$cells[2]}" args="{$cells[3]}">
        <xsl:value-of select="$cells[4]"/>
      </op>
    </xsl:for-each>
  </xsl:variable>
  <!--
  The operation of the stub of the formation of this entry, when Java can
  spell it as one expression over the operands of the stub, or nothing.
  That is when no λ spells the stub yet, the run never forked or threw,
  and its root is a symbol some operation computed, or a joined one,
  whose operands are, all the way down, constants, voids the stub
  dataizes, symbols other operations computed, or joined symbols. A void
  is the hole of the operand of the stub that reads it, an operation nests
  inside another one in parentheses, and a joined symbol is a Java ternary
  over its condition, as "eo:spelled-out" writes it.
  -->
  <xsl:function name="eo:fold" as="element()?">
    <xsl:variable name="lambda" select="(if (unparsed-text-available($stubs)) then unparsed-text-lines($stubs) else ())[tokenize(., '&#9;')[2] = $locator] ! tokenize(., '&#9;')[1]"/>
    <xsl:variable name="operands" select="$lambda ! subsequence($eo:stubs(.), 2)"/>
    <xsl:variable name="root" select="if (count($lambda) = 1 and empty($eo:operations[@λ = $lambda][empty(@proven)]) and map:size($eo:nodes) = 0 and empty(eo:thrown($eo:run))) then eo:root($eo:run) else ()"/>
    <xsl:variable name="type" select="$root[not(eo:constant(.))] ! eo:folding-as(.)"/>
    <xsl:variable name="java" select="$type ! eo:spelled-out($root, ., $operands)"/>
    <xsl:if test="exists($java)">
      <fold λ="{$lambda}" type="{$type}" args="{string-join($operands ! eo:held-as(substring-after(., ':')), ' ')}">
        <xsl:value-of select="$java"/>
      </fold>
    </xsl:if>
  </xsl:function>
  <!--
  The Java of a token as a value of a type, in the holes of the operands
  of a stub, or nothing when the token is none of the things "eo:fold"
  folds, or Java cannot read it as a value of that type. A joined symbol
  is its condition when its sides are true and false, the negation of its
  condition when they are false and true, and a Java ternary otherwise,
  which computes only the side its condition takes, as the fork in EO
  does. A joined symbol with a terminator on a side is not folded, since
  that side throws.
  -->
  <xsl:function name="eo:spelled-out" as="xs:string?">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="want" as="xs:string"/>
    <xsl:param name="operands" as="xs:string*"/>
    <xsl:choose>
      <xsl:when test="eo:constant($token)">
        <xsl:sequence select="eo:literal-of(eo:bytes($token), $want)"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $token)">
        <xsl:variable name="index" select="index-of($operands ! substring-before(., ':'), $eo:voids($token)[1])"/>
        <xsl:sequence select="for $at in $index[count($index) = 1] return eo:recast(concat('⟨', $at, '⟩'), eo:held-as(substring-after($operands[$at], ':')), $want)"/>
      </xsl:when>
      <xsl:when test="exists(key('eo:minted', $token, $eo:doc)) and empty(eo:recorded($token)) and exists(eo:op($token)) and count(eo:operands($token)) = count(eo:wants($token))">
        <xsl:variable name="op" select="eo:op($token)"/>
        <xsl:if test="exists($op/@fallback) and eo:bound-fallback($token, string($op/@fallback)) != ''">
          <xsl:sequence select="eo:taint(concat('The symbol ', $token, ' of the entry ', $number, ' cannot fold the ', string($op/@fallback), ' its caller binds'))"/>
        </xsl:if>
        <xsl:variable name="wants" select="eo:wants($token)"/>
        <xsl:variable name="parts" as="xs:string*" select="for $i in 1 to count($wants) return eo:spelled-out(eo:operands($token)[$i], $wants[$i], $operands)"/>
        <xsl:if test="count($parts) = count($wants)">
          <xsl:sequence select="eo:recast(concat('(', fold-left(1 to count($parts), replace(string(eo:operation($token)), '⟨([0-9]+)⟩', '⟪$1⟫'), function($java, $i) { replace($java, '⟪' || $i || '⟫', $parts[$i], 'q') }), ')'), eo:computing($token), $want)"/>
        </xsl:if>
      </xsl:when>
      <xsl:when test="exists(key('eo:joined', $token, $eo:doc)[1][empty(@terminator)])">
        <xsl:variable name="joined" select="key('eo:joined', $token, $eo:doc)[1]"/>
        <xsl:variable name="type" select="eo:folding-as($token)"/>
        <xsl:variable name="condition" select="eo:spelled-out(eo:condition($joined), 'boolean', $operands)"/>
        <xsl:variable name="sides" select="('left', 'right') ! eo:branch($joined, .)"/>
        <xsl:variable name="bits" select="$sides ! (if (eo:constant(.)) then upper-case(eo:bytes(.)) else '')"/>
        <xsl:variable name="parts" as="xs:string*" select="$type ! (for $side in $sides return eo:spelled-out($side, ., $operands))"/>
        <xsl:choose>
          <xsl:when test="empty($condition) or empty($type)"/>
          <xsl:when test="$type = 'boolean' and deep-equal($bits, ('FF-', '00-'))">
            <xsl:sequence select="eo:recast($condition, 'boolean', $want)"/>
          </xsl:when>
          <xsl:when test="$type = 'boolean' and deep-equal($bits, ('00-', 'FF-'))">
            <xsl:sequence select="eo:recast(concat('!', $condition), 'boolean', $want)"/>
          </xsl:when>
          <xsl:when test="count($parts) = 2">
            <xsl:sequence select="eo:recast(concat('(', $condition, ' ? ', $parts[1], ' : ', $parts[2], ')'), $type, $want)"/>
          </xsl:when>
        </xsl:choose>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java type a token is folded as, or nothing when "eo:fold" cannot
  fold it: the type its operation computes, the type of the operand of the
  stub a void is, a boolean for a constant of true or false, a double for
  a constant of eight bytes, bytes for any other constant, and, for a
  joined symbol, the one type both of its sides are folded as, or bytes
  when they disagree.
  -->
  <xsl:function name="eo:folding-as" as="xs:string?">
    <xsl:param name="token" as="xs:string"/>
    <xsl:variable name="joined" select="key('eo:joined', $token, $eo:doc)[1]"/>
    <xsl:variable name="types" select="$joined ! (for $side in ('left', 'right') return eo:folding-as(eo:branch(., $side)))"/>
    <xsl:choose>
      <xsl:when test="eo:constant($token)">
        <xsl:variable name="bits" select="upper-case(eo:bytes($token))"/>
        <xsl:sequence select="if ($bits = ('FF-', '00-')) then 'boolean' else if (matches($bits, '^([0-9A-F]{2}-){7}[0-9A-F]{2}$')) then 'double' else 'byte[]'"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $token)">
        <xsl:sequence select="eo:held-as($eo:voids($token)[2])"/>
      </xsl:when>
      <xsl:when test="exists($joined) and count($types) = 2">
        <xsl:sequence select="if ($types[1] = $types[2]) then $types[1] else 'byte[]'"/>
      </xsl:when>
      <xsl:when test="empty($joined)">
        <xsl:sequence select="eo:computing($token)"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!-- The Java type a stub takes an operand of this carrier as. -->
  <xsl:function name="eo:held-as" as="xs:string">
    <xsl:param name="carrier" as="xs:string"/>
    <xsl:sequence select="(map {'number': 'double', 'bool': 'boolean'}($carrier), 'byte[]')[1]"/>
  </xsl:function>
  <!--
  The Java of a value of one type, read as a value of another one, in
  parentheses where it is no single term, or nothing when "eo:cast"
  cannot read the one as the other.
  -->
  <xsl:function name="eo:recast" as="xs:string?">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="from" as="xs:string"/>
    <xsl:param name="to" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$from = $to">
        <xsl:sequence select="$java"/>
      </xsl:when>
      <xsl:when test="$from = 'byte[]' and $to = 'boolean'">
        <xsl:sequence select="concat('(', eo:cast($java, $from, $to), ')')"/>
      </xsl:when>
      <xsl:when test="($from = 'byte[]' and $to = 'double') or ($from = ('double', 'boolean') and $to = 'byte[]')">
        <xsl:sequence select="eo:cast($java, $from, $to)"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The name of the Java method that computes a symbol, which is the symbol
  itself, so that the Java reads as the protocol does.
  -->
  <xsl:function name="eo:name" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="$symbol"/>
  </xsl:function>
  <!--
  The local that holds a constant an operation names more than once, so that
  the constant is written into the method once, however large it is.
  -->
  <xsl:function name="eo:held" as="xs:string">
    <xsl:param name="local" as="xs:string"/>
    <xsl:param name="index" as="xs:integer"/>
    <xsl:sequence select="concat($local, '$', $index)"/>
  </xsl:function>
  <!--
  The Java of a symbol read where the atom needs it: the call of its
  method, with the records it takes, which the caller holds under the same
  names.
  -->
  <xsl:function name="eo:call" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="concat('this.', eo:name($symbol), '(', string-join(eo:params($symbol), ', '), ')')"/>
  </xsl:function>
  <!--
  The Java of the operation with the check of the bounds of its operands
  in front of it: while the operands stay in the bounds, the symbol
  computes what the operation computes, and out of them it gives the
  bytes of the fallback the caller binds. The template of the guard
  repeats the holes of the operation, so a hole that stands in it more
  than once and takes a constant is held in a local, the way the plain
  operation holds its own.
  -->
  <xsl:function name="eo:guarded" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="op" as="element()"/>
    <xsl:param name="wants" as="xs:string*"/>
    <xsl:param name="operands" as="xs:string*"/>
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:variable name="template" as="xs:string" select="concat('((long) ⟨2⟩ + (long) ⟨3⟩ &lt;= ', string($op/@size), ' ? ', string($op), ' : ⟨', count($wants) + 1, '⟩)')"/>
    <xsl:variable name="all-wants" as="xs:string*" select="($wants, 'byte[]')"/>
    <xsl:variable name="all-operands" as="xs:string*" select="($operands, $bytes)"/>
    <xsl:variable name="held" as="xs:integer*" select="for $i in 1 to count($all-wants) return (if (eo:constant($all-operands[$i]) and count(tokenize($template, '⟨' || $i || '⟩')) gt 2) then $i else ())"/>
    <xsl:variable name="filled" as="xs:string" select="fold-left(1 to count($all-wants), $template, function($java, $i) { replace($java, '⟨' || $i || '⟩', if ($i = $held) then eo:held(eo:name($symbol), $i) else eo:value($all-operands[$i], $all-wants[$i]), 'q') })"/>
    <xsl:sequence select="concat(string-join(for $i in $held return ('        final ' || $all-wants[$i] || ' ' || eo:held(eo:name($symbol), $i) || ' = ' || eo:value($all-operands[$i], $all-wants[$i]) || ';&#10;'), ''), '        return ', eo:cast($filled, eo:computing($symbol), $type), ';&#10;')"/>
  </xsl:function>
  <!--
  The first line of the table that spells the λ a minted symbol was
  minted by for that symbol, or nothing when no line does.
  -->
  <xsl:function name="eo:op" as="element()?">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="$eo:operations[@λ = eo:lambda($symbol)][empty(@proven) or eo:proven(eo:operands($symbol), string(@proven))][1]"/>
  </xsl:function>
  <!--
  Whether every operand is proven to be of a type: a constant of eight
  bytes, or a symbol the atom computes as a double, for a double. A void
  and a symbol kept as bytes prove nothing, since the bytes of a number
  may be of any width.
  -->
  <xsl:function name="eo:proven" as="xs:boolean">
    <xsl:param name="operands" as="xs:string*"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:sequence select="exists($operands) and (every $operand in $operands satisfies (if (eo:constant($operand)) then eo:folding-as($operand) = $type else eo:type($operand) = $type))"/>
  </xsl:function>
  <!-- The operation a minted symbol was minted by. -->
  <xsl:function name="eo:operation" as="element()">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="lambda" select="eo:lambda($symbol)"/>
    <xsl:variable name="op" select="eo:op($symbol)"/>
    <xsl:if test="empty($op)">
      <xsl:sequence select="eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' is minted by ', $lambda, ', which has no Java'))"/>
    </xsl:if>
    <xsl:sequence select="$op"/>
  </xsl:function>
  <!--
  A copy and any join containing one keep the selected object. Operations
  keep their primitive results. A join keeps a boolean if all returning
  arms are booleans or their exact FF- and 00- encodings. A double join
  needs at least one computed double and accepts eight-byte constants.
  Other symbols retain their bytes.
  -->
  <xsl:function name="eo:type" as="xs:string" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1]"/>
    <xsl:variable name="sides" select="$joined ! (eo:branch(., 'left'), eo:branch(., 'right'))[not(. = $joined/@terminator)]"/>
    <xsl:choose>
      <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc)) or exists(eo:callable-firing($symbol))">
        <xsl:sequence select="'Phi'"/>
      </xsl:when>
      <xsl:when test="exists($joined) and $sides[not(eo:constant(.))] ! eo:type(.) = 'Phi'">
        <xsl:sequence select="'Phi'"/>
      </xsl:when>
      <xsl:when test="exists($joined) and exists($sides[not(eo:constant(.))]) and (every $side in $sides satisfies (if (eo:constant($side)) then matches(eo:bytes($side), '^([0-9A-Fa-f]{2}-){7}[0-9A-Fa-f]{2}$') else eo:type($side) = 'double'))">
        <xsl:sequence select="'double'"/>
      </xsl:when>
      <xsl:when test="exists($sides) and (every $side in $sides satisfies (if (eo:constant($side)) then upper-case(eo:bytes($side)) = ('FF-', '00-') else eo:type($side) = 'boolean'))">
        <xsl:sequence select="'boolean'"/>
      </xsl:when>
      <xsl:when test="empty($joined) and eo:computing($symbol) = ('double', 'boolean')">
        <xsl:sequence select="eo:computing($symbol)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="'byte[]'"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java type the operation of a minted symbol computes, or nothing when
  the atom computes the symbol some other way: a void, a symbol of a stub
  the table of operations does not spell, or of a field of a record. An
  operation that hands its one operand on as it is, as "eo:handed" tells,
  computes a double when that operand is one.
  -->
  <xsl:function name="eo:computing" as="xs:string?">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:if test="exists(key('eo:minted', $symbol, $eo:doc)) and not(map:contains($eo:voids, $symbol)) and empty(eo:recorded($symbol))">
      <xsl:sequence select="if (eo:handed($symbol)) then 'double' else string(eo:op($symbol)/@type)[. != '']"/>
    </xsl:if>
  </xsl:function>
  <!--
  Whether a minted symbol is a double its operation only hands on: the
  Java of the operation is its one operand, as the one of "L_dataized"
  is, and that operand is a symbol of the type double.
  -->
  <xsl:function name="eo:handed" as="xs:boolean">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:sequence select="normalize-space(eo:op($symbol)) = '⟨1⟩' and count($operands) = 1 and not(eo:constant($operands[1])) and eo:type($operands[1]) = 'double'"/>
  </xsl:function>
  <!-- The Java of a token, as a value of the type its reader wants. -->
  <xsl:function name="eo:value" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="want" as="xs:string"/>
    <xsl:sequence select="if (eo:constant($token)) then eo:literal-of(eo:bytes($token), $want) else eo:cast(eo:call($token), eo:type($token), $want)"/>
  </xsl:function>
  <!--
  The Java types the operation of a minted symbol reads its operands as,
  one for every operand the symbol was made of: a double for the one
  operand of a symbol "eo:handed" tells is a double handed on.
  -->
  <xsl:function name="eo:wants" as="xs:string*">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="op" select="eo:operation($symbol)"/>
    <xsl:variable name="wants" select="if (eo:handed($symbol)) then 'double' else tokenize($op/@args, ' ')"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:if test="count($operands) != count($wants)">
      <xsl:sequence select="eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' has ', count($operands), ' operands, while ', $op/@λ, ' takes ', count($wants)))"/>
    </xsl:if>
    <xsl:sequence select="$wants"/>
  </xsl:function>
  <!--
  The Java of the operation of a minted symbol, with every hole filled by
  its operand, or by the local that holds it, when its number is held.
  -->
  <xsl:function name="eo:filled" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="held" as="xs:integer*"/>
    <xsl:variable name="wants" select="eo:wants($symbol)"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:sequence select="fold-left(1 to count($wants), string(eo:operation($symbol)), function($java, $i) { replace($java, '⟨' || $i || '⟩', if ($i = $held) then eo:held(eo:name($symbol), $i) else eo:value($operands[$i], $wants[$i]), 'q') })"/>
  </xsl:function>
</xsl:stylesheet>
