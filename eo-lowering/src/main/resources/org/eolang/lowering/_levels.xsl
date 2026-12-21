<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo map xs" id="_levels" version="3.0">
  <!--
  Here we write the atom of an entry whose run comes back to the entry
  itself, one level deeper. The atom computes every level of that
  recursion in a "Level" of its own, an inner class, and a level that
  needs only numbers holds them as doubles.
  -->
  <!--
  The whole Java file of an atom whose run comes back to the entry itself,
  as "eo:repeated" tells. The atom computes every level of that recursion
  in a "Level" of its own, an inner class, and not in a copy of the entry
  that EO dataizes, whose atom would compute all of it again. The level
  holds its voids as doubles, as "eo:flat" builds it, when it can, and
  the copy of the entry at that level otherwise.
  -->
  <xsl:function name="eo:leveled" as="xs:string">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:sequence select="eo:level('        return new Level(this.take(&quot;ρ&quot;)).lambda();&#10;', '        private final Phi copy;&#10;&#10;        Level(final Phi copy) {&#10;            this.copy = copy;&#10;        }&#10;&#10;        Phi lambda() {&#10;', $body, $pieces, ())"/>
  </xsl:function>
  <!--
  The whole Java file of an atom with a "Level", which the lambda of the
  atom starts, and whose class opens with the head given. The lambda of
  the level and every method that reads what the level holds, the copy
  of the entry, as "eo:copying" tells, or one of the fields named, or
  calls a method that does, belong to the level, which keeps what they
  compute for itself. Every other method reads nothing but the "ρ" of
  the copy, which is the same object at every level, so the atom keeps
  what it computes once for all of them.
  -->
  <xsl:function name="eo:level" as="xs:string">
    <xsl:param name="top" as="xs:string"/>
    <xsl:param name="head" as="xs:string"/>
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:param name="fields" as="xs:string*"/>
    <xsl:variable name="own" select="eo:owned($pieces, $fields)"/>
    <xsl:variable name="shared" select="($pieces ! map:keys(.))[not(. = $own)]"/>
    <xsl:variable name="class" select="eo:class()"/>
    <xsl:variable name="level" select="concat('&#10;    private final class Level {&#10;', $head, eo:leveling('    ' || $body, $shared, $class), '        }&#10;', string-join($pieces[map:keys(.) = $own] ! eo:leveling(eo:primitive-cache(.?*, map:keys(.)), $shared, $class), ''), '    }&#10;')"/>
    <xsl:sequence select="eo:java($top, string-join($pieces[not(map:keys(.) = $own)] ! eo:primitive-cache(.?*, map:keys(.), 'Boolean'), '') || $level)"/>
  </xsl:function>
  <!-- Methods that read the copy or values that vary between recursive levels. -->
  <xsl:function name="eo:owned" as="xs:string*">
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:param name="fields" as="xs:string*"/>
    <xsl:variable name="calls" as="map(xs:string, xs:string*)" select="map:merge($pieces ! map {map:keys(.): eo:calls(.?*)})"/>
    <xsl:sequence select="eo:spread($calls, $pieces[eo:copying(.?*) or (some $field in $fields satisfies matches(.?*, concat('this\.', $field, '([^\w(]|$)')))] ! map:keys(.))"/>
  </xsl:function>
  <!-- The methods of symbols and records a piece of Java calls, each once. -->
  <xsl:function name="eo:calls" as="xs:string*">
    <xsl:param name="java" as="xs:string"/>
    <xsl:sequence select="distinct-values(analyze-string($java, 'this\.([𝜎𝑛𝑒][0-9_]*)\(')//*:group[@nr = 1] ! string(.))"/>
  </xsl:function>
  <!--
  The whole Java file of an atom with a "Level" that holds the voids of
  the entry as doubles and gives its data back as a double, or nothing
  when such a level cannot compute what the atom computes. The level
  needs nothing else from the copy of the entry, so the atom builds no
  copy and no number for any level, and no object for what a level
  gives. That holds when every void the level reads off its copy, as
  "eo:own" finds them, is a number the entry binds and every flow
  dataizes, as "eo:steady" tells, every cut that comes back to the entry
  is dataized by every reader, as "eo:dataized" tells, and every flow
  returns a number. The level takes the double of every void of the
  next level, as "eo:figure" reads the argument the cut binds to it, and
  computes that level right where the reader dataizes the cut, as the
  copy would be computed. The level keeps the double of a void in a field
  named after its symbol, and reads it where it dataized the void, as
  "eo:unboxed" explains. A method no one calls any more, such as the one
  of the copy of the cut, is left out. A level that still reads its copy
  anywhere is no such level.
  -->
  <xsl:function name="eo:flat" as="element(flat)?">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="pieces" as="map(xs:string, xs:string)*"/>
    <xsl:variable name="voids" select="eo:own()"/>
    <xsl:variable name="cuts" select="($pieces ! map:keys(.))[exists(key('eo:deferred', ., $eo:doc)[1] ! eo:repeated(.))]"/>
    <xsl:variable name="all" select="string-join(($body, $pieces ! .?*), '')"/>
    <xsl:if test="eo:steady($voids) and eo:numbered() and (every $cut in $cuts satisfies eo:dataized($cut, $all)) and (every $line in tokenize($body, '&#10;')[matches(., '^ *return ')] satisfies matches($line, '^ *return new Data\.ToPhi\(.+\);$'))">
      <xsl:variable name="args" as="map(xs:string, xs:string)" select="map:merge($cuts ! map {.: eo:unboxed(eo:passing(., $voids), $voids, $cuts)})"/>
      <xsl:variable name="fresh" select="eo:pieces(string-join($args?*, ''), $pieces ! map:keys(.))"/>
      <xsl:variable name="rewritten" as="map(xs:string, xs:string)*" select="($pieces, $fresh) ! map:for-each(., function($name, $java) { map {$name: if ($name = $cuts) then eo:cached('double', $name, concat('new Level(', $args($name), ').lambda()')) else if ($name = $voids) then concat('&#10;    private byte[] ', $name, '() {&#10;        return ', eo:cast('this.' || $name, 'double', 'byte[]'), ';&#10;    }&#10;') else eo:round-trip(eo:unboxed($java, $voids, $cuts))} })"/>
      <xsl:variable name="lambda" select="replace(eo:unboxed($body, $voids, $cuts), '^( *)return new Data\.ToPhi\((.+)\);$', '$1return $2;', 'm')"/>
      <xsl:variable name="used" select="eo:called(map:merge($rewritten ! map {map:keys(.): eo:calls(.?*)}), eo:calls($lambda))"/>
      <xsl:variable name="live" select="$rewritten[map:keys(.) = $used]"/>
      <xsl:variable name="owned" select="eo:owned($live, $voids)"/>
      <xsl:variable name="locals" select="eo:locals($lambda, $live, ('', $owned))"/>
      <xsl:variable name="retained" select="for $piece in $live return $locals(map:keys($piece)) ! map{map:keys($piece): .}"/>
      <xsl:variable name="parameters" select="string-join($voids ! concat('final double ', .), ', ')"/>
      <xsl:variable name="arguments" select="string-join($voids ! concat('new Dataized(', eo:object(.), ').asNumber()'), ', ')"/>
      <xsl:variable name="head" select="concat(string-join($voids ! concat('        private final double ', ., ';&#10;'), ''), '&#10;        Level(', $parameters, ') {&#10;', string-join($voids ! concat('            this.', ., ' = ', ., ';&#10;'), ''), '        }&#10;&#10;        double lambda() {&#10;')"/>
      <xsl:variable name="top" select="concat('        return new Data.ToPhi(new Level(', $arguments, ').lambda());&#10;')"/>
      <xsl:variable name="java" select="eo:level($top, $head, $locals(''), $retained, $voids)[not(contains(., 'this.copy'))]"/>
      <xsl:if test="exists($java)">
        <flat>
          <xsl:variable name="reading" select="$locals('') || string-join($retained[map:keys(.) = $owned] ! .?*, '')"/>
          <xsl:variable name="capture" select="distinct-values(eo:calls($reading))[not(. = $owned)]"/>
          <xsl:variable name="signature" select="$capture[count($capture) = 1][eo:type(.) = 'double' or (eo:type(.) = 'byte[]' and eo:count($reading, 'this.' || . || '()') = eo:count($reading, eo:cast('this.' || . || '()', 'byte[]', 'double')))] ! eo:signature(., 'ρ.')"/>
          <xsl:variable name="effects" select="matches($reading, 'this\.take\(|new (Dataized|Ph)|throw ')"/>
          <xsl:variable name="operations" select="('L_number_plus', 'L_number_minus', 'L_number_times', 'L_number_div', 'L_number_abs', 'L_number_floor', 'L_number_neg', 'L_number_gt', 'L_number_lt', 'L_dataized', 'L_bytes_as_bytes')"/>
          <xsl:variable name="pure" select="every $slot in ($retained[map:keys(.) = $owned] ! map:keys(.)) satisfies ($slot = ($cuts, $voids) or exists(key('eo:joined', $slot, $eo:doc)[empty(@terminator)]) or exists(key('eo:minted', $slot, $eo:doc)[eo:lambda($slot) = $operations]))"/>
          <xsl:variable name="scheduled" select="if ($pure and not($effects) and (empty($capture) or (count($voids) = 1 and exists($signature)))) then eo:scheduled(eo:unwrapped($lambda, $capture), map:merge($live[map:keys(.) = $owned] ! map:for-each(., function($name, $java) { map {$name: eo:unwrapped($java, $capture)} })), $voids, $capture) else ()"/>
          <xsl:choose>
            <xsl:when test="exists($scheduled) and empty($capture)">
              <java>
                <xsl:value-of select="eo:java('        return new Data.ToPhi(number(' || $arguments || '));&#10;', '&#10;    private static double number(' || $parameters || ') {&#10;' || $scheduled || '    }&#10;')"/>
              </java>
            </xsl:when>
            <xsl:when test="count($voids) = 1 and exists($signature) and not($effects) and $pure">
              <xsl:sequence select="eo:closure($java, $capture, $signature, $voids, $parameters, $arguments, $scheduled)"/>
            </xsl:when>
            <xsl:otherwise>
              <java>
                <xsl:value-of select="$java"/>
              </java>
            </xsl:otherwise>
          </xsl:choose>
        </flat>
      </xsl:if>
    </xsl:if>
  </xsl:function>
  <!--
  The voids of the entry a level reads off its copy, which are all of
  them but the ones whose path starts at "ρ", since those are the same at
  every level, in the order phino minted them.
  -->
  <xsl:function name="eo:own" as="xs:string*">
    <xsl:sequence select="sort(map:keys($eo:voids)[tokenize($eo:voids(.)[1], '\.')[1] != 'ρ'], (), eo:serial#1)"/>
  </xsl:function>
  <!--
  Whether a level can take these voids of the entry as doubles: each one
  is a number the entry binds right on itself, the entry binds nothing
  else, and every flow dataizes each of them, as "eo:certain" finds, so
  that a level that dataizes them all before it starts computes nothing
  that EO would not.
  -->
  <xsl:function name="eo:steady" as="xs:boolean">
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:variable name="certain" select="eo:certain(if (map:contains($eo:nodes, '')) then $eo:nodes('') else map:keys($eo:leaves) ! eo:root($eo:leaves(.)), ())"/>
    <xsl:sequence select="(every $void in $voids satisfies $eo:voids($void)[2] = 'number' and not(contains($eo:voids($void)[1], '.')) and $void = $certain) and deep-equal(sort($voids ! $eo:voids(.)[1]), sort(eo:binds($eo:entry ! eo:record(.))/@attr ! string(.)))"/>
  </xsl:function>
  <!--
  The symbols these ones read for sure, and the ones those read for sure
  in turn, again and again, until no new one comes. A minted symbol reads
  all of its operands, and a joined symbol reads its condition, but only
  one of its branches, which may be either.
  -->
  <xsl:function name="eo:certain" as="xs:string*">
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="seen" as="xs:string*"/>
    <xsl:variable name="next" select="distinct-values($fresh ! (if (exists(key('eo:joined', ., $eo:doc))) then eo:condition(key('eo:joined', ., $eo:doc)[1]) else if (exists(key('eo:minted', ., $eo:doc))) then eo:operands(.) else ()))[not(eo:constant(.))][not(. = ($seen, $fresh))]"/>
    <xsl:sequence select="if (empty($next)) then ($seen, $fresh) else eo:certain($next, ($seen, $fresh))"/>
  </xsl:function>
  <!--
  Whether the body of the entry is a number, as the protocol names the
  object around its data, or, when it names none, as the tables of
  "eo:infer" say, so that every flow returns its data as a double.
  -->
  <xsl:function name="eo:numbered" as="xs:boolean">
    <xsl:sequence select="if (exists($eo:around)) then $eo:around = 'Φ.number' else (exists(eo:returns($locator)) and (every $type in eo:returns($locator) satisfies $type = 'Φ.number'))"/>
  </xsl:function>
  <!--
  Whether every reader of a cut, in the Java of the atom, dataizes it,
  into bytes or into a double, and does nothing else with it.
  -->
  <xsl:function name="eo:dataized" as="xs:boolean">
    <xsl:param name="cut" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:variable name="call" select="concat('this.', $cut, '()')"/>
    <xsl:sequence select="eo:count($java, $call) = eo:count($java, eo:cast($call, 'Phi', 'double')) + eo:count($java, eo:cast($call, 'Phi', 'byte[]'))"/>
  </xsl:function>
  <!-- How many times a piece of text stands in a text. -->
  <xsl:function name="eo:count" as="xs:integer">
    <xsl:param name="text" as="xs:string"/>
    <xsl:param name="piece" as="xs:string"/>
    <xsl:sequence select="(string-length($text) - string-length(replace($text, $piece, '', 'q'))) idiv string-length($piece)"/>
  </xsl:function>
  <!--
  The Java of the doubles a cut hands to the next level, one for every
  void, in the order of the voids: the argument the copy of the cut
  binds to that void, as "eo:figure" reads it, or dataized, when it is
  no meta.
  -->
  <xsl:function name="eo:passing" as="xs:string">
    <xsl:param name="cut" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:variable name="binds" select="eo:binds(eo:record(eo:repeated(key('eo:deferred', $cut, $eo:doc)[1])))"/>
    <xsl:variable name="prefix" select="concat('The looped symbol ', $cut, ' of the entry ', $number)"/>
    <xsl:sequence select="string-join(for $void in $voids return $binds[@attr = $eo:voids($void)[1]] ! (if (self::meta) then eo:figure(normalize-space(.), $prefix, true()) else concat('new Dataized(', eo:bound(., $prefix), ').asNumber()')), ', ')"/>
  </xsl:function>
  <!--
  The Java of a level that holds its voids as doubles, in fields named
  after their symbols, and gives the data of a cut back as a double: a
  void dataized off the copy is the double of its field, and so are the
  bytes of a void read as a double, while a cut dataized is the double
  its method gives, as bytes when a reader wants bytes.
  -->
  <xsl:function name="eo:unboxed" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="voids" as="xs:string*"/>
    <xsl:param name="cuts" as="xs:string*"/>
    <xsl:variable name="pairs" as="array(xs:string)*" select="($voids ! ([eo:cast(eo:object(.), 'Phi', 'double'), 'this.' || .], [eo:cast(eo:object(.), 'Phi', 'byte[]'), eo:cast('this.' || ., 'double', 'byte[]')], [eo:cast(eo:call(.), 'byte[]', 'double'), 'this.' || .]), $cuts ! ([eo:cast(eo:call(.), 'Phi', 'double'), eo:call(.)], [eo:cast(eo:call(.), 'Phi', 'byte[]'), eo:cast(eo:call(.), 'double', 'byte[]')]))"/>
    <xsl:sequence select="fold-left($pairs, $java, function($text, $pair) { replace($text, $pair(1), $pair(2), 'q') })"/>
  </xsl:function>
  <!--
  The methods these ones are, and every method one of them calls, again
  and again, until no new one comes.
  -->
  <xsl:function name="eo:called" as="xs:string*">
    <xsl:param name="calls" as="map(xs:string, xs:string*)"/>
    <xsl:param name="marked" as="xs:string*"/>
    <xsl:variable name="fresh" select="distinct-values($marked ! $calls(.))[not(. = $marked)]"/>
    <xsl:sequence select="if (empty($fresh)) then $marked else eo:called($calls, ($marked, $fresh))"/>
  </xsl:function>
  <!--
  Whether a method reads the copy of the entry, which is the "ρ" of the
  atom: it takes anything off the atom but the "ρ" of that "ρ", which is
  the same at every level, or hands the atom itself to someone.
  -->
  <xsl:function name="eo:copying" as="xs:boolean">
    <xsl:param name="java" as="xs:string"/>
    <xsl:variable name="rest" select="replace($java, 'this\.take\(&quot;ρ&quot;\)\.take\(&quot;ρ&quot;\)', '')"/>
    <xsl:sequence select="contains($rest, 'this.take(') or matches($rest, '[^.\w]this\s*[,)]')"/>
  </xsl:function>
  <!--
  The methods these ones are, and every method that calls one of them,
  again and again, until no new one comes.
  -->
  <xsl:function name="eo:spread" as="xs:string*">
    <xsl:param name="calls" as="map(xs:string, xs:string*)"/>
    <xsl:param name="marked" as="xs:string*"/>
    <xsl:variable name="fresh" select="map:keys($calls)[not(. = $marked)][$calls(.) = $marked]"/>
    <xsl:sequence select="if (empty($fresh)) then $marked else eo:spread($calls, ($marked, $fresh))"/>
  </xsl:function>
  <!--
  The Java of the atom moved into a "Level": one step deeper, reading
  the copy of the level where it read the "ρ" of the atom, and calling a
  method the atom keeps for all levels on the atom.
  -->
  <xsl:function name="eo:leveling" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="shared" as="xs:string*"/>
    <xsl:param name="class" as="xs:string"/>
    <xsl:variable name="copied" select="replace(replace($java, '&#10;(.)', '&#10;    $1'), 'this\.take\(&quot;ρ&quot;\)', 'this.copy')"/>
    <xsl:sequence select="string-join(analyze-string($copied, 'this\.([𝜎𝑛𝑒][0-9_]*)\(')/* ! (if (self::*:match and string(*:group) = $shared) then concat($class, '.this.', *:group, '(') else string(.)), '')"/>
  </xsl:function>
</xsl:stylesheet>
