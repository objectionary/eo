<?xml version="1.0" encoding="UTF-8"?>
<!--
* SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
* SPDX-License-Identifier: MIT
-->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" xmlns:eo="https://www.eolang.org" xmlns:map="http://www.w3.org/2005/xpath-functions/map" xmlns:err="http://www.w3.org/2005/xqt-errors" xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="eo err map xs" id="rendering" version="3.0">
  <!--
  Here the protocol of one entry becomes the Java class of one atom. The
  input is the protocol phino wrote for that entry, and the output is either
  "atom", holding the path of the file under the directory of generated
  sources, the Java to put there, and how many voids it reads, statements it
  computes, and conditions it forks on, or "taint", holding why there is none.
  The protocol is the run of the entry, written as a tree. A run forks
  where a λ function branches on a value nobody worked out. phino morphs
  both sides first, and when they come to one term up to their symbols it
  joins them into a fresh symbol that stands for either, and the run goes
  on as one. Otherwise the run splits at the fork into two flows, and the
  record of the fork holds both: its left side holds what the flow that
  takes the left side did from the fork on, to the end of the run, and its
  right side the same for the other flow. A fork a flow meets inside a side
  is nested inside that side the same way, and a fork on a condition the
  flow decided before only says which side it takes again. The blocks the
  fork sat inside, the firings of λ functions, the dataizations and the
  morphs, close inside each side, where their records after the fork stand
  one after another, innermost block first. So a leaf of the tree, which
  is a side no fork splits, or the whole run when nothing forked, is one
  way the run went, named by the decisions of the forks above it, and the
  tree is a tree of ifs. The lambda of the atom is that tree: every if
  asks the condition of one fork, and every leaf of the tree returns what its flow came to, or throws
  the message its flow stopped at, when the side the flow took is a copy of
  "throw", which every "T" became before the world was merged. A flow that
  came to neither a root nor a throw makes the entry a taint, and so does
  a side phino never ran, as when it cuts the flows, and so does a throw
  whose message is no string literal.
  The protocol says what fired and off which symbols, and every symbol but
  a symbolized one is a private method of the atom, which computes it only
  when a reader calls it: a void is read off the object the atom lives in,
  a minted symbol is the operation of its λ, or a field of the record its λ
  answered, when that λ is a call that answers one, a symbolized one is a literal
  in the place of every call, a joined one is an if that returns one branch
  or the other, or throws the message of the copy of "throw" that a side
  raised, or a failure when that side came to a bare ⊥, when phino took
  that side for the terminator, and a deferred one is the copy of an object of the entry,
  or of an object a record of the protocol spells out, with
  its arguments bound, which phino left for the run to work out. A copy
  of the fork an atom answers inside a bool is an if on the condition of
  the fork, which returns the side the condition takes. A loop
  phino cut gets no symbol, so a flow that met one makes the entry a taint.
  The copy is made where phino defers it, and dataized only where a λ reads
  it as an operand, since phino read it as data right there. The root of a flow is
  returned inside the object the protocol names around it, when the answer
  of the morph of the body is an object of the world applied to its "φ"
  alone, since such an object dataizes through its "φ" and the data of the
  root is the data of that "φ": a string, for example, is "Φ.string" applied
  to its bytes again, and a number is what "Data.ToPhi" makes of its double.
  Otherwise the root is returned as the object it is when it is a void or
  a copy, and bare when it is data the atom computed or a constant the flow
  came down to. Bare data loses the object around it, so then the tables of
  "eo:infer" are asked what the body returns, and an entry whose body is
  not a number, a bool or bytes is a taint: a string would lose every
  attribute of its own, and so would an "i16". Nothing is computed before a
  reader asks for it, so what one flow alone needs is computed on that flow
  alone, and the branch of a joined symbol that its condition does not take
  is never computed at all. An entry whose protocol defines one
  symbol twice is a taint, since phino promises to mint every symbol once
  and the atom could not tell which of the two values a reader of the symbol
  means.
  A taint is raised as an error and caught once, at the top, since there is
  no half of an atom worth writing.
  The class is named by "_java-names.xsl", the same functions the transpiler
  names every class with, because the transpiler names every reference to
  the atom by that rule and javac finds the class only under that one name.
  -->
  <xsl:import href="/org/eolang/lowering/_java-names.xsl"/>
  <xsl:include href="/org/eolang/lowering/_returns.xsl"/>
  <xsl:include href="/org/eolang/lowering/_numeric.xsl"/>
  <xsl:output encoding="UTF-8" method="xml"/>
  <!-- The number of the entry, the one "entries.tsv" gives it. -->
  <xsl:param name="number" as="xs:string" select="''"/>
  <!-- The locator of the formation of the entry. -->
  <xsl:param name="locator" as="xs:string" select="''"/>
  <!-- The locator of the top object of the source the formation is in. -->
  <xsl:param name="top" as="xs:string" select="''"/>
  <!-- The XMIR of that source, as a URI. -->
  <xsl:param name="source" as="xs:string" select="''"/>
  <xsl:param name="sources" as="xs:string" select="''"/>
  <!-- The table of voids the planting wrote, as a URI. -->
  <xsl:param name="voids" as="xs:string" select="''"/>
  <!-- The table of stubs the planting wrote, as a URI. -->
  <xsl:param name="stubs" as="xs:string" select="''"/>
  <!--
  The operations of the rows whose formations were rendered before this
  entry and fold, one per line, each as its λ, the Java type it computes,
  the Java types of its operands and its Java, with a tab between them.
  -->
  <xsl:param name="folds" as="xs:string" select="''"/>
  <xsl:param name="closures" as="xs:string" select="''"/>
  <xsl:variable name="eo:closures" select="if ($closures = '') then () else parse-xml($closures)/closures/closure"/>
  <!--
  The directory with the tables of "eo:infer", as a URI, which holds
  "facts.xml" and "answers.xml". The tables are opened only when the root
  of a flow is data, since the tables of eo-runtime are large and nothing
  else asks about the body.
  -->
  <xsl:param name="inference" as="xs:string" select="''"/>
  <xsl:variable name="eo:entry-formation" as="element(o)?" select="(doc($source)//o[@loc = $locator])[1]"/>
  <xsl:variable name="eo:tables" as="xs:string" select="if (ends-with($inference, '/')) then $inference else concat($inference, '/')"/>
  <xsl:variable name="eo:facts" as="document-node()" select="document(concat($eo:tables, 'facts.xml'))"/>
  <xsl:variable name="eo:answers" as="document-node()" select="document(concat($eo:tables, 'answers.xml'))"/>
  <xsl:variable name="eo:cactoos" select="'🌵'"/>
  <xsl:variable name="eo:fork-sides" select="('left', 'right') ! concat(., $eo:cactoos)"/>
  <xsl:variable name="eo:alpha" select="'α'"/>
  <xsl:variable name="eo:phi" select="'φ'"/>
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
  <xsl:key name="eo:minted" match="minted" use="@symbol"/>
  <xsl:key name="eo:joined" match="joined" use="@symbol"/>
  <xsl:key name="eo:symbolized" match="symbolized" use="@symbol"/>
  <xsl:key name="eo:number" match="dataized[@number] | symbolized[@number]" use="upper-case(normalize-space(.))"/>
  <xsl:key name="eo:deferred" match="deferred | looped[@symbol] | fed | opaque" use="@symbol"/>
  <xsl:key name="eo:recorded" match="applied | formed" use="@meta"/>
  <xsl:key name="eo:written" match="o[@loc]" use="@loc"/>
  <xsl:key name="eo:aliased" match="answered | morphed | bound | shared | evaluated | remembered[@meta]" use="@meta"/>
  <xsl:key name="eo:binding" match="bound" use="@meta"/>
  <xsl:key name="eo:dataization" match="manufactured | dataized" use="@meta"/>
  <xsl:key name="eo:memoized" match="memoized" use="key('eo:recorded', @of)[1][self::formed][@of] ! eo:copy(.)"/>
  <!-- The inputs of this entry, keyed by their symbol or their callable λ. -->
  <xsl:variable name="eo:inputs" as="map(xs:string, xs:string+)">
    <xsl:map>
      <xsl:for-each select="unparsed-text-lines($voids)[tokenize(., '&#9;')[2] = $number]">
        <xsl:variable name="cells" select="tokenize(., '&#9;')"/>
        <xsl:map-entry key="$cells[1]" select="subsequence($cells, 3)"/>
      </xsl:for-each>
    </xsl:map>
  </xsl:variable>
  <xsl:variable name="eo:callables" as="xs:string*" select="map:keys($eo:inputs)[$eo:inputs(.)[2] = 'callable']"/>
  <xsl:variable name="eo:voids" as="map(xs:string, xs:string+)" select="map:remove($eo:inputs, $eo:callables)"/>
  <!--
  The stubs of the table of operations the planting wrote for the formations
  of the world, by λ, each as the path of its formation and the name and
  the carrier of every operand it dataizes, with a colon between them.
  -->
  <xsl:variable name="eo:stubs" as="map(xs:string, xs:string+)">
    <xsl:map>
      <xsl:for-each select="unparsed-text-lines($stubs)[. != '']">
        <xsl:variable name="cells" select="tokenize(., '&#9;')"/>
        <xsl:map-entry key="$cells[1]" select="$cells[position() ge 3]"/>
      </xsl:for-each>
    </xsl:map>
  </xsl:variable>
  <xsl:variable name="eo:doc" select="/"/>
  <!--
  The dataization of the entry, which is the whole run: phino morphs the
  entry, takes its "φ", morphs that, which is the body, and goes on until it
  comes down to data, which is the root.
  -->
  <xsl:variable name="eo:run" as="element()?" select="$eo:doc/protocol/dataize"/>
  <!--
  The answer of the morph of the body, or nothing: the morph that phino
  starts on the object the first box of the run binds, since that box takes
  the "φ" of the entry, which is the body.
  -->
  <xsl:variable name="eo:answer" as="element()?" select="$eo:run/morph[@at = $eo:run/boxed[1]/@meta]/morphed[last()]"/>
  <!--
  The meta of the copy the entry is, or nothing: the answer of the morph
  that phino starts the run with, on the entry itself.
  -->
  <xsl:variable name="eo:entry" as="xs:string?" select="$eo:run/morph[@at = $eo:run/@at]/morphed[last()]/@meta ! string(.)"/>
  <!-- The sign a decision is spelled with, for every side a fork may take. -->
  <xsl:variable name="eo:signs" as="map(xs:string, xs:string)" select="map {'left': '+', 'right': '-'}"/>
  <!--
  The leaves of the tree of ifs: every side of a fork that no fork splits
  again, and the run itself when nothing forked, by the place it ends at,
  which is all of the decisions above it spelled one after another.
  -->
  <xsl:variable name="eo:leaves" as="map(xs:string, element())" select="map:merge(for $leaf in ($eo:run | $eo:doc//forked[@on]/(left | right))[not(.//forked[@on])] return map {eo:place(eo:where($leaf)): $leaf}, map {'duplicates': 'use-first'})"/>
  <!-- The forks of the tree of ifs: for every place a flow forked at, the condition it forked on there. -->
  <xsl:variable name="eo:nodes" as="map(xs:string, xs:string)" select="map:merge($eo:doc//forked[@on] ! map {eo:place(eo:where(.)): string(@on)}, map {'duplicates': 'use-first'})"/>
  <xsl:template match="/">
    <rendered>
      <xsl:try>
        <xsl:sequence select="eo:unobserved()"/>
        <xsl:sequence select="eo:checked()"/>
        <xsl:if test="exists($eo:payload) and empty($eo:wrapper)">
          <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' dataizes ', $eo:applied/@of, ' without preserving its input ', $eo:payload))"/>
        </xsl:if>
        <xsl:variable name="reached" select="eo:reached()"/>
        <xsl:for-each select="($eo:doc//evaluate[@λ = $eo:callables]/minted[not(@symbol = $reached)])[1]">
          <xsl:sequence select="eo:taint('The entry ' || $number || ' lost the result of the application that minted ' || @symbol)"/>
        </xsl:for-each>
        <xsl:for-each select="$eo:doc//opaque[@symbol = $reached][$eo:voids(substring-before(@of, '.'))[2] = 'tuple'][exists(eo:returning())]">
          <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' depends on an unresolved branch on the tuple tail at ', @of))"/>
        </xsl:for-each>
        <xsl:variable name="body" select="eo:kept($reached) || eo:block((), 2)"/>
        <xsl:variable name="symbols" as="map(xs:string, xs:string)*" select="$reached ! map {eo:name(.): concat('&#10;', eo:method(.))}"/>
        <xsl:variable name="pieces" as="map(xs:string, xs:string)*" select="($symbols, eo:pieces($body || string-join($symbols ! .?*, ''), ()))"/>
        <xsl:variable name="recursive" select="some $piece in $pieces satisfies contains($piece?*, 'new Level(')"/>
        <xsl:variable name="flat" select="if ($recursive) then eo:flat($body, $pieces) else ()"/>
        <xsl:variable name="java" select="if (exists($flat)) then $flat/java else if ($recursive) then eo:leveled($body, $pieces) else eo:localized($body, eo:linked($body, $pieces))"/>
        <atom file="{eo:file()}" voids="{count($reached[map:contains($eo:voids, .)])}" statements="{count($reached[exists(key('eo:minted', ., $eo:doc)) or exists(key('eo:joined', ., $eo:doc)) or exists(key('eo:deferred', ., $eo:doc))])}" branches="{map:size($eo:nodes) + count($reached[exists(key('eo:joined', ., $eo:doc))])}">
          <xsl:if test="contains($java, 'static Phi literal(')">
            <xsl:attribute name="numeric" select="'true'"/>
          </xsl:if>
          <xsl:value-of select="$java"/>
        </atom>
        <xsl:sequence select="$flat/closure"/>
        <xsl:sequence select="eo:fold()"/>
        <xsl:catch errors="eo:taint">
          <taint>
            <xsl:value-of select="$err:description"/>
          </taint>
        </xsl:catch>
      </xsl:try>
    </rendered>
  </xsl:template>
  <!--
  An opaque input may appear in the bindings that construct a formation.
  Any other mention means the trace can observe the mock.
  -->
  <xsl:function name="eo:unobserved" as="empty-sequence()">
    <xsl:for-each select="map:keys($eo:voids)[$eo:voids(.)[2] = 'unused']">
      <xsl:variable name="symbol" select="."/>
      <xsl:variable name="path" select="$eo:voids($symbol)[1]"/>
      <xsl:variable name="binding" select="tokenize($path, '\.')[last()]"/>
      <xsl:variable name="pattern" select="concat('(^|[^\p{L}\d])', $symbol, '([^\d]|$)')"/>
      <xsl:variable name="values" select="$eo:run//@* | $eo:run//text()[not(parent::symbol[@attr = $binding][parent::applied or parent::formed][normalize-space(.) = $symbol])]"/>
      <xsl:if test="exists($values[matches(., $pattern)])">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' observes the opaque input ', $path))"/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>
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
  <!-- Stop the rendering, saying why the entry is a taint. -->
  <xsl:function name="eo:taint">
    <xsl:param name="why" as="xs:string"/>
    <xsl:sequence select="error(QName('https://www.eolang.org', 'eo:taint'), $why)"/>
  </xsl:function>
  <!-- The Java package of the atom. -->
  <xsl:function name="eo:package" as="xs:string">
    <xsl:variable name="package" select="string-join(doc($source)/object/metas/meta[head = 'package']/tail/text(), '')"/>
    <xsl:sequence select="if ($package = '') then 'org.eolang' else concat('org.eolang.', eo:package-name($package))"/>
  </xsl:function>
  <!--
  The names used in the atom's EO annotation. Under an anonymous argument,
  this uses the top object and the formations below the argument, so the atom
  of "Φ.true.φ.α0" is described as "true.φ".
  -->
  <xsl:function name="eo:names" as="xs:string*">
    <xsl:if test="empty($eo:entry-formation)">
      <xsl:sequence select="eo:taint(concat('The formation ', $locator, ' is not inside ', $top))"/>
    </xsl:if>
    <xsl:variable name="argument" select="$eo:entry-formation/ancestor-or-self::o[not(@name)][1]"/>
    <xsl:variable name="named" select="$eo:entry-formation/ancestor-or-self::o[empty($argument) or ancestor::o[. is $argument]]"/>
    <xsl:sequence select="(tokenize($top, '\.')[last()][exists($argument)], $named/@name ! eo:spelled(string(.)), 'φ')"/>
  </xsl:function>
  <!-- The simple name of the class of the atom. -->
  <xsl:function name="eo:class" as="xs:string">
    <xsl:sequence select="if ($eo:entry-formation/ancestor-or-self::o[not(@name)]) then eo:lowered-atom($locator) else string-join(eo:names() ! eo:class-name(.), '$')"/>
  </xsl:function>
  <!-- The file of the atom, under the directory of generated sources. -->
  <xsl:function name="eo:file" as="xs:string">
    <xsl:sequence select="concat(replace(eo:package(), '\.', '/'), '/', eo:class(), '.java')"/>
  </xsl:function>
  <!--
  The decisions above an element of the protocol, from the outermost fork
  in: the condition of every fork whose side the element stands inside,
  with "+" when that side is the left one and "-" when it is the right one.
  -->
  <xsl:function name="eo:where" as="xs:string*">
    <xsl:param name="element" as="element()"/>
    <xsl:sequence select="$element/ancestor-or-self::*[self::left or self::right] ! concat(../@on, $eo:signs(local-name()))"/>
  </xsl:function>
  <!--
  Whether an element of the protocol stands on the flow of a leaf, which
  is so when every side it stands inside is above the leaf as well.
  -->
  <xsl:function name="eo:on" as="xs:boolean">
    <xsl:param name="element" as="element()"/>
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="empty($element/ancestor::*[self::left or self::right] except $leaf/ancestor-or-self::*)"/>
  </xsl:function>
  <!-- A place in the tree of ifs, which is a list of decisions, as one string. -->
  <xsl:function name="eo:place" as="xs:string">
    <xsl:param name="decisions" as="xs:string*"/>
    <xsl:sequence select="string-join($decisions, ' ')"/>
  </xsl:function>
  <!-- The words that name a place in a taint. -->
  <xsl:function name="eo:at" as="xs:string">
    <xsl:param name="place" as="xs:string"/>
    <xsl:sequence select="if ($place = '') then 'before any decision' else concat('after ', $place)"/>
  </xsl:function>
  <!-- The words that name the flow of a leaf in a taint. -->
  <xsl:function name="eo:flow" as="xs:string">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="decisions" select="eo:where($leaf)"/>
    <xsl:sequence select="if (exists($decisions)) then concat('the flow that takes ', string-join($decisions, ' ')) else 'the only flow'"/>
  </xsl:function>
  <!--
  Stop the rendering of an entry whose protocol is no tree of ifs: one that
  ran out of time, reached the limit of rewriting cycles, of nodes, or of
  memory, holds no run, defines a symbol twice, joins two sides by assuming
  that a symbol phino minted off an object nobody knows is the other side,
  which only a loop phino cut gives ground for, forks on two conditions at
  one place, forks afresh on a condition the flow decided before, forks on
  a side phino never ran, as it does when "max-paths" cuts the run, or
  takes a side of a condition no fork above decided, or the other side of
  one a fork above did. A recalled dispatch on a bound application may
  also conflate independent sites with the same path. The reachable
  bindings of the source distinguish them from reads of one binding.
  -->
  <xsl:function name="eo:checked">
    <xsl:variable name="timeout" select="($eo:doc//timeout)[1]"/>
    <xsl:if test="exists($timeout)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' ran out of ', $timeout/@limit, ' seconds at ', $timeout/@at))"/>
    </xsl:if>
    <xsl:variable name="exceeded" select="($eo:doc//exceeded)[1]"/>
    <xsl:if test="exists($exceeded)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' reached the limit of ', $exceeded/@limit, ' rewriting cycles at ', $exceeded/@at))"/>
    </xsl:if>
    <xsl:variable name="oversized" select="($eo:doc//oversized)[1]"/>
    <xsl:if test="exists($oversized)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' grew over the limit of ', $oversized/@limit, ' nodes at ', $oversized/@at))"/>
    </xsl:if>
    <xsl:variable name="blown" select="($eo:doc//blown)[1]"/>
    <xsl:if test="exists($blown)">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' grew over the limit of ', $blown/@limit, ' of memory at ', $blown/@at))"/>
    </xsl:if>
    <xsl:if test="empty($eo:run)">
      <xsl:sequence select="eo:taint(concat('The protocol of the entry ', $number, ' holds no run, while phino writes the dataization of every run'))"/>
    </xsl:if>
    <xsl:variable name="recalls" select="$eo:doc//recalled[contains(@of, '.')]/@of ! tokenize(., '\.')[last()]"/>
    <xsl:if test="exists($recalls)">
      <xsl:variable name="body" select="$eo:entry-formation/o[@name = 'φ']"/>
      <xsl:variable name="applications" select="$eo:entry-formation/o[@base][o[@as]]/@name"/>
      <xsl:for-each-group select="eo:bindings($body, $body)/descendant-or-self::o[ancestor::o[not(@base)][1] is $eo:entry-formation][matches(@base, '^ξ\.[^.]+\..+$')][tokenize(@base, '\.')[2] = $applications]" group-by="for $length in 3 to (count(tokenize(@base, '\.')) - (if (o[@as]) then 1 else 0)) return string-join(subsequence(tokenize(@base, '\.'), 1, $length), '.')">
        <xsl:if test="count(current-group()) &gt; 1 and tokenize(current-grouping-key(), '\.')[last()] = $recalls">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' has independent dispatches of ', current-grouping-key(), ' which phino may have recalled as one'))"/>
        </xsl:if>
      </xsl:for-each-group>
    </xsl:if>
    <xsl:for-each-group select="$eo:doc//(minted | joined | symbolized | deferred | looped | fed | opaque)/@symbol" group-by=".">
      <xsl:if test="count(current-group()) &gt; 1">
        <xsl:sequence select="eo:taint(concat('The symbol ', current-grouping-key(), ' of the entry ', $number, ' is defined ', count(current-group()), ' times, while phino mints every symbol once'))"/>
      </xsl:if>
    </xsl:for-each-group>
    <xsl:for-each select="$eo:doc//assumed[@symbol = $eo:doc//(opaque | fed)/@symbol or exists(eo:callable-firing(string(@symbol)))]">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' assumed ', @symbol, ' is ', @as, ', while phino minted ', @symbol, ' off an object nobody knows'))"/>
    </xsl:for-each>
    <xsl:for-each-group select="$eo:doc//forked[@on]" group-by="eo:place(eo:where(.))">
      <xsl:if test="count(current-group()) &gt; 1">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', string-join(current-group()/@on, ' and on '), ' ', eo:at(current-grouping-key()), ', while every run forks on one condition there'))"/>
      </xsl:if>
    </xsl:for-each-group>
    <xsl:for-each select="$eo:doc//forked[@on]">
      <xsl:variable name="place" select="eo:place(eo:where(.))"/>
      <xsl:if test="@on = ancestor::*[self::left or self::right]/../@on">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', @on, ' ', eo:at($place), ' afresh, while a fork above decided it'))"/>
      </xsl:if>
      <xsl:if test="empty(left) or empty(right)">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' forks on ', @on, ' ', eo:at($place), ', while phino never ran its ', if (empty(left)) then 'left' else 'right', ' side, as it does when the flows are cut'))"/>
      </xsl:if>
    </xsl:for-each>
    <xsl:for-each select="$eo:doc//forked[@side]">
      <xsl:variable name="condition" select="normalize-space(.)"/>
      <xsl:variable name="place" select="eo:place(eo:where(.))"/>
      <xsl:variable name="decision" select="eo:where(.)[substring(., 1, string-length(.) - 1) = $condition]"/>
      <xsl:choose>
        <xsl:when test="not(map:contains($eo:signs, @side))">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while a fork has a left and a right side'))"/>
        </xsl:when>
        <xsl:when test="empty($decision)">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while no fork above decided ', $condition, ', as when phino cuts the flows it runs'))"/>
        </xsl:when>
        <xsl:when test="$decision != concat($condition, $eo:signs(@side))">
          <xsl:sequence select="eo:taint(concat('The entry ', $number, ' takes the ', @side, ' side of ', $condition, ' ', eo:at($place), ', while a fork above took the other side of it'))"/>
        </xsl:when>
      </xsl:choose>
    </xsl:for-each>
  </xsl:function>
  <!-- Follow the local bindings the body reads, visiting each binding once. -->
  <xsl:function name="eo:bindings" as="element(o)*">
    <xsl:param name="seen" as="element(o)*"/>
    <xsl:param name="fresh" as="element(o)*"/>
    <xsl:variable name="names" select="$fresh/descendant-or-self::o[ancestor::o[not(@base)][1] is $eo:entry-formation][starts-with(@base, 'ξ.')]/@base ! tokenize(., '\.')[2]"/>
    <xsl:variable name="next" select="$eo:entry-formation/o[@name = $names] except $seen"/>
    <xsl:sequence select="if (empty($next)) then $seen else eo:bindings($seen | $next, $next)"/>
  </xsl:function>
  <!--
  Stop the rendering of an entry with a flow that dataized no root, saying
  what the protocol shows instead: a body that was ⊥ from the start, the
  last step phino got no answer for, the loop phino cut, or the last λ phino
  got stuck at.
  -->
  <xsl:function name="eo:rootless">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="unanswered" select="string(($eo:doc//unanswered[eo:on(., $leaf)])[last()])"/>
    <xsl:variable name="looped" select="($eo:doc//looped[eo:on(., $leaf)])[last()]"/>
    <xsl:variable name="stuck" select="($eo:doc//stuck[@λ][eo:on(., $leaf)])[last()]"/>
    <xsl:variable name="prefix" select="concat('The entry ', $number, ' came to no root on ', eo:flow($leaf), ', because ')"/>
    <xsl:choose>
      <xsl:when test="normalize-space($eo:answer) = '⊥' or exists($eo:run/boxed[1]/following-sibling::*[1][self::unanswered][@λ = '⊥'])">
        <xsl:sequence select="eo:taint(concat('The body of the entry ', $number, ' reduced to ⊥ before phino computed anything, so its root was never dataized'))"/>
      </xsl:when>
      <xsl:when test="$unanswered = '⊥'">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino came to a step that reduced to ⊥ and could not go on'))"/>
      </xsl:when>
      <xsl:when test="$unanswered != ''">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino got no answer for ', $unanswered))"/>
      </xsl:when>
      <xsl:when test="exists($looped)">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino cut a loop at ', $looped/@of, $stuck/@λ ! (' and got stuck at ' || .)))"/>
      </xsl:when>
      <xsl:when test="exists($stuck)">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino got stuck at ', $stuck/@λ))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, 'its protocol says nothing about why'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  Whether the run is still open where a leaf starts,
  as it is when a fork split the flow inside it, so that it closes inside
  the leaf. Every dataization still open inside it where the leaf starts
  closes inside the leaf as well, each with the record of what it came
  down to, and these records stand before the record of the root,
  innermost first.
  -->
  <xsl:function name="eo:split" as="xs:boolean">
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="exists($eo:run intersect $leaf/ancestor::*)"/>
  </xsl:function>
  <!-- The number of dataizations still open inside the run where a leaf starts. -->
  <xsl:function name="eo:opened" as="xs:integer">
    <xsl:param name="leaf" as="element()"/>
    <xsl:sequence select="count(eo:open($leaf) intersect $eo:run//dataize)"/>
  </xsl:function>
  <!--
  The dataizations still open where a side starts, innermost first. A side
  no side encloses starts with every dataization above it open. A side
  inside another one starts with those that opened inside the enclosing
  side after it started, and then with those open where the enclosing side
  started, less as many of them as the enclosing side closed before the
  fork, since every record of a closing closes the innermost one open.
  -->
  <xsl:function name="eo:open" as="element()*">
    <xsl:param name="side" as="element()"/>
    <xsl:variable name="enclosing" select="$side/ancestor::*[self::left or self::right][1]"/>
    <xsl:choose>
      <xsl:when test="empty($enclosing)">
        <xsl:sequence select="reverse($side/ancestor::dataize)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="(reverse($side/ancestor::dataize[. &gt;&gt; $enclosing]), subsequence(eo:open($enclosing), count($enclosing/(manufactured | dataized)[. &lt;&lt; $side]) + 1))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The firing a record belongs to: the one it stands inside, or, when it
  stands right inside a side, the one that went on after the fork: the
  firing of the fork itself when no dataization closed before the
  record, and otherwise the one the last dataization that closed before
  the record belongs to, which is the one its record stands inside, or
  belongs to the same way when that record stands right inside a side.
  -->
  <xsl:function name="eo:firing" as="element()">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="closed" select="count($record/preceding-sibling::*[self::manufactured or self::dataized])"/>
    <xsl:choose>
      <xsl:when test="$record/parent::evaluate">
        <xsl:sequence select="$record/.."/>
      </xsl:when>
      <xsl:when test="$closed = 0">
        <xsl:sequence select="$record/../../.."/>
      </xsl:when>
      <xsl:when test="$closed &gt; count(eo:open($record/..))">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' closes a dataization on ', eo:flow($record/..), ' that it never opened'))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:firing(eo:open($record/..)[$closed])"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of the copy of "throw" a flow stopped at right where it
  dataized its root, or nothing: a child of that dataization, or, when the
  dataization closes inside the leaf, the record inside the leaf that
  stands after the records of the dataizations that opened inside it.
  -->
  <xsl:function name="eo:stop" as="element()?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:choose>
      <xsl:when test="eo:split($leaf)">
        <xsl:sequence select="($leaf/unanswered[@λ = 'L_throw'][count(preceding-sibling::*[self::manufactured or self::dataized]) = eo:opened($leaf)])[1]"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="($eo:run/unanswered[@λ = 'L_throw'])[1]"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The message a flow throws, as the Java of a string, or nothing when the
  flow does not throw. The flow throws when phino stopped at the λ of
  "throw" right where it dataized the root, and then the protocol names
  the copy of "throw" it stopped at, and the record that applied "throw"
  to its message. The message is a string literal when "eo:octets" finds
  its bytes, and those bytes are text in UTF-8, and then the atom throws
  that literal. A message that is anything else is an object, which the
  atom builds and dataizes into the reason it throws, the way the
  terminator of eo-runtime dataizes its own reason. An entry whose
  protocol does not say what the message is stays a taint.
  -->
  <xsl:function name="eo:thrown" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="eo:stop($leaf)"/>
    <xsl:if test="exists($stop)">
      <xsl:sequence select="eo:raising(normalize-space($stop), concat('The entry ', $number, ' throws on ', eo:flow($leaf), ', but '))"/>
    </xsl:if>
  </xsl:function>
  <!--
  The message a copy of "throw" carries, as the Java of a string, where the
  copy is named by the meta of the record that applied "throw" to it. The
  prefix opens the reason of the taint, when there is one.
  -->
  <xsl:function name="eo:raising" as="xs:string">
    <xsl:param name="copy" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="message" select="normalize-space(($eo:doc//(applied | formed)[@meta = $copy]/*[@attr = 'x'])[1])"/>
    <xsl:variable name="bytes" select="eo:octets($message)"/>
    <xsl:choose>
      <xsl:when test="$message = ''">
        <xsl:sequence select="eo:taint(concat($prefix, 'phino stopped at L_throw for ', $copy, ', while no record of its protocol gives the message'))"/>
      </xsl:when>
      <xsl:when test="exists($bytes) and not(eo:text($bytes) = -1)">
        <xsl:sequence select="concat('&quot;', eo:message($bytes), '&quot;')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('new Dataized(', eo:computed($message, $prefix || 'its message'), ').asString()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of one side of a joined symbol, as the statement of its branch:
  the return of the symbol of that side, or a throw, when phino took that
  side for the terminator. A terminator that raised a copy of "throw"
  throws the message of that copy. One that raised none came to a bare ⊥,
  which has no message, so it throws a failure that names where the atom
  came to it, and every failure of the runtime, such as an unset void,
  extends that failure. A terminator whose side holds a loop phino cut is
  no ⊥ of the object at all, since phino reduces the part it cut to ⊥ only
  to mark where it stopped looking, while the object goes on through the
  loop, so its entry is a taint. A side of a joined symbol the atom
  returns, as "eo:returning" finds it, that is data and not an object is
  wrapped into the carrier the tables of "eo:infer" give the body, the way
  a data root is, since bytes alone do not say what they are.
  -->
  <xsl:function name="eo:side" as="xs:string">
    <xsl:param name="joined" as="element()"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:param name="type" as="xs:string"/>
    <xsl:variable name="symbol" select="eo:branch($joined, $side)"/>
    <xsl:variable name="looped" select="($joined/../morph[@at = concat('ξ.', $side, $eo:cactoos)]//looped)[1]"/>
    <xsl:choose>
      <xsl:when test="not($symbol = $joined/@terminator) and $joined/@symbol = eo:returning() and eo:type($symbol) != 'Phi'">
        <xsl:sequence select="concat('return new Data.ToPhi(', eo:value($symbol, eo:carrier($symbol)), ');')"/>
      </xsl:when>
      <xsl:when test="not($symbol = $joined/@terminator)">
        <xsl:sequence select="concat('return ', eo:value($symbol, $type), ';')"/>
      </xsl:when>
      <xsl:when test="exists($looped)">
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' came to ⊥ on the ', $side, ' side of ', $joined/@symbol, ', because phino cut a loop at ', $looped/@of, ' there'))"/>
      </xsl:when>
      <xsl:when test="empty($joined/@raised)">
        <xsl:sequence select="concat('throw new ExFailure(&quot;', eo:literal('The object ' || $locator || ' came to ⊥ on the ' || $side || ' side of ' || $joined/@symbol), '&quot;);')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('throw new ExFailure(&quot;%s&quot;, ', eo:raising(string($joined/@raised), 'The symbol ' || $joined/@symbol || ' of the entry ' || $number || ' throws on its ' || $side || ' side, but '), ');')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The joined symbols the atom returns as objects: every root of a flow
  that is a joined symbol with an object on one of its sides, and every
  such joined symbol on a side of one of them, as "eo:joins" finds them.
  When the protocol names an object around the root, the atom returns the
  root inside it, so none of them is returned as it is.
  -->
  <xsl:function name="eo:returning" as="xs:string*" cache="yes">
    <xsl:sequence select="if (exists($eo:around)) then () else eo:joins((), distinct-values(map:keys($eo:leaves) ! eo:root($eo:leaves(.))))"/>
  </xsl:function>
  <!--
  The joined symbols with an object on one of their sides, among the ones
  found and the fresh ones, and among the sides of every one of them,
  again and again, until no new one comes.
  -->
  <xsl:function name="eo:joins" as="xs:string*">
    <xsl:param name="found" as="xs:string*"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:variable name="joins" select="$fresh[not(. = $found)][exists(key('eo:joined', ., $eo:doc))][eo:type(.) = 'Phi']"/>
    <xsl:sequence select="if (empty($joins)) then $found else eo:joins(($found, $joins), distinct-values($joins ! key('eo:joined', ., $eo:doc)[1] ! (@left, @right)[not(. = ../@terminator)] ! string(.)))"/>
  </xsl:function>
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
  <!--
  The Java that builds the object a record of the protocol names, so that
  the atom can dataize it: the object the record copies, applied to every
  argument the record binds, which is the call of the method of the
  record, as "eo:records" explains. The record copies an object of the world,
  outside the entry, or a dispatch on another record, and every argument
  is bytes, another record, a dispatch on one, or a symbol. A symbol is
  read the way a copy reads it, so a void arrives as the object it is and
  anything else as the value of its method. Bytes under "Φ.bytes" are
  written as "Data.ToPhi", which is "Φ.bytes" applied to them already, so
  the hop through it is left out. A "ρ" the record binds is left out
  too, since its object has one already, as "eo:binds" explains. A record
  that spells out the very carrier the planting put in a void, around the
  symbol of that void, is the void itself, as "eo:planted" explains. A record
  that spells out the formation of the entry is the "ρ" of the atom,
  since the atom is the "φ" of that formation. A record that names the fork of an atom is the side of
  that fork its condition takes, as "eo:forked" builds it. A record the
  atom computes as a double, as "eo:folded" explains, is a number of that
  double, built only when a reader first asks it for anything. A record
  of a constant number, as "eo:datum" finds it, is the number of its
  double, as "Data.ToPhi" builds it, with no copy of "number" around a
  copy of "bytes", unless the double is not finite: "Data.ToPhi" hands
  back "nan", "pinf" or "ninf" for such a double, which are other
  objects, so the record is built as any other one. A record that spells
  out a copy of a formation of the world, as "eo:prototype" finds it,
  is that formation with its voids bound, as "eo:application" builds
  it. Anything else names an object this stage cannot build,
  since it never parses a phi-expression, so its entry is a taint, whose
  reason opens with the subject, the object that is being built.
  -->
  <xsl:function name="eo:computed" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="sides" select="eo:sides($meta)"/>
    <xsl:variable name="datum" select="eo:datum($meta)"/>
    <xsl:choose>
      <xsl:when test="exists($sides)">
        <xsl:sequence select="eo:forked($sides, $prefix)"/>
      </xsl:when>
      <xsl:when test="eo:path($meta) != ''">
        <xsl:sequence select="eo:dispatched(eo:path($meta), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($record) and eo:entry(string($record/@meta))">
        <xsl:sequence select="'this.take(&quot;ρ&quot;)'"/>
      </xsl:when>
      <xsl:when test="exists(eo:callable-input($record))">
        <xsl:sequence select="eo:callable-application($record, $prefix)"/>
      </xsl:when>
      <xsl:when test="empty($record)">
        <xsl:sequence select="eo:taint(concat($prefix, ' is built of ', $meta, ', which no record of the protocol spells out, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of) and empty(eo:prototype($record))">
        <xsl:sequence select="eo:taint(concat($prefix, ' is built of the formation ', $meta, ', which no object of the world declares, so the atom cannot build it'))"/>
      </xsl:when>
      <xsl:when test="empty($record/@of)">
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:when>
      <xsl:when test="exists($datum) and not(eo:octet(substring($datum, 1, 2)) mod 128 = 127 and eo:octet(substring($datum, 4, 2)) ge 240)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($datum, 'double'), ')')"/>
      </xsl:when>
      <xsl:when test="exists(eo:planted($record))">
        <xsl:sequence select="eo:object(eo:planted($record))"/>
      </xsl:when>
      <xsl:when test="$record/@of = 'Φ.bytes' and count($binds) = 1 and $binds[self::datum and @attr = 'φ']">
        <xsl:sequence select="eo:literal-of(normalize-space($binds), 'Phi')"/>
      </xsl:when>
      <xsl:when test="empty($binds)">
        <xsl:sequence select="eo:dispatched(string($record/@of), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists(eo:folding($meta)) and eo:proven-double($meta)">
        <xsl:sequence select="concat('new PhLazy(() -&gt; new Data.ToPhi(this.', eo:slot(string($record/@meta)), '()))')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The void a record spells out as the very carrier the planting put in
  it, or nothing: "Φ.bytes" around the symbol of a void of bytes, or
  "Φ.number" or "Φ.string" around "Φ.bytes" around the symbol of a void
  of that carrier, with no other attribute bound at any level. The
  planting says the void holds exactly this object, so the atom takes the
  void as it is, and builds no fresh copy of its bytes, which would lose
  every attribute the void has computed and kept already, such as a
  helper the void reaches through its own "ρ".
  -->
  <xsl:function name="eo:planted" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:variable name="inner" select="if ($record/@of = ('Φ.number', 'Φ.string') and count($record/*) = 1 and $record/meta[@attr = 'φ']) then eo:record(normalize-space($record/meta)) else $record"/>
    <xsl:variable name="void" select="if ($inner/@of = 'Φ.bytes' and count($inner/*) = 1 and $inner/symbol[@attr = 'φ']) then normalize-space($inner/symbol) else ''"/>
    <xsl:variable name="carrier" select="if ($record/@of = 'Φ.bytes') then 'bytes' else substring-after($record/@of, 'Φ.')"/>
    <xsl:sequence select="$void[map:contains($eo:voids, .)][$eo:voids(.)[2] = $carrier]"/>
  </xsl:function>
  <!--
  The Java that applies the object a record copies to every argument the
  record binds, which the method of the record runs once. A record that
  spells out a copy of a formation of the world, as "eo:prototype" finds
  it, applies that formation to the voids it binds alone, since every
  other attribute it spells out is what the formation computes of them.
  -->
  <xsl:function name="eo:application" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
    <xsl:variable name="object" select="if (exists($record/@of)) then eo:dispatched(string($record/@of), $prefix) else eo:declared($record, $prefix)"/>
    <xsl:variable name="args" select="eo:binds($record)[exists($record/@of) or starts-with(@attr, 'v🌵')] ! concat('&quot;', eo:literal(eo:unveiled(@attr)), '&quot;, ', eo:bound(., $prefix))"/>
    <xsl:sequence select="if (empty($args)) then $object else if (count($args) = 1) then 'new PhApplication(' || $object || ', ' || $args || ')' else 'new PhApplication(' || string-join(($object, $args ! ('new Bind(' || . || ')')), ', ') || ')'"/>
  </xsl:function>
  <!-- The input named by a callable planted for this entry. -->
  <xsl:function name="eo:callable-input" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:sequence select="$record/@λ[. = $eo:callables] ! string(.)"/>
  </xsl:function>
  <!-- The application reads the actual void and keeps the original arguments lazy. -->
  <xsl:function name="eo:callable-application" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="input" select="eo:callable-input($record)"/>
    <xsl:variable name="bindings" select="subsequence($eo:inputs($input), 3)"/>
    <xsl:variable name="args" select="eo:binds($record)"/>
    <xsl:if test="empty($bindings) or not(deep-equal(sort($args/@attr ! string(.)), sort($bindings ! substring-before(., ':')))) or exists($args[self::void])">
      <xsl:sequence select="eo:taint($prefix || ' has no complete application of the void')"/>
    </xsl:if>
    <xsl:if test="exists(eo:origins($args)[not(eo:constant(.))] ! eo:params(.))">
      <xsl:sequence select="eo:taint($prefix || ' has an argument that depends on a captured record')"/>
    </xsl:if>
    <xsl:variable name="applied" as="xs:string*">
      <xsl:for-each select="$bindings">
        <xsl:variable name="name" select="substring-before(., ':')"/>
        <xsl:variable name="position" select="substring-after(., ':')"/>
        <xsl:variable name="slot" select="if ($position = '') then '&quot;' || eo:literal(eo:unveiled($name)) || '&quot;' else $position"/>
        <xsl:sequence select="'new Bind(' || $slot || ', new PhLazy(() -&gt; ' || eo:bound($args[@attr = $name], $prefix) || '))'"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:sequence select="'new PhApplication(' || string-join((eo:object($input), $applied), ', ') || ')'"/>
  </xsl:function>
  <!--
  The formation of the world a record copies, when the record spells the
  copy out as a formation of its own, with no object and no λ, or
  nothing. phino writes every formation nested in such a copy as a path
  to the one the world declares, which ends in the name the record binds
  it to, so the rest of that path is the formation the record copies,
  when every such path agrees on it.
  -->
  <xsl:function name="eo:prototype" as="xs:string?">
    <xsl:param name="record" as="element()?"/>
    <xsl:variable name="found" select="distinct-values($record[self::formed][empty(@of | @λ)]/ref[starts-with(normalize-space(.), 'Φ.')][ends-with(normalize-space(.), concat('.', @attr))] ! substring(normalize-space(.), 1, string-length(normalize-space(.)) - string-length(@attr) - 1))"/>
    <xsl:sequence select="$found[count($found) = 1]"/>
  </xsl:function>
  <!--
  The Java of the formation of the world a record copies, as
  "eo:prototype" finds it: the object "eo:dispatched" builds of its path,
  when the formation is inside the formation of the entry or right under
  the root of the universe, or the formation taken off the "ρ" the
  record binds otherwise, since a copy of it taken off the root would
  have no "ρ" at all. A fresh copy of the formation of the entry itself
  is taken off that "ρ" too, since the atom is the "φ" of that formation
  and reaches only the copy it lives in.
  -->
  <xsl:function name="eo:declared" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="path" select="eo:prototype($record)"/>
    <xsl:variable name="parent" select="$record/*[@attr = 'ρ'][1]"/>
    <xsl:choose>
      <xsl:when test="(eo:inside(eo:unstubbed($path)) or count(tokenize($path, '\.')) = 2) and not(eo:unstubbed($path) = $locator and exists($parent))">
        <xsl:sequence select="eo:dispatched($path, $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($parent)">
        <xsl:sequence select="concat(eo:bound($parent, $prefix), '.', eo:take(eo:spelled(tokenize($path, '\.')[last()])))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, ' copies the formation ', $path, ' with no ρ, so the atom cannot build it'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- Whether a path names the formation of the entry or an object inside it. -->
  <xsl:function name="eo:inside" as="xs:boolean">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="$path = $locator or starts-with($path, concat($locator, '.'))"/>
  </xsl:function>
  <!--
  The Java of an object inside the formation of the entry, as a chain of
  takes off the "ρ" of the atom, since the atom is the "φ" of that
  formation. The formation itself, and anything inside its "φ", which
  the patching drops, the atom cannot reach.
  -->
  <xsl:function name="eo:inner" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="names" select="tokenize(substring-after($path, concat($locator, '.')), '\.')"/>
    <xsl:if test="empty($names) or $names[1] = ('φ', 'body🌵')">
      <xsl:sequence select="eo:taint(concat($prefix, ' reaches ', $path, ', which is inside ', $locator))"/>
    </xsl:if>
    <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', $names ! eo:take(.)), '.')"/>
  </xsl:function>
  <!-- The name of the method and the field of the object a record applies, which is its meta, with no dot in it, since Java forbids one. -->
  <xsl:function name="eo:slot" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="translate($meta, '·', '_')"/>
  </xsl:function>
  <!--
  The methods of every record the Java calls, and of every record those
  methods call in turn, each starting with an empty line, in the order the
  calls are first met. A record is built by a method of its own, and not
  in the place of every reader, since a record many readers share would
  otherwise be built, and computed by the program, once for each of them.
  -->
  <xsl:function name="eo:records" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="done" as="xs:string*"/>
    <xsl:sequence select="string-join(eo:pieces($java, $done) ! .?*, '')"/>
  </xsl:function>
  <!--
  The methods "eo:records" writes, one by one, each by the name of the
  record it builds, in the same order.
  -->
  <xsl:function name="eo:pieces" as="map(xs:string, xs:string)*">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="done" as="xs:string*"/>
    <xsl:variable name="fresh" select="distinct-values(analyze-string($java, 'this\.([𝑛𝑒][0-9_]*)\(\)')//*:group[@nr = 1] ! string(.))[not(. = $done)]"/>
    <xsl:variable name="pieces" select="$fresh ! map {.: eo:built(.)}"/>
    <xsl:sequence select="if (empty($fresh)) then () else ($pieces, eo:pieces(string-join($pieces ! .?*, ''), ($done, $fresh)))"/>
  </xsl:function>
  <!--
  The method that builds the object a record applies once, or the double
  the atom computes in its place, as "eo:folded" explains, and keeps it,
  as "eo:cached" writes it.
  -->
  <xsl:function name="eo:built" as="xs:string">
    <xsl:param name="slot" as="xs:string"/>
    <xsl:variable name="meta" select="translate($slot, '_', '·')"/>
    <xsl:variable name="folded" select="if (eo:proven-double($meta)) then eo:folded($meta, false()) else ()"/>
    <xsl:sequence select="eo:cached(if (exists($folded)) then 'double' else 'Phi', $slot, ($folded, eo:application($meta))[1])"/>
  </xsl:function>
  <!--
  The method that computes a value of a type once, the first time a
  reader calls it, and keeps it in a field of the same name, starting
  with an empty line. A double is kept in a field of the class "Double",
  which holds nothing until the method first runs.
  -->
  <xsl:function name="eo:cached" as="xs:string">
    <xsl:param name="type" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:sequence select="concat('&#10;    private ', (map {'double': 'Double', 'boolean': 'Boolean'}($type), $type)[1], ' ', $name, ';&#10;&#10;', '    private ', $type, ' ', $name, '() {&#10;', '        if (this.', $name, ' != null) {&#10;', '            return this.', $name, ';&#10;', '        }&#10;', '        return this.', $name, ' = ', $java, ';&#10;', '    }&#10;')"/>
  </xsl:function>
  <!--
  The Java of the double a record of an atom of "number" computes, as the
  operation of its λ over two doubles, with no copy of the atom built, or
  nothing when the record is no such copy, as "eo:folding" tells. The atom
  reads the object the record takes the atom off as its "ρ", and the one
  the record binds as its "b", each as a double, as "eo:figure" reads it.
  A reader that reads the record as a number calls its method, and any
  other reader gets a number of that double, built only when the reader
  first asks it for anything, as "eo:computed" writes it, since EO
  computes the copy only then. The number has no "ρ" and no "b" of the
  copy, so the atom folds the copy only where the trace proves it takes
  the copy as a number, as "eo:proven-double" tells, and keeps the
  application the copy binds wherever it proves nothing.
  -->
  <xsl:function name="eo:folded" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="op" select="eo:folding($meta)"/>
    <xsl:if test="exists($op)">
      <xsl:variable name="record" select="eo:record($meta)"/>
      <xsl:variable name="prefix" select="concat('The object ', $meta, ' of the entry ', $number)"/>
      <xsl:variable name="operands" select="(eo:figure(substring-before($record/@of, '.'), $prefix, $inline), eo:binds($record) ! (if (self::meta) then eo:figure(normalize-space(.), $prefix, $inline) else concat('new Dataized(', eo:bound(., $prefix), ').asNumber()')))"/>
      <xsl:sequence select="replace(replace(string($op), '⟨1⟩', $operands[1], 'q'), '⟨2⟩', $operands[2], 'q')"/>
    </xsl:if>
  </xsl:function>
  <!--
  Whether the trace proves the atom takes the copy as a number: phino put
  the body of the copy, or of a copy that only shares it, in a box, and
  dataized or evaluated it there; where it proves nothing, the application
  stays, as "eo:folded" explains.
  -->
  <xsl:function name="eo:proven-double" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="names" as="xs:string*" select="distinct-values(($meta, $eo:run/shared[normalize-space(.) = $meta]/@meta ! string(.)))"/>
    <xsl:variable name="boxed" select="$eo:run/boxed[normalize-space(.) = $names ! concat(., '.φ')]"/>
    <xsl:sequence select="exists($boxed[ancestor::dataize]) or exists($eo:run/evaluate[@at = $boxed/@meta])"/>
  </xsl:function>
  <!--
  The operation the atom computes a record with, as "eo:folded" explains,
  or nothing: the meta names a record, not a path or a fork, the record
  takes an attribute off a meta that "eo:numeric" tells is a number, and
  binds its "b" and nothing else, while the λ of that attribute of
  "number", named the way the planting names the λ of a stub, has an
  operation over two doubles that computes a double. Every such atom
  computes it off its "ρ" and its "b".
  -->
  <xsl:function name="eo:folding" as="element()?" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:variable name="of" select="string($record/@of)"/>
    <xsl:variable name="op" select="$eo:operations[@λ = concat('L_number_', replace(substring-after($of, '.'), '-', '_'))][@type = 'double'][@args = 'double double']"/>
    <xsl:sequence select="$op[eo:path($meta) = ''][empty(eo:sides($meta))][matches($of, '^[^.Φ]+\.[^.]+$')][count($binds) = 1][$binds[@attr = 'v🌵b'][self::meta or self::ref or self::symbol]][eo:numeric(substring-before($of, '.'))]"/>
  </xsl:function>
  <!--
  Whether the object a meta names is a number for sure: a copy of
  "number" that binds its "φ" and nothing else, a copy of such a number
  that binds nothing but its "ρ", a number the atom computes, as
  "eo:folded" explains, or a copy of an attribute of such a number that
  "eo:decorates" vouches for. EO has no types, so anything else may be
  any object, and an attribute taken off it may be the attribute of any
  other object.
  -->
  <xsl:function name="eo:numeric" as="xs:boolean" cache="yes">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="eo:binds($record)"/>
    <xsl:sequence select="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and ($record/@of = 'Φ.number' and count($binds) = 1 and $binds/@attr = 'φ' or empty($binds) and matches(string($record/@of), '^[^.Φ]+$') and eo:numeric(string($record/@of)) or exists(eo:folding($meta)) or matches(string($record/@of), '^[^.Φ]+\.[^.]+$') and eo:numeric(substring-before($record/@of, '.')) and eo:decorates($record))"/>
  </xsl:function>
  <!--
  Whether a record that takes an attribute off a number and binds it
  stays a number, as the tables of "eo:infer" say: the attribute of
  "number" it copies is an atom that returns a number, or a formation
  whose body the tables say is a number and nothing else, with no copy
  whose body they cannot tell, the record binds nothing but its voids,
  and it has no attribute of its own that "number" has too, other than
  "ρ" and "φ". An attribute of "number" taken off the copy is then the
  one of the number its body comes to.
  -->
  <xsl:function name="eo:decorates" as="xs:boolean">
    <xsl:param name="record" as="element()"/>
    <xsl:variable name="type" select="key('eo:type', concat('Φ.number.', substring-after($record/@of, '.')), $eo:facts)[1]"/>
    <xsl:variable name="is" select="if ($type/@returns) then eo:head(string($type/@returns)) else eo:returns(string($type/@id))"/>
    <xsl:sequence select="exists($type) and count($is) = 1 and $is = 'Φ.number' and (exists($type/@returns) or empty(key('eo:row', concat($type/@id, '.φ'), $eo:answers)/(* | set/*)/self::unknown)) and (every $bind in eo:binds($record) satisfies exists($type/attr[@name = $bind/@attr][@void = 'true'])) and empty($type/attr[not(@name = ('ρ', 'φ'))][@name = key('eo:type', 'Φ.number', $eo:facts)[1]/attr/@name])"/>
  </xsl:function>
  <!--
  The Java of the double a meta comes to, as the atom of a number reads
  its operand: the literal of the bytes of a constant number, as
  "eo:datum" finds them, the method of a record the atom
  computes as a double, as "eo:folded" explains, the double of the object
  a copy that binds nothing but its "ρ" copies, since such a copy is that
  object, as "eo:binds" explains, or else the object of the meta,
  dataized and read as a double.
  -->
  <xsl:function name="eo:figure" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:param name="inline" as="xs:boolean"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="datum" select="eo:datum($meta)"/>
    <xsl:choose>
      <xsl:when test="exists($datum)">
        <xsl:sequence select="eo:literal-of($datum, 'double')"/>
      </xsl:when>
      <xsl:when test="$inline and exists(eo:folding($meta)) and not(eo:proven-double(string($record/@meta)))">
        <xsl:sequence select="concat('(', eo:folded($meta, true()), ')')"/>
      </xsl:when>
      <xsl:when test="exists(eo:folding($meta))">
        <xsl:sequence select="concat('this.', eo:slot(string($record/@meta)), '()')"/>
      </xsl:when>
      <xsl:when test="exists($record) and eo:path($meta) = '' and empty(eo:sides($meta)) and not(eo:entry(string($record/@meta))) and empty(eo:binds($record)) and matches(string($record/@of), '^[^.Φ]+$')">
        <xsl:sequence select="eo:figure(string($record/@of), $prefix, $inline)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('new Dataized(', eo:computed($meta, $prefix), ').asNumber()')"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The eight bytes of a constant number a meta names, as phino writes
  bytes, or nothing: the record of the meta copies "number" and binds
  its "φ" alone, to a record that copies "bytes" and binds its "φ"
  alone, to a constant of eight bytes.
  -->
  <xsl:function name="eo:datum" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="inner" select="eo:binds($record[@of = 'Φ.number'])[self::meta][@attr = 'φ'][count(eo:binds($record)) = 1] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="normalize-space($inner[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/datum[@attr = 'φ'])[matches(., '^([0-9A-Fa-f]{2}-){7}[0-9A-Fa-f]{2}$')]"/>
  </xsl:function>
  <!-- The symbol inside a plain number constructed from a plain bytes object. -->
  <xsl:function name="eo:number-payload" as="xs:string?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:record($meta)[@of = 'Φ.number'][count(eo:binds(.)) = 1]"/>
    <xsl:variable name="bytes" select="$record/meta[@attr = 'φ'] ! eo:record(normalize-space(.))"/>
    <xsl:sequence select="$bytes[@of = 'Φ.bytes'][count(eo:binds(.)) = 1]/symbol[@attr = 'φ'] ! normalize-space(.)"/>
  </xsl:function>
  <!--
  The arguments a record of the protocol binds, without the "ρ" it binds,
  which the atom leaves out. The object a record copies is taken off
  another object, and the take gives it a "ρ" already, which the runtime
  never lets a copy rebind, so a "ρ" bound to it again changes nothing.
  The "site🌵" the siting gives to every "if" is left out too, since it
  only tells phino where the "if" stands, and the program that runs has
  no such attribute.
  -->
  <xsl:function name="eo:binds" as="element()*">
    <xsl:param name="record" as="element()?"/>
    <xsl:sequence select="$record/*[not(@attr = ('ρ', 'site🌵'))]"/>
  </xsl:function>
  <!-- A record is the entry when it spells out the formation with the λ of the entry. -->
  <xsl:function name="eo:entry" as="xs:boolean">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="formed" select="($eo:doc//formed[@meta = $meta])[1]"/>
    <xsl:sequence select="exists($formed/@λ) and $eo:stubs(string($formed/@λ))[1] = $locator"/>
  </xsl:function>
  <!-- The Java of one argument a record binds. -->
  <xsl:function name="eo:bound" as="xs:string">
    <xsl:param name="bind" as="element()"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$bind[self::datum]">
        <xsl:sequence select="eo:literal-of(normalize-space($bind), 'Phi')"/>
      </xsl:when>
      <xsl:when test="$bind[self::meta]">
        <xsl:sequence select="eo:computed(normalize-space($bind), $prefix)"/>
      </xsl:when>
      <xsl:when test="$bind[self::ref]">
        <xsl:sequence select="eo:dispatched(normalize-space($bind), $prefix)"/>
      </xsl:when>
      <xsl:when test="$bind[self::symbol]">
        <xsl:sequence select="eo:passed(normalize-space($bind))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat($prefix, ' binds ', $bind/@attr, ' to a ', name($bind), ', which the atom cannot build'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of a path the protocol writes: an object of the world, outside
  the entry, or a record, with the attributes taken off it one by one.
  A path that names the fork of an atom, through the attributes records
  bind, is that fork, and the attributes after it are taken off the side
  the fork takes. A path that takes "left🌵" or "right🌵" off such a fork,
  or off an if, names that side alone, whatever its condition takes, so
  it is the argument the copy binds to that side, as "eo:member" finds
  it, or the side "eo:branched" builds of the fork. A symbol is the
  object a copy reads it as, as "eo:argument" builds it.
  -->
  <xsl:function name="eo:dispatched" as="xs:string">
    <xsl:param name="raw" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="path" select="eo:unstubbed($raw)"/>
    <xsl:variable name="head" select="tokenize($path, '\.')[1]"/>
    <xsl:variable name="sides" select="if ($head = 'Φ') then () else eo:sides($raw)"/>
    <xsl:variable name="side" select="tokenize($raw, '\.')[last()][. = $eo:fork-sides]"/>
    <xsl:variable name="fork" select="if ($head = 'Φ' or empty($side)) then () else eo:sides(replace($raw, '\.[^.]*$', ''))"/>
    <xsl:choose>
      <xsl:when test="exists($side) and empty($sides) and eo:member($raw) != ''">
        <xsl:sequence select="eo:computed(eo:member($raw), $prefix)"/>
      </xsl:when>
      <xsl:when test="exists($fork) and empty($sides)">
        <xsl:sequence select="eo:branched($fork, substring-before($side, $eo:cactoos), $prefix)"/>
      </xsl:when>
      <xsl:when test="$head = 'Φ' and eo:inside($path)">
        <xsl:sequence select="eo:inner($path, $prefix)"/>
      </xsl:when>
      <xsl:when test="$head = 'Φ'">
        <xsl:sequence select="eo:global($path)"/>
      </xsl:when>
      <xsl:when test="exists($sides)">
        <xsl:sequence select="eo:forked($sides, $prefix)"/>
      </xsl:when>
      <xsl:when test="contains($raw, '.')">
        <xsl:sequence select="concat(eo:dispatched(replace($raw, '\.[^.]*$', ''), $prefix), '.', eo:take(eo:spelled(tokenize($raw, '\.')[last()])))"/>
      </xsl:when>
      <xsl:when test="matches($raw, '^𝜎\d+$')">
        <xsl:sequence select="eo:argument($raw)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:computed($raw, $prefix)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The meta a path names, when every attribute it takes off a meta is one
  the record of that meta binds to another meta, or nothing. A meta that
  is only an alias of a path names what that path names. An attribute
  taken off a formation with a λ is what the λ answers, which no record
  spells out, so such a path names nothing. A "left🌵" or a "right🌵"
  taken off a copy of a fork, or of an if, which hands both of its
  voids to a fork, is the argument the copy binds to the void of that
  side, since the fork names its sides after its voids.
  -->
  <xsl:function name="eo:member" as="xs:string" cache="yes">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="names" select="tokenize($path, '\.')"/>
    <xsl:choose>
      <xsl:when test="empty($names)">
        <xsl:sequence select="''"/>
      </xsl:when>
      <xsl:when test="count($names) = 1 and eo:path($path) != ''">
        <xsl:sequence select="eo:member(eo:path($path))"/>
      </xsl:when>
      <xsl:when test="count($names) = 1">
        <xsl:sequence select="$path"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="holder" select="eo:member(string-join($names[position() lt last()], '.'))"/>
        <xsl:variable name="bind" select="eo:record($holder)[empty(@λ)]/meta[@attr = ($names[last()], $names[last()][. = $eo:fork-sides] ! concat('v🌵', substring-before(., $eo:cactoos)))]"/>
        <xsl:sequence select="normalize-space(string($bind[1]))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of the fork of an atom a path names, followed by every
  argument bound to that fork in the order they were bound, so that the
  last one bound to a name is the one the fork holds, or nothing when
  the path names no such fork. An atom that answers a bool, such as
  "L_bytes_eq", answers "Φ.bool" with a formation of the λ "L_fork" as its
  "fork", which phino spells out as a record with that λ. The fork has a
  condition, "on🌵", and two sides, "left🌵" and "right🌵", which name its
  voids "v🌵left" and "v🌵right", as the fork that "true" and "false" give
  "bool" does. A record that applies a fork binds those voids.
  -->
  <xsl:function name="eo:sides" as="element()*" cache="yes">
    <xsl:param name="path" as="xs:string"/>
    <xsl:variable name="member" select="eo:member($path)"/>
    <xsl:variable name="record" select="if ($member = '') then () else eo:record($member)"/>
    <xsl:choose>
      <xsl:when test="$record/@λ = 'L_fork'">
        <xsl:sequence select="($record, $record/*)"/>
      </xsl:when>
      <xsl:when test="exists($record/@of) and empty($record/@λ) and tokenize($record/@of, '\.')[1] != 'Φ'">
        <xsl:variable name="inner" select="eo:sides(string($record/@of))"/>
        <xsl:sequence select="if (exists($inner)) then ($inner, $record/*) else ()"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The sides a fork may take: the one its condition takes when the
  condition is a constant, "FF-" for the left side and "00-" for the
  right one, both of them when it is a symbol the atom computes, and
  none when it is anything else.
  -->
  <xsl:function name="eo:taken" as="xs:string*">
    <xsl:param name="sides" as="element()*"/>
    <xsl:variable name="on" select="$sides[@attr = 'on🌵'][last()][self::datum or self::symbol]"/>
    <xsl:variable name="bytes" select="$on ! upper-case(eo:bytes(normalize-space(.)))"/>
    <xsl:choose>
      <xsl:when test="$bytes = 'FF-'">
        <xsl:sequence select="'left'"/>
      </xsl:when>
      <xsl:when test="$bytes = '00-'">
        <xsl:sequence select="'right'"/>
      </xsl:when>
      <xsl:when test="$on[self::symbol] and not(eo:constant(normalize-space($on)))">
        <xsl:sequence select="('left', 'right')"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The argument a fork binds to one of its sides, left or right: the one
  the void the side names holds, or the side itself, when it names no
  attribute, or nothing, when the side names a void no argument fills, or
  an attribute taken off another object, such as "ρ.left🌵.φ".
  -->
  <xsl:function name="eo:picked" as="element()?">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:variable name="pick" select="$sides[@attr = concat($side, $eo:cactoos)][last()]"/>
    <xsl:sequence select="if ($pick[self::ref]) then $sides[@attr = normalize-space($pick)][last()][not(self::void)] else $pick[not(self::void)]"/>
  </xsl:function>
  <!--
  The Java of a fork of an atom, given as "eo:sides" gives it: the side
  its condition takes. A constant condition takes one side, so the fork
  is that side, and the other one is never built. A condition the atom
  computes makes the fork an if that builds the side it takes, and the
  if runs only when a reader first asks the fork for anything, since EO
  works out no object before that, so the condition is computed then
  and not where the fork is built.
  -->
  <xsl:function name="eo:forked" as="xs:string">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="on" select="normalize-space($sides[@attr = 'on🌵'][last()])"/>
    <xsl:variable name="taken" select="eo:taken($sides)"/>
    <xsl:if test="empty($taken)">
      <xsl:sequence select="eo:taint(concat($prefix, ' forks on ', $on, ' in the fork ', $sides[1]/@meta, ', which is neither a bool nor a symbol'))"/>
    </xsl:if>
    <xsl:variable name="java" select="$taken ! eo:branched($sides, ., $prefix)"/>
    <xsl:sequence select="if (count($java) = 1) then $java else concat('new PhLazy(() -&gt; ', eo:value($on, 'boolean'), ' ? ', $java[1], ' : ', $java[2], ')')"/>
  </xsl:function>
  <!-- The Java of the object a fork binds to one of its sides, left or right. -->
  <xsl:function name="eo:branched" as="xs:string">
    <xsl:param name="sides" as="element()*"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:variable name="bind" select="eo:picked($sides, $side)"/>
    <xsl:if test="empty($bind)">
      <xsl:sequence select="eo:taint(concat($prefix, ' takes ', normalize-space($sides[@attr = $side || $eo:cactoos][last()]), ' on the ', $side, ' side of the fork ', $sides[1]/@meta, ', which names no argument bound to the fork'))"/>
    </xsl:if>
    <xsl:sequence select="eo:bound($bind, $prefix)"/>
  </xsl:function>
  <!--
  The symbols a fork of an atom reads, given as "eo:sides" gives it: its
  condition and every symbol of the sides it may take.
  -->
  <xsl:function name="eo:branching" as="xs:string*">
    <xsl:param name="sides" as="element()*"/>
    <xsl:variable name="picked" select="eo:taken($sides) ! eo:picked($sides, .)"/>
    <xsl:sequence select="($sides[@attr = 'on🌵'][last()][self::symbol] ! normalize-space(.), eo:origins($picked))"/>
  </xsl:function>
  <!--
  The symbols arguments a record binds are built from: a symbol itself,
  and every symbol of a record or of the head of a path.
  -->
  <xsl:function name="eo:origins" as="xs:string*">
    <xsl:param name="binds" as="element()*"/>
    <xsl:sequence select="($binds[self::symbol] ! normalize-space(.), $binds[self::meta] ! eo:borne(normalize-space(.)), $binds[self::ref] ! tokenize(normalize-space(.), '\.')[1][. != 'Φ'] ! eo:borne(.))"/>
  </xsl:function>
  <!--
  The record of the protocol that spells out the object a meta names. A
  record that copies the object a copy phino memoized copies, with the
  same arguments, stands for the bytes phino memoized that copy as, when
  they are a symbol or a datum, since the λ of that copy answers them,
  and the atom has them computed already, while the copy would make the
  program compute them once again. The answer of a memo is spelled out
  with no memo asked, since phino may memoize a copy as that very copy.
  -->
  <xsl:function name="eo:record" as="element()?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="eo:spelling($meta)"/>
    <xsl:sequence select="($record[@of] ! key('eo:memoized', eo:copy(.), $eo:doc) ! eo:spelling(string(@as))[@of = 'Φ.bytes' and count(*) = 1 and (symbol | datum)[@attr = 'φ']], $record)[1]"/>
  </xsl:function>
  <!--
  The record of the protocol that spells out the object a meta names, as
  the protocol writes it. A meta that is only an answer, a morph, a
  binding, a share, an evaluation or a memory of another one stands for
  the object that other one names.
  -->
  <xsl:function name="eo:spelling" as="element()?">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="record" select="key('eo:recorded', $meta, $eo:doc)[1]"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if (exists($record) or $alias = '' or contains($alias, '.')) then $record else eo:spelling($alias)"/>
  </xsl:function>
  <!--
  The object a record copies and every argument it binds, in one line,
  which two records share only when they copy one object with the same
  arguments.
  -->
  <xsl:function name="eo:copy" as="xs:string">
    <xsl:param name="record" as="element()"/>
    <xsl:sequence select="string-join(($record/@of, $record/* ! concat(name(), ' ', @attr, ' ', normalize-space(.))), ' | ')"/>
  </xsl:function>
  <!--
  The path a meta stands for, when the alias that names
  it, or the one that names that one in turn, is an attribute taken off
  another meta, or nothing when it stands for a record.
  -->
  <xsl:function name="eo:path" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="alias" select="eo:alias($meta)"/>
    <xsl:sequence select="if (exists(key('eo:recorded', $meta, $eo:doc)) or $alias = '') then '' else if (contains($alias, '.')) then $alias else eo:path($alias)"/>
  </xsl:function>
  <!--
  The meta or path an alias gives another meta, or nothing: an answer, a
  morph, a binding or a share, which names the object it holds; an
  evaluation, which names what the λ of an object answered; or a memory,
  which names the object phino remembers the meta to be, after "as".
  -->
  <xsl:function name="eo:alias" as="xs:string">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:sequence select="normalize-space(key('eo:aliased', $meta, $eo:doc)[1] ! (if (self::remembered) then @as else .))"/>
  </xsl:function>
  <!--
  Every symbol a record names, down to the bottom, so that the atom
  computes them before it throws. Whether the record can be built at all
  is not asked here, since a record that cannot says so where it is built,
  and its entry is a taint either way. A record that names the fork of an
  atom names the symbols the fork reads, and a symbol names itself.
  -->
  <xsl:function name="eo:borne" as="xs:string*">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="sides" select="eo:sides($meta)"/>
    <xsl:variable name="record" select="eo:record($meta)"/>
    <xsl:variable name="binds" select="$record/*[not(@attr = 'ρ')]"/>
    <xsl:sequence select="if (matches($meta, '^𝜎\d+$')) then $meta else if (exists($sides)) then eo:branching($sides) else (eo:path($meta) ! tokenize(., '\.')[1][. != 'Φ'] ! eo:borne(.), $record/@of ! tokenize(normalize-space(.), '\.')[1][. != 'Φ'] ! eo:borne(.), eo:origins($binds))"/>
  </xsl:function>
  <!-- The symbols the message a flow throws is built from, or nothing when it throws none. -->
  <xsl:function name="eo:bearing" as="xs:string*">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="stop" select="eo:stop($leaf)"/>
    <xsl:if test="exists($stop)">
      <xsl:sequence select="eo:carried(normalize-space($stop))"/>
    </xsl:if>
  </xsl:function>
  <!-- The symbols the message of a copy of "throw" is built from, where the copy is named by its meta. -->
  <xsl:function name="eo:carried" as="xs:string*">
    <xsl:param name="copy" as="xs:string"/>
    <xsl:sequence select="eo:borne(normalize-space((key('eo:recorded', $copy, $eo:doc)/*[@attr = 'x'])[1]))"/>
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
  The symbol the root of a flow dataizes, or nothing when the flow throws
  or came down to a constant. A flow that did none of these is a taint.
  A symbol planted for a local attribute stands for the entire object,
  so returning it preserves every attribute that bare data would lose.
  -->
  <xsl:function name="eo:root" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="root" select="eo:rooted($leaf)[self::manufactured]"/>
    <xsl:choose>
      <xsl:when test="exists($root)">
        <xsl:variable name="symbol" select="string($root)"/>
        <xsl:variable name="bare" select="if (map:contains($eo:voids, $symbol)) then $eo:voids($symbol)[2] != 'attribute' and not($eo:identity = concat('ξ.', $eo:voids($symbol)[1])) and exists(eo:returns($locator)) else not(eo:type($symbol) = 'Phi')"/>
        <xsl:if test="not(eo:constant($symbol)) and empty($eo:around) and $bare">
          <xsl:sequence select="eo:bare($symbol)"/>
        </xsl:if>
        <xsl:sequence select="$symbol"/>
      </xsl:when>
      <xsl:when test="exists(eo:stop($leaf)) or exists(eo:fixed($leaf))"/>
      <xsl:otherwise>
        <xsl:sequence select="eo:rootless($leaf)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The record of what the root of a flow came down to, a symbol or its
  bytes, which closes the run, or nothing when the flow stopped inside the dataization of the root. The
  record is the last child of that dataization when the dataization is
  whole, and stands inside the leaf after the records of the dataizations
  that opened inside it when it closes there.
  -->
  <xsl:function name="eo:rooted" as="element()?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:choose>
      <xsl:when test="eo:split($leaf)">
        <xsl:sequence select="($leaf/(manufactured | dataized))[eo:opened($leaf) + 1]"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="$eo:run/(manufactured | dataized)[last()]"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The bytes a flow came down to right where it dataized its root, or
  nothing when it dataized a symbol there, or stopped.
  -->
  <xsl:function name="eo:fixed" as="xs:string?">
    <xsl:param name="leaf" as="element()"/>
    <xsl:variable name="bytes" select="normalize-space(eo:rooted($leaf)[self::dataized])"/>
    <xsl:if test="$bytes != ''">
      <xsl:sequence select="$bytes"/>
    </xsl:if>
  </xsl:function>
  <!--
  Stop the rendering of a flow whose root is data the atom would return
  bare, while the protocol does not name the object around it, unless the
  tables of "eo:infer" say that the body is a number, a bool or bytes,
  which is what "Data.ToPhi" makes of the data anyway. Bare data loses the
  object around it, so the atom of a body of any other type, a string or
  an "i16" for example, would lose every attribute of its own. A body the
  tables say nothing about may be anything, so its entry is a taint as
  well.
  -->
  <xsl:function name="eo:bare">
    <xsl:param name="root" as="xs:string"/>
    <xsl:variable name="types" as="xs:string*" select="eo:returns($locator)"/>
    <xsl:variable name="others" as="xs:string*" select="$types[not(. = ('Φ.number', 'Φ.bool', 'Φ.true', 'Φ.false', 'Φ.bytes'))]"/>
    <xsl:choose>
      <xsl:when test="empty($types)">
        <xsl:sequence select="eo:taint(concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference does not say what ', $locator, ' returns'))"/>
      </xsl:when>
      <xsl:when test="exists($others)">
        <xsl:sequence select="eo:taint(concat('The root ', $root, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($others, ' and '), ', and bare data would lose the object around it'))"/>
      </xsl:when>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java type of the data a flow came down to, as the tables of
  "eo:infer" say what the body returns, which is the only place that
  says what bytes alone are: a bool, a number, or bytes.
  -->
  <xsl:function name="eo:carrier" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:variable name="types" as="xs:string*" select="eo:returns($locator)"/>
    <xsl:sequence select="eo:bare($bytes)"/>
    <xsl:choose>
      <xsl:when test="every $t in $types satisfies $t = ('Φ.bool', 'Φ.true', 'Φ.false')">
        <xsl:sequence select="'boolean'"/>
      </xsl:when>
      <xsl:when test="every $t in $types satisfies $t = 'Φ.number'">
        <xsl:sequence select="'double'"/>
      </xsl:when>
      <xsl:when test="every $t in $types satisfies $t = 'Φ.bytes'">
        <xsl:sequence select="'byte[]'"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The root ', $bytes, ' of the entry ', $number, ' is bare data, while inference says ', $locator, ' returns ', string-join($types, ' or '), ', and bare data is one of them only'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The object a void is, as a chain of takes off the atom. -->
  <xsl:function name="eo:object" as="xs:string">
    <xsl:param name="void" as="xs:string"/>
    <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', tokenize($eo:inputs($void)[1], '\.') ! concat('.take(&quot;', eo:literal(.), '&quot;)')), '')"/>
  </xsl:function>
  <xsl:variable name="eo:copies" as="map(xs:string, xs:string)" select="map:merge(tokenize($sources, '\r?\n')[. != ''] ! map {substring-before(., '&#9;'): substring-after(., '&#9;')})"/>
  <xsl:variable name="eo:identity" select="key('eo:written', concat($locator, '.φ'), doc($source))[empty(o)]/@base"/>
  <xsl:function name="eo:formation" as="element(o)?">
    <xsl:param name="loc" as="xs:string"/>
    <xsl:variable name="tops" select="map:keys($eo:copies)[. = $loc or starts-with($loc, concat(., '.'))]"/>
    <xsl:variable name="top" select="sort($tops, (), string-length#1)[last()]"/>
    <xsl:sequence select="if (exists($top)) then key('eo:written', $loc, doc($eo:copies($top)))[not(@base)][1] else ()"/>
  </xsl:function>
  <!--
  The first morph names the object the body returns. A named argument can
  be rebuilt from the dataized result if the formation passes that argument
  through unchanged on every successful branch.
  -->
  <xsl:variable name="eo:applied" select="key('eo:recorded', normalize-space($eo:answer), $eo:doc)[1][count(*) = 1][matches(@of, '^Φ(\.[^.\s()]+)+$')][not(starts-with(@of, concat($locator, '.')))]"/>
  <xsl:variable name="eo:formation" select="$eo:applied[*/@attr != 'φ']/@of ! eo:formation(.)"/>
  <xsl:variable name="eo:payload" select="eo:payload($eo:formation)[. = $eo:applied/*/@attr]"/>
  <xsl:variable name="eo:wrapper" select="$eo:applied[*/@attr = 'φ' or exists($eo:payload[eo:preserves($eo:formation, .)])]"/>
  <xsl:variable name="eo:around" as="xs:string?" select="$eo:wrapper/@of ! string(.)"/>
  <xsl:function name="eo:preserves" as="xs:boolean">
    <xsl:param name="formation" as="element(o)"/>
    <xsl:param name="void" as="attribute()"/>
    <xsl:variable name="links" select="($void, eo:aliases($formation, $void)) ! concat('ξ.', .)"/>
    <xsl:variable name="body" select="$formation/o[@name = 'φ']"/>
    <xsl:variable name="sides" select="$body/o[@as = ('v🌵left', 'v🌵right')]"/>
    <xsl:variable name="box" select="$eo:run/boxed[. = concat($eo:answer/@meta, '.φ')]/@meta"/>
    <xsl:variable name="guard" select="$body[@base = '.if']/o[not(@as)][1]/@loc ! eo:exact(.)"/>
    <xsl:variable name="branch" select="$guard = ('Φ.bool', 'Φ.true', 'Φ.false') and exists($eo:run/evaluate[@at = $box][@λ = 'L_fork'])"/>
    <xsl:variable name="verifies" select="count($sides) = 2 and count($sides[@base = $links][empty(o)]) = 1 and exists($sides[@base = 'Φ.l🌵.throw'])"/>
    <xsl:sequence select="exists($body[@base = $links][empty(o)]) or ($branch and $verifies)"/>
  </xsl:function>
  <xsl:function name="eo:decorated" as="xs:string">
    <xsl:param name="data" as="xs:string"/>
    <xsl:if test="$eo:wrapper/*/@attr != 'φ'">
      <xsl:variable name="reached" select="eo:reached()"/>
      <xsl:for-each select="($reached ! eo:recorded(.))[1]">
        <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' depends on a live record from ', @λ, ' that must be shared across reads'))"/>
      </xsl:for-each>
      <xsl:for-each select="($eo:doc//looped[@symbol = $reached])[1]">
        <xsl:sequence select="eo:taint(concat('The result of the entry ', $number, ' depends on a loop phino cut at ', @of, ' for ', @symbol))"/>
      </xsl:for-each>
    </xsl:if>
    <xsl:variable name="binding" select="eo:literal(eo:unveiled($eo:wrapper/*/@attr))"/>
    <xsl:sequence select="concat('new PhApplication(', eo:global($eo:around), ', &quot;', $binding, '&quot;, ', $data, ')')"/>
  </xsl:function>
  <!-- The objects "Data.ToPhi" makes of a Java value, each with the type of that value. -->
  <xsl:variable name="eo:carriers" as="map(xs:string, xs:string)" select="map {'Φ.number': 'double', 'Φ.bytes': 'byte[]'}"/>
  <!--
  The Java of the root of a flow as the object the atom returns: inside the
  object the protocol names around it, or, when the protocol names none, a
  void and a copy as they are, and data wrapped into the carrier the tables
  of "eo:infer" give the body, since bytes alone do not say what they
  are.
  -->
  <xsl:function name="eo:returned" as="xs:string">
    <xsl:param name="root" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($eo:around) and (map:contains($eo:voids, $root) or eo:type($root) = 'Phi')">
        <xsl:sequence select="eo:argument($root)"/>
      </xsl:when>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($root, eo:carrier($root)), ')')"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around) and not(map:contains($eo:voids, $root)) and not(eo:type($root) = 'Phi')">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($root, $eo:carriers($eo:around)), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:argument($root))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of the bytes a flow came down to as the object the atom returns:
  inside the object the protocol names around them, or, when the protocol
  names none, wrapped into the carrier the tables of "eo:infer" give
  the body.
  -->
  <xsl:function name="eo:constant-returned" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="empty($eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($bytes, eo:carrier($bytes)), ')')"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:carriers, $eo:around)">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($bytes, $eo:carriers($eo:around)), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:decorated(eo:literal-of($bytes, 'Phi'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The name of an attribute the way the program that runs knows it. The
  planting gives a helper the parser lifted out of the body of a formation
  with a stub a trailing 🌵 in the copy phino reads, which the program never
  sees, so that 🌵 comes off.
  -->
  <xsl:function name="eo:spelled" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace($name, '^(a🌵.+)🌵$', '$1')"/>
  </xsl:function>
  <!--
  A runtime lookup in Java. Only the protocol names the sides of a fork.
  If neither "eo:member" nor "eo:branched" resolved a side, the entry
  must stay in EO.
  -->
  <xsl:function name="eo:take" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:if test="$name = $eo:fork-sides">
      <xsl:sequence select="eo:taint(concat('The entry ', $number, ' cannot take the symbolic fork side ', $name, ' at runtime'))"/>
    </xsl:if>
    <xsl:sequence select="concat('take(&quot;', eo:literal($name), '&quot;)')"/>
  </xsl:function>
  <!-- A path the protocol writes, with every name in it the way the program that runs knows it. -->
  <xsl:function name="eo:unstubbed" as="xs:string">
    <xsl:param name="path" as="xs:string"/>
    <xsl:sequence select="string-join(tokenize($path, '\.') ! eo:spelled(.), '.')"/>
  </xsl:function>
  <!--
  An object of the world, as a chain of takes off the root of the universe.
  The "throw" the lowering keeps in "Φ.l🌵" lives only in the world phino
  reads, while the program knows every "T" it came from as the
  terminator, which keeps its argument as the message.
  -->
  <xsl:function name="eo:global" as="xs:string">
    <xsl:param name="object" as="xs:string"/>
    <xsl:sequence select="if ($object = 'Φ.l🌵.throw') then 'new PhTerminator()' else string-join(('Phi.Φ', tokenize(substring-after($object, 'Φ.'), '\.') ! eo:take(eo:spelled(.))), '.')"/>
  </xsl:function>
  <!--
  The last statement of a leaf of the tree of ifs: the return of what the
  flow came to, or the throw of the message the flow stopped at.
  -->
  <xsl:function name="eo:ending" as="xs:string">
    <xsl:param name="leaf" as="element()"/>
    <xsl:param name="depth" as="xs:integer"/>
    <xsl:variable name="indent" select="string-join((1 to $depth) ! '    ', '')"/>
    <xsl:variable name="thrown" select="eo:thrown($leaf)"/>
    <xsl:variable name="root" select="eo:root($leaf)"/>
    <xsl:choose>
      <xsl:when test="exists($thrown)">
        <xsl:sequence select="concat($indent, 'throw new ExFailure(&quot;%s&quot;, ', $thrown, ');&#10;')"/>
      </xsl:when>
      <xsl:when test="exists($root) and eo:constant($root)">
        <xsl:sequence select="concat($indent, 'return ', eo:constant-returned(eo:bytes($root)), ';&#10;')"/>
      </xsl:when>
      <xsl:when test="exists($root)">
        <xsl:sequence select="concat($indent, 'return ', eo:returned($root), ';&#10;')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat($indent, 'return ', eo:constant-returned(eo:fixed($leaf)), ';&#10;')"/>
      </xsl:otherwise>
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
  <!--
  The whole Java file of the atom, around the body of its lambda and the
  methods of its symbols, each of which starts with an empty line.
  -->
  <xsl:function name="eo:java" as="xs:string">
    <xsl:param name="body" as="xs:string"/>
    <xsl:param name="methods" as="xs:string"/>
    <xsl:variable name="class" select="eo:class()"/>
    <xsl:sequence select="string-join(('/*', ' * This file was generated by eo-lowering, from the protocol of the entry', ' * ' || $number || ', which is {@code ' || $locator || '}.', ' * This code is not optimized, on purpose: it keeps a method for every', ' * symbol and a branch for every fork, even a branch that can never be', ' * taken. The Java compiler and the JIT are expected to optimize it.', ' */', 'package ' || eo:package() || ';', '', 'import org.eolang.*;', '', '/**', ' * The atom that took the place of the body of {@code ' || $locator || '}.', ' */', '@XmirObject(oname = &quot;' || eo:literal(string-join(eo:names(), '.')) || '&quot;)', 'public final class ' || $class || ' extends PhDefault implements Atom {', '    public ' || $class || '() {', '        super(new Attrs(new Attr(Phi.RHO, new AtRho())));', '    }', '', '    @Override', '    public Phi lambda() {', $body || '    }' || replace('&#10;' || $methods, '&#10;$', ''), '}', ''), '&#10;')"/>
  </xsl:function>
  <!--
  Every symbol some flow reaches, in the order phino minted them. The roots
  are read at the leaves, and the condition of every fork where it forks,
  and each symbol reached reaches the symbols it reads, whatever their
  numbers are, since phino numbers the symbols of an answer it renamed
  from an earlier one in the order they appear in that answer, so a
  symbol may read one with a greater number. A root that is a void is
  returned as the object it is, and is never read as data at all, and
  neither is a root that is a constant. A joined symbol reads its
  condition and both of its branches, and a deferred one the arguments it
  binds that are no voids, since a void bound to a copy is the object it
  is as well. A symbol phino fed arguments to is deferred too, and reads
  the record it copies. A symbol that nothing defines, or one that reads itself
  through the symbols it reads, leaves the atom nothing to compute it by.
  -->
  <xsl:function name="eo:reached" as="xs:string*">
    <xsl:variable name="all" select="distinct-values(($eo:doc//(minted | joined | deferred | looped | fed | opaque)/@symbol, map:keys($eo:voids)))"/>
    <xsl:variable name="seeds" as="xs:string*" select="distinct-values((map:keys($eo:leaves) ! (eo:root($eo:leaves(.)), eo:bearing($eo:leaves(.)))[not(map:contains($eo:voids, .)) and not(eo:constant(.))], map:keys($eo:nodes) ! $eo:nodes(.)[not(eo:constant(.))]))"/>
    <xsl:variable name="reached" select="map:keys(eo:closure(map:merge($seeds ! map:entry(string(.), true())), $seeds ! string(.), map:merge($all ! map:entry(string(.), true()))))"/>
    <xsl:for-each select="$reached[not(. = $all)][1]">
      <xsl:sequence select="eo:taint(concat('The symbol ', ., ' of the entry ', $number, ' is read, while nothing defines it'))"/>
    </xsl:for-each>
    <xsl:for-each select="sort(eo:circular(map:merge($reached ! map:entry(string(.), true()))), (), eo:serial#1)[1]">
      <xsl:sequence select="eo:taint(concat('The symbol ', ., ' of the entry ', $number, ' reads itself, through the symbols it reads'))"/>
    </xsl:for-each>
    <xsl:sequence select="sort($reached, (), eo:serial#1)"/>
  </xsl:function>
  <!--
  The symbols reached, and every symbol the ones just reached read, again
  and again, until no new one comes. A symbol that nothing defines reads
  nothing.
  -->
  <xsl:function name="eo:closure" as="map(xs:string, xs:boolean)">
    <xsl:param name="reached" as="map(xs:string, xs:boolean)"/>
    <xsl:param name="fresh" as="xs:string*"/>
    <xsl:param name="all" as="map(xs:string, xs:boolean)"/>
    <xsl:variable name="next" select="distinct-values($fresh[map:contains($all, .)] ! eo:reads(.)[not(eo:constant(.))])[not(map:contains($reached, .))]"/>
    <xsl:sequence select="if (empty($next)) then $reached else eo:closure(map:merge(($reached, $next ! map:entry(string(.), true()))), $next, $all)"/>
  </xsl:function>
  <!--
  The symbols that read themselves, or read one that does, through the
  symbols they read. Those that read only symbols out of the rest are taken
  away, again and again, and what is left can never be computed first.
  -->
  <xsl:function name="eo:circular" as="xs:string*">
    <xsl:param name="left" as="map(xs:string, xs:boolean)"/>
    <xsl:variable name="free" select="map:keys($left)[every $read in eo:reads(.)[not(eo:constant(.))] satisfies not(map:contains($left, $read))]"/>
    <xsl:sequence select="if (empty($free)) then map:keys($left) else eo:circular(map:remove($left, $free))"/>
  </xsl:function>
  <!--
  The symbols and constants the atom reads to compute a symbol. A joined
  symbol reads its condition, the branches that are no terminators, and
  the symbols the message it throws is built from. A cut that stands for
  a copy, as "eo:entered" finds, reads the symbols of that copy. A
  deferred symbol reads
  the arguments it binds that are no voids, and the symbols of the record
  it copies, when phino names the object by a meta, or, when that record
  is the fork of an atom, the condition of the fork, even a void, since
  the atom forks on its bytes, and the sides it may take. A minted symbol
  reads its operands. A void reads nothing.
  -->
  <xsl:function name="eo:reads" as="xs:string*" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="exists(key('eo:joined', $symbol, $eo:doc))">
        <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1]"/>
        <xsl:sequence select="(eo:condition($joined), ('left', 'right') ! eo:branch($joined, .)[not(. = $joined/@terminator)], $joined[@terminator = (@left, @right) and @raised] ! eo:carried(string(@raised)))"/>
      </xsl:when>
      <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc)[1] ! eo:entered(.))">
        <xsl:sequence select="eo:borne(eo:entered(key('eo:deferred', $symbol, $eo:doc)[1]))[not(map:contains($eo:voids, .))]"/>
      </xsl:when>
      <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc))">
        <xsl:variable name="copy" select="key('eo:deferred', $symbol, $eo:doc)[1]"/>
        <xsl:variable name="raw" select="string(($copy/@object, $copy/@of)[1])"/>
        <xsl:variable name="head" select="tokenize($raw, '\.')[1][. != 'Φ']"/>
        <xsl:variable name="sides" select="if (exists($head)) then eo:sides($raw) else ()"/>
        <xsl:variable name="forks" select="if (exists($sides)) then ($sides, eo:arguments($copy)) else ()"/>
        <xsl:sequence select="($forks[@attr = 'on🌵'][last()][self::symbol] ! normalize-space(.), (if (exists($forks)) then eo:branching($forks) else (eo:origins(eo:arguments($copy)), $head ! eo:borne(.)))[not(map:contains($eo:voids, .))])"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:voids, $symbol)"/>
      <xsl:when test="exists(eo:callable-firing($symbol))">
        <xsl:sequence select="eo:origins(eo:binds(eo:callable-record($symbol)))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:operands($symbol)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!-- The firing that gives an application of an input its result. -->
  <xsl:function name="eo:callable-firing" as="element(evaluate)?" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="key('eo:minted', $symbol, $eo:doc)[1]/parent::evaluate[exists(eo:callable-input(.))]"/>
  </xsl:function>
  <xsl:function name="eo:callable-record" as="element()" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:callable-firing($symbol)"/>
    <xsl:variable name="at" select="$firing/@at"/>
    <xsl:variable name="objects" select="($at, $firing/preceding-sibling::morph[@at = $at][1]/morphed[last()]/@meta) ! eo:record(string(.))"/>
    <xsl:variable name="record" select="$objects[@λ = $firing/@λ][1]"/>
    <xsl:if test="empty($record)">
      <xsl:sequence select="eo:taint('The application for ' || $symbol || ' of the entry ' || $number || ' has no recorded application at ' || $at)"/>
    </xsl:if>
    <xsl:sequence select="$record"/>
  </xsl:function>
  <!--
  The firing that minted a symbol, when its λ is a call that answers a
  record, or nothing.
  -->
  <xsl:function name="eo:recorded" as="element()?">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="minted" select="key('eo:minted', $symbol, $eo:doc)[1]"/>
    <xsl:if test="exists($minted)">
      <xsl:variable name="firing" select="eo:firing($minted)"/>
      <xsl:sequence select="$firing[exists($eo:operations[@λ = $firing/@λ][@fields])]"/>
    </xsl:if>
  </xsl:function>
  <!--
  The name of the field of the record a symbol reads, where the symbol was
  minted by a call that answers a record. phino mints the symbols of the
  fields one after another, right inside the firing, in the order
  the stub lists them, so a firing that minted another number of them, or
  minted one somewhere else, is one the atom cannot read.
  -->
  <xsl:function name="eo:field" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:recorded($symbol)"/>
    <xsl:variable name="fields" select="tokenize($eo:operations[@λ = $firing/@λ]/@fields, ' ')"/>
    <xsl:variable name="symbols" select="$firing/minted/@symbol ! string(.)"/>
    <xsl:if test="count($symbols) != count($fields) or not($symbol = $symbols)">
      <xsl:sequence select="eo:taint(concat('The firing of ', $firing/@λ, ' in the entry ', $number, ' mints ', string-join($symbols, ' and '), ' for the record of ', count($fields), ' fields, while it must mint ', $symbol, ' among one symbol for each field'))"/>
    </xsl:if>
    <xsl:sequence select="$fields[index-of($symbols, $symbol)]"/>
  </xsl:function>
  <!--
  The name of the local of the lambda that keeps the record a firing
  answered, after the first symbol it minted.
  -->
  <xsl:function name="eo:holder" as="xs:string">
    <xsl:param name="firing" as="element()"/>
    <xsl:sequence select="concat($firing/minted[1]/@symbol, '$record')"/>
  </xsl:function>
  <!--
  The records the method of a symbol takes as its parameters: the record
  its field is read off, or every record the symbols it reads take, in the
  order phino minted them. A method takes them from its caller, and the
  lambda, which every call starts from, keeps them all, so that every
  method of a field of one record reads the same object, and the system is
  called once for all of them.
  -->
  <xsl:function name="eo:params" as="xs:string*" cache="yes">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="firing" select="eo:recorded($symbol)"/>
    <xsl:sequence select="if (exists($firing)) then eo:holder($firing) else sort(distinct-values(eo:reads($symbol)[not(eo:constant(.))] ! eo:params(.)), (), function($h) { eo:serial(substring-before($h, '$')) })"/>
  </xsl:function>
  <!--
  The statements the lambda opens with: one local for every record a
  reached symbol reads its field off, in the order phino minted them,
  holding the object of the call that answered it. The object is built
  only when a method first reads a field of it, and only once.
  -->
  <xsl:function name="eo:kept" as="xs:string">
    <xsl:param name="reached" as="xs:string*"/>
    <xsl:variable name="firings" as="element()*" select="$reached ! eo:recorded(.)"/>
    <xsl:sequence select="string-join(sort($firings/., (), function($f) { eo:serial(string($f/minted[1]/@symbol)) }) ! concat('        final Phi ', eo:holder(.), ' = new PhLazy(() -&gt; ', eo:filled(string(minted[1]/@symbol), ()), ');&#10;'), '')"/>
  </xsl:function>
  <!-- The number of a symbol, which is the order phino minted it in. -->
  <xsl:function name="eo:serial" as="xs:integer">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:if test="not(matches($symbol, '^𝜎\d+$'))">
      <xsl:sequence select="eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' has no number'))"/>
    </xsl:if>
    <xsl:sequence select="xs:integer(substring($symbol, 2))"/>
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
  <!-- A token is a constant when it is bytes written out, or a symbolized literal. -->
  <xsl:function name="eo:constant" as="xs:boolean">
    <xsl:param name="token" as="xs:string"/>
    <xsl:sequence select="not(starts-with($token, '𝜎')) or exists(key('eo:symbolized', $token, $eo:doc))"/>
  </xsl:function>
  <!-- The bytes of a constant token. -->
  <xsl:function name="eo:bytes" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:sequence select="if (starts-with($token, '𝜎')) then normalize-space(key('eo:symbolized', $token, $eo:doc)[1]) else $token"/>
  </xsl:function>
  <!--
  The condition a joined symbol depends on. phino names it by the meta its
  dataization was bound to, so the condition is the symbol or the bytes
  that dataization came down to.
  -->
  <xsl:function name="eo:condition" as="xs:string">
    <xsl:param name="joined" as="element()"/>
    <xsl:variable name="bound" select="key('eo:binding', string($joined/@on), root($joined))[. &lt;&lt; $joined][last()]"/>
    <xsl:sequence select="if (exists($bound)) then normalize-space(key('eo:dataization', normalize-space($bound), root($bound))[. &lt;&lt; $bound][last()]) else string($joined/@on)"/>
  </xsl:function>
  <!-- The symbol a joined symbol stands for on one side, left or right. -->
  <xsl:function name="eo:branch" as="xs:string">
    <xsl:param name="joined" as="element()"/>
    <xsl:param name="side" as="xs:string"/>
    <xsl:sequence select="if ($side = 'left') then string($joined/@left) else string($joined/@right)"/>
  </xsl:function>
  <!-- The symbols a minted symbol was made of, in the order of its operands. -->
  <xsl:function name="eo:operands" as="xs:string*">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="tokenize(normalize-space(key('eo:minted', $symbol, $eo:doc)[1]), ' ')"/>
  </xsl:function>
  <!--
  What the caller of the operation binds to the void of its error branch,
  such as "cant-slice" of a slice, as the record of the protocol names it:
  the copy whose dataization minted the symbol carries the binding among
  the bindings of its operands, and the dataization that answered for the
  copy points at the record the bindings landed in. Empty when the caller
  binds nothing, since no caller of eo-runtime does.
  -->
  <xsl:function name="eo:bound-fallback" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="evaluate" select="key('eo:minted', $symbol, $eo:doc)[1]/parent::evaluate"/>
    <xsl:variable name="copy" select="normalize-space(($evaluate/(memoized|evaluated)/@of)[1])"/>
    <xsl:variable name="record" select="key('eo:recorded', $copy, $eo:doc)[1][self::formed]"/>
    <xsl:sequence select="normalize-space($record/*[@attr = $name][1])"/>
  </xsl:function>
  <!--
  The bytes the bound fallback carries, when the record it names holds
  them, alone or one record away, through the attribute the formation it
  decorates gives them from. Empty when the record gives no bytes, which
  is how a fallback of no data says that Java cannot spell it.
  -->
  <xsl:function name="eo:bytes-of" as="xs:string">
    <xsl:param name="value" as="xs:string"/>
    <xsl:variable name="record" select="key('eo:recorded', $value, $eo:doc)[1]"/>
    <xsl:sequence select="normalize-space(($record/datum[@attr = 'φ'], key('eo:recorded', normalize-space($record/*[@attr = 'φ']), $eo:doc)[1]/datum[@attr = 'φ'])[1])"/>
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
  The arguments a copy takes, as the records of the protocol that bind
  them. A deferred copy with an argument that is no symbol cannot be made,
  since the atom has nothing to bind that argument to, and a void left
  unset fails the copy once the program runs. A copy phino put a symbol
  in the place of, where it cut a loop, takes every argument as the record
  of the protocol that spells it out. The "site🌵" of an "if" is no
  argument the program that runs knows, so it is left out.
  -->
  <xsl:function name="eo:arguments" as="element()*">
    <xsl:param name="copy" as="element()"/>
    <xsl:for-each select="$copy[self::deferred]/with/*[not(@attr = 'site🌵')][not(self::symbol)][1]">
      <xsl:sequence select="eo:taint(concat('The deferred symbol ', $copy/@symbol, ' of the entry ', $number, ' has the argument ', @attr, ', which is no symbol'))"/>
    </xsl:for-each>
    <xsl:sequence select="$copy/with/*[not(@attr = 'site🌵')]"/>
  </xsl:function>
  <!--
  The Java of a copy, which phino deferred or put a symbol in the place of
  where it cut a loop: the object phino names, or the formation a copy
  has no object for, applied to the arguments it binds, with the
  attributes phino took off the copy taken off it. An object of the world
  is reached as a chain of takes off the atom, so it must be inside the
  formation of the entry, since the atom reaches nothing else, and
  outside its "φ", since the patching drops that "φ" along with all it
  holds. An object phino names by a meta is the one its record spells
  out, built the way "eo:dispatched" builds a path, unless the record
  spells out a formation, which no object of the world declares, so the
  atom cannot reach it. A copy of the fork of an atom is the side of the
  fork its condition takes, and the arguments of the copy fill the
  voids of the fork, so they are no arguments of that side. The "φ"
  phino took off the end of the copy, as it does on its way down to the
  data of an object, is left out, since an object is what its "φ" is for
  any reader, while the "φ" of data is no object at all. A cut that
  names no object is a taint, since the earlier object phino took it
  for a repeat of has only its shape, not its arguments. A cut that
  stands for the data of a copy, as "eo:entered" finds, is that copy. A
  cut that stands for the entry itself, one level deeper, as
  "eo:repeated" finds, is the object a "Level" of that copy gives, as
  "eo:leveled" explains, which the atom builds only when a reader first
  asks it for anything, since EO dataizes the copy only then. A symbol
  phino fed arguments to, which it writes as "fed", is the copy its record
  spells out: the object of the symbol it applied, applied to them.
  -->
  <xsl:function name="eo:copied" as="xs:string">
    <xsl:param name="deferred" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($deferred)"/>
    <xsl:variable name="again" select="eo:repeated($deferred)"/>
    <xsl:variable name="prefix" select="concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:sequence select="if (exists($again)) then concat('new PhLazy(() -&gt; new Level(', eo:computed($again, $prefix), ').lambda())') else if (exists($entered)) then eo:computed($entered, $prefix) else eo:stopped($deferred)"/>
  </xsl:function>
  <!--
  The meta of the copy a cut stands for the data of, when that copy is
  the entry itself, one level deeper, as "eo:again" tells, or nothing.
  The copy is the one "eo:entered" finds, or, when it finds none, the
  object phino names for a cut it made right where it dataized that
  object, as it does in the frame of an operand, with nothing but "φ"
  taken after it, so that the data of the cut is the data of the copy.
  -->
  <xsl:function name="eo:repeated" as="xs:string?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="entered" select="eo:entered($copy)"/>
    <xsl:variable name="object" select="if (exists($entered)) then $entered else $copy[self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')]/@object[not(contains(., '.'))] ! string(.)"/>
    <xsl:sequence select="$object[eo:again(.)]"/>
  </xsl:function>
  <!--
  Whether the copy a cut stands for is the entry itself, one level
  deeper: it copies the very object the entry copies, as "eo:alike"
  tells, binds the same voids of it and no "ρ", and the atom keeps no
  record of a call, as "eo:kept" explains, which a level would have to
  keep of its own.
  -->
  <xsl:function name="eo:again" as="xs:boolean">
    <xsl:param name="meta" as="xs:string"/>
    <xsl:variable name="copy" select="eo:record($meta)"/>
    <xsl:variable name="entry" select="$eo:entry ! eo:record(.)"/>
    <xsl:try>
      <xsl:sequence select="exists($entry[@of]) and exists($copy[@of]) and empty($copy/*[@attr = 'ρ']) and empty($eo:doc//*[@λ = $eo:operations[@fields]/@λ]) and deep-equal(sort(eo:binds($copy)/@attr ! string(.)), sort(eo:binds($entry)/@attr ! string(.))) and eo:alike(string($copy/@of), string($entry/@of))"/>
      <xsl:catch errors="eo:taint">
        <xsl:sequence select="false()"/>
      </xsl:catch>
    </xsl:try>
  </xsl:function>
  <!--
  Whether two paths the protocol writes name the same object: the atom
  spells them the same way, or they take the same attributes off two
  metas that name the same object. Two metas name the same object when
  their records copy the same object with no λ and bind the same
  attributes, in the same order, to the same arguments, since phino may
  give one application two record names, while the atom builds each of
  them on its own. Nothing else is proved the same.
  -->
  <xsl:function name="eo:alike" as="xs:boolean">
    <xsl:param name="one" as="xs:string"/>
    <xsl:param name="two" as="xs:string"/>
    <xsl:variable name="left" select="tokenize($one, '\.')"/>
    <xsl:variable name="right" select="tokenize($two, '\.')"/>
    <xsl:variable name="first" select="if (count($left) = 1) then eo:record($one)[@of][empty(@λ)] else ()"/>
    <xsl:variable name="second" select="if (count($right) = 1) then eo:record($two)[@of][empty(@λ)] else ()"/>
    <xsl:choose>
      <xsl:when test="$one = $two or eo:dispatched($one, 'The copy a cut stands for') = eo:dispatched($two, 'The copy the entry is')">
        <xsl:sequence select="true()"/>
      </xsl:when>
      <xsl:when test="count($left) gt 1 and count($right) gt 1">
        <xsl:sequence select="$left[last()] = $right[last()] and eo:alike(string-join($left[position() lt last()], '.'), string-join($right[position() lt last()], '.'))"/>
      </xsl:when>
      <xsl:when test="exists($first) and exists($second)">
        <xsl:sequence select="deep-equal($first/* ! concat(name(), ' ', @attr), $second/* ! concat(name(), ' ', @attr)) and eo:alike(string($first/@of), string($second/@of)) and (every $index in 1 to count($first/*) satisfies $first/*[$index] ! (if (self::meta or self::ref) then eo:alike(normalize-space(.), normalize-space($second/*[$index])) else normalize-space(.) = normalize-space($second/*[$index])))"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="false()"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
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
  <!--
  The copy a cut stands for the data of, or nothing. phino boxes every
  term it goes on to dataize in the frame of that dataization, and a cut
  it makes right in that frame stands for the data of the term it boxed
  under the place the cut names, when nothing but "φ" is taken after the
  object it cut. When that term is the "φ" of a copy of an object, the
  copy has the very same data, so the atom builds the copy, which may be
  an atom of its own and recurse in Java, and not the fork phino stopped
  at, whose sides EO would compute, one level of the copy at a time. A
  cut in the frame of an operand, which phino may give the same place,
  has no such box beside it. A copy of a fork, of a λ or of a formation
  is not taken, nor a copy the atom cannot build, so that such a cut
  stays what it was.
  -->
  <xsl:function name="eo:entered" as="xs:string?" cache="yes">
    <xsl:param name="copy" as="element()"/>
    <xsl:variable name="term" select="normalize-space($copy[self::looped][@by = 'dataize'][matches(string(@dispatch), '^(φ(\.φ)*)?$')]/../boxed[@meta = $copy/@at][1])"/>
    <xsl:variable name="meta" select="replace($term, '\.φ$', '')"/>
    <xsl:if test="ends-with($term, '.φ') and not(contains($meta, '.')) and exists(eo:record($meta)[self::formed][@of][empty(@λ)]) and empty(eo:sides($meta))">
      <xsl:try>
        <xsl:variable name="java" select="eo:computed($meta, 'The copy a cut stands for')"/>
        <xsl:variable name="methods" select="eo:records($java, ())"/>
        <xsl:sequence select="$meta[string-length(concat($java, $methods)) gt 0]"/>
        <xsl:catch errors="eo:taint"/>
      </xsl:try>
    </xsl:if>
  </xsl:function>
  <!--
  The Java of a copy phino deferred or cut, as "eo:copied" explains,
  when it stands for no copy "eo:entered" names. An "opaque" record
  names an attribute of a symbol, so the object itself does the lookup.
  -->
  <xsl:function name="eo:stopped" as="xs:string">
    <xsl:param name="deferred" as="element()"/>
    <xsl:if test="$deferred[self::looped][empty(@object)]">
      <xsl:sequence select="eo:taint(concat('The looped symbol ', $deferred/@symbol, ' of the entry ', $number, ' stands for a cut phino names no object of'))"/>
    </xsl:if>
    <xsl:variable name="raw" select="string(($deferred/@object, $deferred[not(self::looped)]/@of)[1])"/>
    <xsl:variable name="of" select="eo:unstubbed($raw)"/>
    <xsl:variable name="names" select="tokenize(substring-after($of, concat($locator, '.')), '\.')"/>
    <xsl:variable name="subject" select="concat('The ', name($deferred), ' symbol ', $deferred/@symbol, ' of the entry ', $number)"/>
    <xsl:variable name="meta" select="tokenize($raw, '\.')[1] != 'Φ'"/>
    <xsl:variable name="sides" select="if ($meta) then eo:sides($raw) else ()"/>
    <xsl:variable name="args" select="if (exists($sides)) then () else eo:arguments($deferred) ! ('new Bind(&quot;' || eo:literal(eo:unveiled(@attr)) || '&quot;, ' || eo:bound(., 'The argument ' || @attr || ' of the ' || name($deferred) || ' symbol ' || $deferred/@symbol || ' of the entry ' || $number) || ')')"/>
    <xsl:variable name="object" as="xs:string">
      <xsl:choose>
        <xsl:when test="exists($sides)">
          <xsl:sequence select="eo:forked(($sides, eo:arguments($deferred)), $subject)"/>
        </xsl:when>
        <xsl:when test="$meta and not(contains($raw, '.')) and eo:path($raw) = '' and exists(eo:record($raw)) and empty(eo:record($raw)/(@of | @λ)) and empty(eo:prototype(eo:record($raw)))">
          <xsl:sequence select="eo:taint(concat($subject, ' copies the formation ', $of, ', which no object of the world declares'))"/>
        </xsl:when>
        <xsl:when test="$meta">
          <xsl:sequence select="eo:dispatched($raw, $subject)"/>
        </xsl:when>
        <xsl:when test="empty($names)">
          <xsl:sequence select="eo:taint(concat($subject, ' copies ', $of, ', which is not inside ', $locator))"/>
        </xsl:when>
        <xsl:when test="$names[1] = ('φ', 'body🌵')">
          <xsl:sequence select="eo:taint(concat($subject, ' copies ', $of, ', which the atom replaces'))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="string-join(('this.take(&quot;ρ&quot;)', $names ! eo:take(eo:spelled(.))), '.')"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:variable name="applied" select="if (exists($sides) or ($meta and empty($args))) then $object else concat('new PhApplication(', string-join(($object, $args), ', '), ')')"/>
    <xsl:sequence select="string-join(($applied, tokenize(replace(string($deferred/@dispatch), '(^|\.)φ(\.φ)*$', ''), '\.')[. != ''] ! eo:take(eo:spelled(.))), '.')"/>
  </xsl:function>
  <!--
  The Java of a symbol as an object a copy takes: a void and a copy as they
  are, anything else wrapped back into an object.
  -->
  <xsl:function name="eo:argument" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (map:contains($eo:voids, $symbol)) then eo:object($symbol) else eo:value($symbol, 'Phi')"/>
  </xsl:function>
  <!--
  The Java of a symbol as an argument a copy takes: a void as it is, since
  taking it computes nothing, and anything else built only when the copy
  reads it.
  -->
  <xsl:function name="eo:passed" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="if (map:contains($eo:voids, $symbol)) then eo:object($symbol) else eo:lazy($symbol, eo:argument($symbol))"/>
  </xsl:function>
  <!-- The λ a minted symbol was minted by. -->
  <xsl:function name="eo:lambda" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:sequence select="string(eo:firing(key('eo:minted', $symbol, $eo:doc)[1])/@λ)"/>
  </xsl:function>
  <!--
  The name of a void the way a Bind takes it. The runtime puts the void mark
  in front of the name itself, so the mark the parser gave the name comes off.
  -->
  <xsl:function name="eo:unveiled" as="xs:string">
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="replace($name, '^v🌵', '')"/>
  </xsl:function>
  <!--
  The Java of the object a symbol the λ of a stub minted stands for the
  dataization of: the formation of the stub, reached from the root of the
  universe, or taken off its "ρ" when the stub dataized one, with every
  void of it bound to the operand the stub dataized for it. An operand is
  wrapped back into the carrier the stub names for it, the way the planting
  wraps a void, so that the body of the formation dispatches on it as it
  would on a literal, and the call computes the same bytes whether that
  formation became an atom or stayed in EO.
  -->
  <xsl:function name="eo:stubbed" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="stub" select="$eo:stubs(eo:lambda($symbol))"/>
    <xsl:variable name="takes" select="$stub[position() gt 1]"/>
    <xsl:variable name="operands" select="eo:operands($symbol)"/>
    <xsl:if test="count($operands) != count($takes)">
      <xsl:sequence select="eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' has ', count($operands), ' operands, while ', eo:lambda($symbol), ' takes ', count($takes)))"/>
    </xsl:if>
    <xsl:variable name="held" select="starts-with($takes[1], 'ρ:')"/>
    <xsl:variable name="object" select="if ($held) then concat(eo:wrapped($operands[1], substring-after($takes[1], ':')), '.take(&quot;', eo:literal(tokenize($stub[1], '\.')[last()]), '&quot;)') else eo:global($stub[1])"/>
    <xsl:variable name="binds" select="for $i in (if ($held) then 2 else 1) to count($takes) return concat('new Bind(&quot;', eo:literal(eo:unveiled(substring-before($takes[$i], ':'))), '&quot;, ', eo:lazy($operands[$i], eo:wrapped($operands[$i], substring-after($takes[$i], ':'))), ')')"/>
    <xsl:sequence select="if (empty($binds)) then $object else concat('new PhApplication(', string-join(($object, $binds), ', '), ')')"/>
  </xsl:function>
  <!--
  The Java of an argument of a call, built only when the object of the call
  reads it, because EO computes an argument only then, and an object such as
  "false.and" never reads its own. A constant costs nothing to build and stays
  as it is.
  -->
  <xsl:function name="eo:lazy" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="java" as="xs:string"/>
    <xsl:sequence select="if (eo:constant($token)) then $java else concat('new PhLazy(() -&gt; ', $java, ')')"/>
  </xsl:function>
  <!-- The Java of a token as the object of a carrier, the way "Data.ToPhi" and the library make one of data. -->
  <xsl:function name="eo:wrapped" as="xs:string">
    <xsl:param name="token" as="xs:string"/>
    <xsl:param name="carrier" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$carrier = 'number'">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($token, 'double'), ')')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bool'">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:value($token, 'boolean'), ')')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'bytes'">
        <xsl:sequence select="eo:value($token, 'Phi')"/>
      </xsl:when>
      <xsl:when test="$carrier = 'string'">
        <xsl:sequence select="concat('new PhApplication(', eo:global('Φ.string'), ', &quot;φ&quot;, ', eo:value($token, 'Phi'), ')')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The operand ', $token, ' of the entry ', $number, ' is wrapped as a ', $carrier, ', which is no carrier'))"/>
      </xsl:otherwise>
    </xsl:choose>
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
  <xsl:function name="eo:literal-of" as="xs:string">
    <xsl:param name="bytes" as="xs:string"/>
    <xsl:param name="want" as="xs:string"/>
    <xsl:variable name="octets" select="tokenize($bytes, '-')[. != '']"/>
    <xsl:choose>
      <xsl:when test="not(matches($bytes, '^(--|([0-9A-Fa-f]{2}-)+|[0-9A-Fa-f]{2}(-[0-9A-Fa-f]{2})+)$'))">
        <xsl:sequence select="eo:taint(concat('The constant ', $bytes, ' of the entry ', $number, ' is not bytes'))"/>
      </xsl:when>
      <xsl:when test="$want = 'Phi'">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:literal-of($bytes, 'byte[]'), ')')"/>
      </xsl:when>
      <xsl:when test="$want = 'double' and count($octets) = 8">
        <xsl:variable name="number" select="string(key('eo:number', upper-case($bytes), $eo:doc)[1]/@number)"/>
        <xsl:sequence select="if (matches($number, '^-?[0-9]+\.[0-9]+(e-?[0-9]+)?$')) then $number || 'd' else 'Double.longBitsToDouble(0x' || upper-case(string-join($octets, '')) || 'L)'"/>
      </xsl:when>
      <xsl:when test="$want = 'boolean' and upper-case($bytes) = ('FF-', '00-')">
        <xsl:sequence select="if (upper-case($bytes) = 'FF-') then 'true' else 'false'"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]' and empty($octets)">
        <xsl:sequence select="'new byte[0]'"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]' and count($octets) gt $eo:inline">
        <xsl:sequence select="'String.join(&quot;&quot;, ' || string-join((0 to (count($octets) - 1) idiv $eo:chunk) ! ('&quot;' || string-join(subsequence($octets, . * $eo:chunk + 1, $eo:chunk) ! eo:java-char(.), '') || '&quot;'), ', ') || ').getBytes(java.nio.charset.StandardCharsets.ISO_8859_1)'"/>
      </xsl:when>
      <xsl:when test="$want = 'byte[]'">
        <xsl:sequence select="concat('new byte[] {', string-join($octets ! concat('(byte) 0x', upper-case(.)), ', '), '}')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The constant ', $bytes, ' of the entry ', $number, ' is no ', $want))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The Java of a value of one type, read as a value of another one. A
  double read as an object becomes the object of its eight bytes, not a
  number, since a symbol stands for the bytes an object dataizes to.
  -->
  <xsl:function name="eo:cast" as="xs:string">
    <xsl:param name="java" as="xs:string"/>
    <xsl:param name="from" as="xs:string"/>
    <xsl:param name="to" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$from = $to">
        <xsl:sequence select="$java"/>
      </xsl:when>
      <xsl:when test="$to = 'Phi' and $from = ('double', 'boolean')">
        <xsl:sequence select="concat('new Data.ToPhi(', eo:cast($java, $from, 'byte[]'), ')')"/>
      </xsl:when>
      <xsl:when test="$to = 'Phi'">
        <xsl:sequence select="concat('new Data.ToPhi(', $java, ')')"/>
      </xsl:when>
      <xsl:when test="$from = 'Phi'">
        <xsl:sequence select="concat('new Dataized(', $java, ').', map {'byte[]': 'take()', 'double': 'asNumber()', 'boolean': 'asBool()'}($to))"/>
      </xsl:when>
      <xsl:when test="$from = 'boolean' and $to = 'double'">
        <xsl:sequence select="eo:cast(eo:cast($java, $from, 'byte[]'), 'byte[]', $to)"/>
      </xsl:when>
      <xsl:when test="$from = 'byte[]' and $to = 'double'">
        <xsl:sequence select="concat('new BytesOf(', $java, ').asNumber()')"/>
      </xsl:when>
      <xsl:when test="$from = 'double' and $to = 'byte[]'">
        <xsl:sequence select="concat('java.nio.ByteBuffer.allocate(8).putDouble(', $java, ').array()')"/>
      </xsl:when>
      <xsl:when test="$from = 'boolean' and $to = 'byte[]'">
        <xsl:sequence select="concat('new byte[] {(byte) (', $java, ' ? 0xFF : 0x00)}')"/>
      </xsl:when>
      <xsl:when test="$from = 'byte[]' and $to = 'boolean'">
        <xsl:sequence select="concat($java, '[0] == -1')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The ', $from, ' ', $java, ' of the entry ', $number, ' is read as a ', $to))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  What stands at one place of the tree of ifs: the if of the fork there,
  with the blocks of its two sides inside, or the end of the flow there.
  -->
  <xsl:function name="eo:block" as="xs:string">
    <xsl:param name="place" as="xs:string*"/>
    <xsl:param name="depth" as="xs:integer"/>
    <xsl:variable name="key" select="eo:place($place)"/>
    <xsl:variable name="indent" select="string-join((1 to $depth) ! '    ', '')"/>
    <xsl:choose>
      <xsl:when test="map:contains($eo:nodes, $key)">
        <xsl:variable name="condition" select="$eo:nodes($key)"/>
        <xsl:sequence select="concat($indent, 'if (', eo:value($condition, 'boolean'), ') {&#10;', eo:block(($place, $condition || '+'), $depth + 1), $indent, '} else {&#10;', eo:block(($place, $condition || '-'), $depth + 1), $indent, '}&#10;')"/>
      </xsl:when>
      <xsl:when test="map:contains($eo:leaves, $key)">
        <xsl:sequence select="eo:ending($eo:leaves($key), $depth)"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="eo:taint(concat('The entry ', $number, ' has no flow that ends ', eo:at($key), ' and no fork there'))"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>
  <!--
  The private method that computes a symbol, which runs only when a reader
  calls it, so that a symbol only one side of an if reads is computed on
  that side alone. A joined symbol asks its condition and computes the
  branch of the side it takes, and nothing of the other side. A symbol the
  λ of a stub minted dataizes the object of the stub, unless the table of
  operations spells that λ, a symbol of a field of
  a record reads that field off the record its method takes, and a symbol
  any other λ minted is the operation of that λ over its operands.
  The method keeps what it computed in a field of the same name, so that
  every later reader gets it without computing it again, the way "AtOnce"
  keeps an attribute of an object of the program. A double is kept in a
  field of the class "Double", which holds nothing until the method first
  runs. A method that takes a record keeps nothing, since every record it
  is given makes its own.
  -->
  <xsl:function name="eo:method" as="xs:string">
    <xsl:param name="symbol" as="xs:string"/>
    <xsl:variable name="type" select="eo:type($symbol)"/>
    <xsl:variable name="joined" select="key('eo:joined', $symbol, $eo:doc)[1]"/>
    <xsl:variable name="body">
      <xsl:choose>
        <xsl:when test="map:contains($eo:voids, $symbol)">
          <xsl:sequence select="concat('        return new Dataized(', eo:object($symbol), ').take();&#10;')"/>
        </xsl:when>
        <xsl:when test="exists($joined)">
          <xsl:sequence select="concat('        if (', eo:value(eo:condition($joined), 'boolean'), ') {&#10;', '            ', eo:side($joined, 'left', $type), '&#10;', '        } else {&#10;', '            ', eo:side($joined, 'right', $type), '&#10;', '        }&#10;')"/>
        </xsl:when>
        <xsl:when test="exists(key('eo:deferred', $symbol, $eo:doc))">
          <xsl:sequence select="concat('        return ', eo:copied(key('eo:deferred', $symbol, $eo:doc)[1]), ';&#10;')"/>
        </xsl:when>
        <xsl:when test="exists(eo:callable-firing($symbol))">
          <xsl:sequence select="'        return ' || eo:callable-application(eo:callable-record($symbol), 'The application for ' || $symbol) || ';&#10;'"/>
        </xsl:when>
        <xsl:when test="map:contains($eo:stubs, eo:lambda($symbol)) and empty(eo:op($symbol))">
          <xsl:sequence select="concat('        return new Dataized(', eo:stubbed($symbol), ').take();&#10;')"/>
        </xsl:when>
        <xsl:when test="exists(eo:recorded($symbol))">
          <xsl:sequence select="concat('        return new Dataized(', eo:params($symbol), '.take(&quot;', eo:literal(eo:field($symbol)), '&quot;)).take();&#10;')"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:variable name="op" select="eo:operation($symbol)"/>
          <xsl:variable name="wants" select="eo:wants($symbol)"/>
          <xsl:variable name="operands" select="eo:operands($symbol)"/>
          <xsl:variable name="bound" as="xs:string" select="if (exists($op/@fallback)) then eo:bound-fallback($symbol, string($op/@fallback)) else ''"/>
          <xsl:variable name="bytes" as="xs:string" select="if ($bound = '') then '' else eo:bytes-of($bound)"/>
          <xsl:variable name="held" as="xs:integer*" select="if ($bound = '') then (for $i in 1 to count($wants) return (if (eo:constant($operands[$i]) and count(tokenize(string($op), '⟨' || $i || '⟩')) gt 2) then $i else ())) else ()"/>
          <xsl:sequence select="if (not(exists($op/@fallback)) or $bound = '') then concat(string-join(for $i in $held return ('        final ' || $wants[$i] || ' ' || eo:held(eo:name($symbol), $i) || ' = ' || eo:value($operands[$i], $wants[$i]) || ';&#10;'), ''), '        return ', eo:cast(eo:raw-bits(eo:round-trip(eo:filled($symbol, $held))), eo:computing($symbol), $type), ';&#10;') else if (matches($bytes, '^(--|[0-9A-F]{2}-|[0-9A-F]{2}(-[0-9A-F]{2})+)$')) then eo:guarded($symbol, $op, $wants, $operands, $bytes, $type) else eo:taint(concat('The symbol ', $symbol, ' of the entry ', $number, ' cannot take the ', string($op/@fallback), ' its caller binds, since no record of the protocol gives the bytes it gives'))"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:variable name="name" select="eo:name($symbol)"/>
    <xsl:variable name="params" select="eo:params($symbol)"/>
    <xsl:choose>
      <xsl:when test="empty($params)">
        <xsl:sequence select="concat('    private ', (map {'double': 'Double', 'boolean': 'Boolean'}($type), $type)[1], ' ', $name, ';&#10;&#10;', '    private ', $type, ' ', $name, '() {&#10;', '        if (this.', $name, ' != null) {&#10;', '            return this.', $name, ';&#10;', '        }&#10;', replace(string($body), '(^|&#10;)( +)return ', '$1$2return this.' || $name || ' = '), '    }&#10;')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="concat('    private ', $type, ' ', $name, '(', string-join($params ! ('final Phi ' || .), ', '), ') {&#10;', $body, '    }&#10;')"/>
      </xsl:otherwise>
    </xsl:choose>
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
