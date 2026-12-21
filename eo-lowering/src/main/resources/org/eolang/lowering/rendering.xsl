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
  <xsl:include href="/org/eolang/lowering/_protocol.xsl"/>
  <xsl:include href="/org/eolang/lowering/_flows.xsl"/>
  <xsl:include href="/org/eolang/lowering/_applications.xsl"/>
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
