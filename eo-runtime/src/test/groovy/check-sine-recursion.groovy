/**
 * SPDX-FileCopyrightText: Copyright (c) 2016-2026 Objectionary.com
 * SPDX-License-Identifier: MIT
 */

File lowering = new File(basedir, 'target/eo').listFiles().find { File dir ->
    dir.name.endsWith('-lowering')
}
if (!lowering) {
    return
}
File atoms = lowering.listFiles().find { File dir -> dir.name.endsWith('-atoms') }
if (!atoms) {
    return
}
List<File> helpers = new File(atoms, 'org/eolang').listFiles().findAll { File file ->
    file.name.startsWith('EOnumber$EOsine$EOa$') && file.name.endsWith('$EOφ.java')
}
assert helpers.size() == 2
helpers.each { helper ->
    String java = helper.getText('UTF-8')
    assert java.readLines().any { String line ->
        line.contains(' number(') && line.contains(' + 1.0d)')
    }
    assert !java.contains(' + 1.0d + 1.0d')
    assert java.count(' > 15.0d') == 2
    assert !java.contains('Ready')
    assert !java.contains('.take("plus")')
    assert !java.contains('Math.floor')
}
List<String> sine = new File(atoms, 'org/eolang/EOnumber$EOsine$EOφ.java').readLines('UTF-8')
List<String> captures = helpers.collectMany { File helper ->
    String call = (helper.name - '.java') + '.number('
    List<String> calls = sine.findAll { String line -> line.contains(call) }
    assert !calls.empty
    calls.collect { String line ->
        line.substring(line.indexOf(call) + call.length()).split(',').first()
    }
}
assert sine.every { String line -> !line.contains(' > 15.0d') }
assert captures.toSet().size() == 1
assert sine.any { String line -> line.trim().startsWith("final double ${captures.first()} = ") }
assert sine.count { String line -> line.contains(' double number(') } == 1
assert sine.count { String line -> line.contains(' * 1.34217729e8d') } == 1
