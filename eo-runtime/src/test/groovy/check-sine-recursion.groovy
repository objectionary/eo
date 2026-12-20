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
List<File> helpers = new File(atoms, 'org/eolang').listFiles().findAll { File file ->
    file.name.startsWith('EOnumber$EOsine$EOa$') && file.name.endsWith('$EOφ.java')
}
assert helpers.size() == 2
helpers.each { helper ->
    String java = helper.getText('UTF-8')
    assert java.readLines().any { String line ->
        line.contains('new Level(') && line.count(' + 1.0d') == 3
    }
    assert !java.contains('.take("plus")')
}
String sine = new File(atoms, 'org/eolang/EOnumber$EOsine$EOφ.java').getText('UTF-8')
List<String> captures = helpers.collect { File helper ->
    String call = (helper.name - '.java') + '.number(() -> '
    String line = sine.readLines().find { String statement ->
        statement.contains('final double ') && statement.contains(call)
    }
    line?.substring(line.indexOf(call) + call.length())?.split(',')?.first()
}
assert captures.every() && captures.toSet().size() == 1
