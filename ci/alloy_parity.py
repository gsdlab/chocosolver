"""Exercise packaged Alloy Java-parity workflows through clafersg without Haskell clafer or claferIG."""
import json
import re
from retirement import require

LEGACY_XML = ('<alloy><instance><sig label="Int" ID="0"/>'
              '<sig label="this/A" ID="1"><atom label="A$0"/></sig></instance></alloy>')


def temporal_xml():
    states = []
    for present in (False, True):
        relation = '<tuple><atom label="root$0"/><atom label="A$0"/></tuple>' if present else ''
        states.append('<instance tracelength="2" looplength="1"><sig label="Int" ID="0"/>'
                      '<sig label="this/root" ID="1"><atom label="root$0"/></sig>'
                      '<sig label="this/A" ID="2"><atom label="A$0"/></sig>'
                      '<field label="r_A" ID="3" parentID="1">' + relation
                      + '<types><type ID="1"/><type ID="2"/></types></field></instance>')
    return '<alloy>' + ''.join(states) + '</alloy>'


def solutions(output):
    return [json.loads(line) for line in output.splitlines() if line.startswith('{')]


def verify(suite):
    # Counting complete witnesses detects duplicate/hidden-atom instances as well as missing ones.
    run, _ = suite.run('alloy-static-enumeration', 'clafersg',
                       ['--backend', 'alloy', '--file', 'model.cfr', '--scope', '2', '--json'],
                       files={'model.cfr': 'A *\n'}, contains=('Generated 3 instance(s)',))
    witnesses = solutions(run.stdout)
    require(sorted(len(w['elements']) for w in witnesses) == [0, 1, 2], 'Static Alloy lost or duplicated a cardinality')
    require(all('states' not in w for w in witnesses), 'Static Alloy emitted temporal traces')

    suite.run('alloy-static-assertions', 'clafersg',
              ['--backend', 'alloy', '--file', 'model.cfr', '-v', '--json'],
              files={'model.cfr': 'A ?\nassert [ some A ]\nassert [ #A <= 1 ]\n'},
              contains=('Counterexample of:', 'No counterexample:', '"elements"'))
    suite.run('alloy-static-unsat', 'clafersg', ['--backend', 'alloy', '--file', 'model.cfr', '-n', '1'],
              files={'model.cfr': 'A\n[ no A ]\n'}, contains=('Generated 0 instance(s)',))

    # The sibling scope file overrides the default even when run outside the model's directory.
    model = 'models with spaces/model & example.cfr'
    inputs = {model: 'A *\n[ #A = 2 ]\n', model + '-scope': '[{"lpqName":"A","scope":2}]'}
    for mode, extension in (('json', 'data'), ('dot', 'dot'), ('text', 'data')):
        args = ['--backend', 'alloy', '--file', model, '--all', '--savedir', 'saved outputs', '-n', '1']
        if mode != 'text': args += ['--' + mode]
        _, work = suite.run('alloy-batch-' + mode, 'clafersg', args, files=inputs)
        saved = list((work / 'saved outputs').rglob('*.' + extension))
        require(len(saved) == 1, 'Batch export did not respect -n/--savedir for ' + mode)
        text = saved[0].read_text(encoding='utf-8')
        if mode == 'json': require(len(json.loads(text)['elements']) == 2, 'Batch export ignored the sibling scope file')
        elif mode == 'dot': require('digraph' in text and 'A' in text, 'Invalid batch DOT witness')
        else: require('A$2' in text, 'Text export lost an instance')
        require(not (work / (model + '.1.' + extension)).exists(), 'Export escaped --savedir')

    # The imported declaration supplies enough inferred scope only with the command-line override.
    suite.run('alloy-compiler-options', 'clafersg',
              ['--backend', 'alloy', '--file', 'model.cfr', '--ss=simple', '-l', '-f', '-c', '--json', '-n', '1'],
              files={'model.cfr': '//# OPTIONS --import=library.cfr --ss=none\n[ #A = 3 ]\n',
                     'library.cfr': '//# OPTIONS --ss=none\nA 3\n  B\n'}, contains=('A$3', '"ident":"B"', 'Generated 1 instance(s)'))
    run, _ = suite.run('alloy-flatten-options', 'clafersg',
                       ['--backend', 'alloy', '--file', 'model.cfr', '-i', '--json', '-n', '1'],
                       files={'model.cfr': 'abstract Base\n  child ?\n  [some child]\nA : Base\nB : Base\n'},
                       contains=('Generated 1 instance(s)',))
    flattened = solutions(run.stdout)
    require(len(flattened) == 1 and flattened[0].get('formatVersion') == 2,
            'Flattened Alloy must emit one JSON v2 witness')
    parents = {element['ident']: element for element in flattened[0]['elements']}
    require(len(flattened[0]['elements']) == 2 and set(parents) == {'A', 'B'},
            'Flattened Alloy lost or duplicated concrete parents')
    for name, declaration in (('A', 'child__2'), ('B', 'child__3')):
        parent = parents[name]
        require(parent['uid'] == name and parent['declarationUid'] == name,
                'Flattened parent lost its presentation or declaration identity')
        children = parent['elements']
        require(len(children) == 1 and children[0]['ident'] == 'child',
                'Flattened Alloy lost the required inherited child of ' + name)
        require(children[0]['uid'] == name + '__child' and children[0]['declarationUid'] == declaration,
                'Flattened child confused presentation identity with declaration identity for ' + name)
    suite.run('alloy-integer-options', 'clafersg',
              ['--backend', 'alloy', '--file', 'model.cfr', '--bitwidth', '5', '--maxint', '20', '--json', '-n', '1'],
              files={'model.cfr': 'value -> integer = 20\n'}, contains=('"value":20', 'Generated 1 instance(s)'))
    repl, work = suite.run('alloy-scope-reload', 'clafersg',
                          ['--backend', 'alloy', '--file', model, '--repl', '--ss=simple', '-l'],
                          files={model: 'A 2\n  B\n[ #B = 1 ]\n'},
                          source='S 3\ns A 2\nsaveScopes\nr\nn\nq\n',
                          contains=('Global scope set to 3', 'Scope of A (A) changed to 2', 'Scopes saved', '=== Instance'))
    repl_output = repl.stdout + repl.stderr
    require('Unhandled command' not in repl_output and 'Unknown command' not in repl_output,
            'Scope/reload REPL rejected a command\n' + repl_output)
    after_reload = repl.stdout.split('Scopes saved', 1)[1]
    require('=== Instance' in after_reload and re.search(r'(?m)^B(?:\$\d+)?\b', after_reload),
            'Reload lost the compiler options\n' + after_reload)
    require((work / (model + '-scope')).is_file(), 'REPL saved scopes outside the model directory')
    trace_repl, _ = suite.run('alloy-trace-options', 'clafersg',
                              ['--backend', 'alloy', '--file', 'model.cfr', '--tl=2', '--repl'],
                              files={'model.cfr': 'A ?\n[ initially no A ]\n[ X some A ]\n'},
                              source='tl 2\nr\nn\nfork 1\nq\n',
                              contains=('=== Trace', '--- State 1 ---', 'maximum trace length is 2'))
    trace_output = trace_repl.stdout + trace_repl.stderr
    require('Unhandled command' not in trace_output and 'Unknown command' not in trace_output,
            'Trace REPL rejected a command\n' + trace_output)

    # Independent saved XML, with an intentionally contradicted source constraint: import decodes,
    # it must not silently solve the current model instead of displaying the saved witness.
    for alias, mode in (('--alloy-solution', 'json'), ('--alloysolution', 'dot'), ('--alloysolution', 'text')):
        args = ['--file', 'model.cfr', alias, 'saved.xml', '--output', 'result.txt']
        if mode != 'text': args += ['--' + mode]
        _, work = suite.run('alloy-xml-' + mode, 'clafersg', args,
                            files={'model.cfr': '//# OPTIONS --import=library.cfr\n[ no A ]\n',
                                   'library.cfr': 'A\n', 'saved.xml': LEGACY_XML})
        value = (work / 'result.txt').read_text(encoding='utf-8')
        if mode == 'json': require(len(json.loads(value)['elements']) == 1, 'XML import replaced the saved witness')
        elif mode == 'dot': require('digraph' in value, 'XML import lost DOT output')
        else: require(value.strip() == 'A', 'XML import lost the source name')
    run, _ = suite.run('alloy-xml-temporal', 'clafersg',
                       ['--file', 'model.cfr', '--alloy-solution', 'saved.xml', '--json'],
                       files={'model.cfr': 'A ?\n[ X some A ]\n', 'saved.xml': temporal_xml()})
    trace = json.loads(run.stdout)
    require(len(trace['states']) == 2 and not trace['states'][0]['elements']
            and len(trace['states'][1]['elements']) == 1, 'XML import lost trace state membership')
    require(trace['loop'] == 1, 'XML import lost the loop state')

    for label, xml, extra in (('malformed', '<alloy/>', []), ('incompatible', LEGACY_XML, ['--repl'])):
        _, work = suite.run('alloy-xml-reject-' + label, 'clafersg',
                            ['--file', 'model.cfr', '--alloysolution', 'saved.xml', '--output', 'keep.json', *extra],
                            files={'model.cfr': 'A\n', 'saved.xml': xml, 'keep.json': 'previous output\n'}, code=1)
        require((work / 'keep.json').read_text(encoding='utf-8') == 'previous output\n', 'Failed XML import overwrote output')
    require(not suite.attempts.exists(), 'Packaged Alloy parity coverage invoked a blocked Haskell executable')
