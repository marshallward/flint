import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest

from corpus import lfortran_cases, semantic_counts


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class StationTests(unittest.TestCase):
    root = Path(__file__).resolve().parents[1] / 'corpus/stations'

    def test_station_calls(self):
        calls = subprocess.check_output([os.environ['FLINT_NATIVE'], 'calls', 'report', self.root], text=True)
        self.assertIn('readings::daily_mean', calls)
        self.assertIn('network::compare_neighbor', calls)

    def test_station_assignments(self):
        output = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--assignments', self.root])
        rows = list(map(json.loads, output.splitlines()))
        self.assertCountEqual([Path(r['path']).name for r in rows],
                              ['network.f90'] * 3 + ['readings.f90'] + ['report.f90'] * 2)
        self.assertEqual({r['status'] for r in rows}, {'valid'})

    def test_neighbor_dependencies(self):
        output = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--dependencies', '--json',
                                          self.root / 'network.f90'])
        rows = list(map(json.loads, output.splitlines()))
        syncs = [r for r in rows if r['kind'] == 'sync-images']
        self.assertEqual(len(syncs), 2)
        self.assertTrue(all('all_images_token' in r for r in syncs))
        remote, = [r for r in rows if any('image_token' in a for a in r['accesses'])]
        names = {a['token']: a['name'] for a in remote['accesses']}
        self.assertCountEqual([(names[d['from']], names[d['to']], d['kind']) for d in remote['dependencies']],
                              [('published', 'difference', 'value'), ('neighbor', 'difference', 'selector'),
                               ('local', 'difference', 'value')])


class CorpusTests(unittest.TestCase):
    def test_lfortran_source_forms(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'CMakeLists.txt').write_text('''RUN(NAME free EXTRA_ARGS --fixed-form=false)
RUN(NAME legacy EXTRA_ARGS --fixed-form EXTRAFILES other.f90 stub.c)
RUN(NAME wide EXTRA_ARGS
    --fixed-form --fixed-line-length=132)
RUN(NAME unlimited EXTRA_ARGS --cpp --fixed-form --fixed-line-length=none)
''')
            for name in ('template_one', 'infer_walrus_loop', 'infer_walrus_loop_oracle'):
                (root / (name + '.f90')).touch()
            cases = dict(lfortran_cases(root))
            free = cases['lfortran']
            self.assertNotIn(root / 'free.f90', free)
            self.assertNotIn(root / 'infer_walrus_loop_oracle.f90', free)
            for name in ('template_one', 'infer_walrus_loop', 'legacy', 'other', 'wide', 'unlimited'):
                self.assertIn(root / (name + '.f90'), free)
            self.assertEqual(cases['lfortran/fixed-72'][-2:], [root / 'legacy.f90', root / 'other.f90'])
            self.assertIn('132', cases['lfortran/fixed-132'])
            self.assertIn('--cpp', cases['lfortran/fixed-0-cpp'])
            self.assertIn('0', cases['lfortran/fixed-0-cpp'])

    def test_semantic_coverage_counts(self):
        # A nested reference counts toward binding coverage, but only the
        # expression root contributes to category and rank coverage.
        records = [
            {'path': 'x', 'line': 1, 'kind': 'assignment', 'expression_coverage': 'complete',
             'expressions': [
                 {'role': 'rhs', 'parse': 'complete', 'first': 9, 'tokens': ['x', '%', 'F', '(', ')'],
                  'tree': {'root': 2, 'nodes': [
                      {'kind': 'name', 'first': 9},
                      {'kind': 'component', 'children': [1, 3], 'type': {'category': 'unknown', 'rank': 0}},
                      {'kind': 'reference', 'binding': 'unresolved', 'first': 11, 'children': [4]},
                      {'kind': 'name', 'first': 11, 'token': 11}]}},
                 {'role': 'condition', 'parse': 'complete',
                  'tree': {'root': 1, 'nodes': [{'kind': 'name', 'type': {'category': 'logical'}}]}}]},
            {'path': 'x', 'line': 2, 'kind': 'call', 'expression_coverage': 'partial',
             'expressions': [{'role': 'argument', 'parse': 'depth_limit'}]},
            {'path': 'y', 'line': 1, 'kind': 'include', 'expression_coverage': 'unsupported', 'expressions': []},
        ]
        report = semantic_counts(iter(records))
        self.assertEqual(report['files'], 2)
        self.assertEqual(report['statements'], {'complete': 1, 'partial': 1, 'unsupported': 1})
        self.assertEqual(report['regions'], {'complete': 2, 'depth_limit': 1})
        self.assertEqual(report['categories'], {'unknown': 1, 'logical': 1})
        self.assertEqual(report['missing_rank'], {'logical': 1})
        self.assertEqual(report['missing_kind_value'], {'logical': 1})
        self.assertEqual(report['references'], {'unresolved': 1})
        self.assertEqual(report['unknown_roots'], {'component': 1})
        self.assertEqual(report['top_component'], {'f': 1})
        self.assertEqual(report['top_containing_unresolved'], {'f': 1})
        self.assertEqual(report['examples']['parse:argument'], ['x', 2])
