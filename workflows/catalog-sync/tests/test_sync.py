"""Real filesystem/Git integration tests; schemas/catalogs are controlled fixtures."""
import copy
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch
from urllib.error import HTTPError

import yaml

HERE = Path(__file__).resolve().parents[1]
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))
import sync
import plan
spec = importlib.util.spec_from_file_location('catalog_git_commit', HERE / 'commit.py')
commit = importlib.util.module_from_spec(spec)
spec.loader.exec_module(commit)

SCHEMA = {'$schema': 'https://json-schema.org/draft/2019-09/schema',
          '$id': 'https://example.org/test-catalog', 'version': '0.1.0',
          'type': 'object', 'additionalProperties': False,
          'properties': {'schema_version': {'type': 'string'},
                         'records': {'type': 'array', 'items': {'type': 'object',
                                      'properties': {'id': {'type': 'string'}},
                                      'required': ['id']}}},
          'required': ['schema_version', 'records']}
CATALOG = {'schema_version': '0.1.0', 'records': [{'id': 'source-record'}]}


def command(*args, cwd=None):
    result = subprocess.run(args, cwd=cwd, capture_output=True, text=True)
    if result.returncode:
        raise AssertionError(result.stderr)
    return result.stdout.strip()


def init(repo, bare=False):
    repo.mkdir()
    command('git', 'init', '--quiet', *(['--bare'] if bare else ['-b', 'main']), str(repo))
    if not bare:
        command('git', 'config', 'user.name', 'Catalog Test', cwd=repo)
        command('git', 'config', 'user.email', 'catalog-test@example.invalid', cwd=repo)


class SyncTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix='amadeus-catalog-ci-test-')
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.source = self.root / 'schema-source'
        self.destination = self.root / 'amadeus'
        self.destination.mkdir()
        init(self.source)
        command('git', 'remote', 'add', 'origin', 'https://github.com/NIEHS/amadeus_schema.git', cwd=self.source)
        self.catalog = self.source / 'build/catalog'
        self.write(sync.SCHEMA_FILE, SCHEMA)
        self.write('global_dataset_catalogs/global_catalog.json', CATALOG)
        self.write('global_dataset_catalogs/example.json', CATALOG)
        self.write('validated_catalog_handles/global_catalog.json', CATALOG)
        self.write('catalog_validation.json', {'status': 'UNTRUSTED upstream receipt'})
        self.checkpoint()

    def write(self, name, value):
        path = self.catalog / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(sync.json_bytes(value))

    def checkpoint(self):
        command('git', 'add', '-A', cwd=self.source)
        command('git', 'commit', '--quiet', '--allow-empty', '-m', 'Fixture source snapshot', cwd=self.source)

    def run_sync(self):
        return sync.synchronize(self.source, self.destination)

    def current(self):
        folder = self.destination / sync.DESTINATION
        return {p.relative_to(folder).as_posix(): p.read_bytes() for p in folder.rglob('*') if p.is_file()}

    def test_valid_source_exact_bytes_versions_and_identical_schema_hashes(self):
        result = self.run_sync()
        self.assertTrue(result['changed'])
        published = sync.verify_bundle(self.destination / sync.DESTINATION)
        for name in (sync.SCHEMA_FILE, 'global_dataset_catalogs/example.json',
                     'global_dataset_catalogs/global_catalog.json',
                     'validated_catalog_handles/global_catalog.json'):
            self.assertEqual(published[name], (self.catalog / name).read_bytes())
        manifest = json.loads(published[sync.MANIFEST])
        report = json.loads(published[sync.REPORT])
        self.assertEqual(report['schema_sha256'], manifest['schema_sha256'])
        self.assertEqual(report['schema_sha256'], sync.digest(published[sync.SCHEMA_FILE]))
        self.assertEqual(report['catalogs_validated'], 3)
        self.assertNotIn('catalog_validation.json', published)
        self.assertFalse(self.run_sync()['changed'])

    def test_new_catalog_update_removal_and_rename_replace_complete_inventory(self):
        self.run_sync()
        self.write('global_dataset_catalogs/added.json', CATALOG)
        self.write('global_dataset_catalogs/example.json', CATALOG | {'records': [{'id': 'updated'}]})
        self.checkpoint()
        self.assertTrue(self.run_sync()['changed'])
        before = self.current()
        self.assertIn('global_dataset_catalogs/added.json', before)
        (self.catalog / 'global_dataset_catalogs/example.json').rename(self.catalog / 'global_dataset_catalogs/renamed.json')
        (self.catalog / 'global_dataset_catalogs/added.json').unlink()
        self.checkpoint()
        self.assertTrue(self.run_sync()['changed'])
        after = self.current()
        self.assertNotIn('global_dataset_catalogs/example.json', after)
        self.assertNotIn('global_dataset_catalogs/added.json', after)
        self.assertIn('global_dataset_catalogs/renamed.json', after)

    def test_schema_update_changes_hash_and_revalidates_every_catalog(self):
        self.run_sync()
        previous = self.current()
        revised = copy.deepcopy(SCHEMA)
        revised['version'] = '0.2.0'
        self.write(sync.SCHEMA_FILE, revised)
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'exactly equal'):
            self.run_sync()
        self.assertEqual(self.current(), previous)
        for name in ('global_dataset_catalogs/global_catalog.json', 'global_dataset_catalogs/example.json',
                     'validated_catalog_handles/global_catalog.json'):
            self.write(name, CATALOG | {'schema_version': '0.2.0'})
        self.checkpoint()
        self.run_sync()
        self.assertNotEqual(json.loads(self.current()[sync.REPORT])['schema_sha256'],
                            json.loads(previous[sync.REPORT])['schema_sha256'])

    def test_catalog_schema_violation_does_not_publish(self):
        self.run_sync()
        previous = self.current()
        self.write('global_dataset_catalogs/example.json', CATALOG | {'records': [{'id': 3}]})
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'schema violations'):
            self.run_sync()
        self.assertEqual(previous, self.current())

    def test_malformed_json_duplicate_keys_and_nonfinite_numbers_are_rejected(self):
        for raw in (b'{', b'{"schema_version":"0.1.0","schema_version":"0.1.0"}',
                    b'{"records":NaN}', b'{"records":Infinity}', b'{"records":1e999}', b'\xff'):
            with self.subTest(raw=raw), self.assertRaises(sync.SyncError):
                sync.strict_json(raw, 'test.json')

    def test_duplicate_keys_in_schema_are_rejected_before_publication(self):
        (self.catalog / sync.SCHEMA_FILE).write_bytes(b'{"type":"object","type":"array"}')
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'duplicate JSON key'):
            self.run_sync()
        self.assertFalse((self.destination / sync.DESTINATION).exists())

    def test_invalid_schema_unknown_dialect_and_missing_version_are_rejected(self):
        for change, pattern in [({'type': 123}, 'invalid schema'),
                                ({'$schema': 'https://example.invalid/unknown'}, 'unsupported'),
                                ({'version': None}, 'missing nonempty'),
                                ({'properties': {'schema_version': {'const': 'other'}}}, 'disagree')]:
            with self.subTest(change=change):
                self.write(sync.SCHEMA_FILE, SCHEMA | change)
                self.checkpoint()
                with self.assertRaisesRegex(sync.SyncError, pattern):
                    self.run_sync()

    def test_unused_broken_or_external_schema_reference_is_rejected(self):
        for reference in ('#/$defs/missing', 'https://example.invalid/schema'):
            with self.subTest(reference=reference):
                self.write(sync.SCHEMA_FILE, SCHEMA | {'$defs': {'unused': {'$ref': reference}}})
                self.checkpoint()
                with self.assertRaisesRegex(sync.SyncError, 'reference'):
                    self.run_sync()

    def test_json_ref_inside_instance_const_is_not_executed_as_schema_reference(self):
        schema = copy.deepcopy(SCHEMA)
        schema['properties']['metadata'] = {'const': {'$ref': 'https://example.invalid/data-only'}}
        self.write(sync.SCHEMA_FILE, schema)
        self.write('global_dataset_catalogs/example.json', CATALOG | {'metadata': {'$ref': 'https://example.invalid/data-only'}})
        self.checkpoint()
        self.assertTrue(self.run_sync()['changed'])

    def test_wrong_source_repo_or_missing_source_schema_never_uses_amadeus_catalogs(self):
        self.write(sync.SCHEMA_FILE, SCHEMA)
        local = self.destination / 'global_dataset_catalogs'
        local.mkdir()
        (local / 'global_catalog.json').write_bytes(sync.json_bytes(CATALOG))
        command('git', 'remote', 'set-url', 'origin', 'https://github.com/NIEHS/amadeus.git', cwd=self.source)
        with self.assertRaisesRegex(sync.SyncError, 'Source must be a checkout'):
            self.run_sync()
        command('git', 'remote', 'set-url', 'origin', 'https://github.com/NIEHS/amadeus_schema.git', cwd=self.source)
        (self.catalog / sync.SCHEMA_FILE).unlink()
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'Missing source schema'):
            self.run_sync()

    def test_dirty_or_untracked_source_catalogs_are_not_labeled_as_committed(self):
        self.write('global_dataset_catalogs/example.json', CATALOG | {'records': []})
        with self.assertRaisesRegex(sync.SyncError, 'Uncommitted source artifact'):
            self.run_sync()
        self.checkpoint()
        self.write('global_dataset_catalogs/untracked.json', CATALOG)
        with self.assertRaisesRegex(sync.SyncError, 'inventory differs'):
            self.run_sync()

    def test_source_symlink_rejected_and_default_runtime_snapshot_untouched(self):
        existing = self.destination / 'inst/catalog'
        existing.mkdir(parents=True)
        (existing / 'keep.json').write_text('unchanged')
        self.run_sync()
        self.assertEqual((existing / 'keep.json').read_text(), 'unchanged')
        (self.catalog / 'global_dataset_catalogs/symlink.json').symlink_to(self.catalog / sync.SCHEMA_FILE)
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'symlink'):
            self.run_sync()

    def test_one_bad_catalog_leaves_entire_last_known_good_publication(self):
        self.run_sync()
        previous = self.current()
        (self.catalog / 'global_dataset_catalogs/zzz.json').write_bytes(b'{"bad":')
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'malformed'):
            self.run_sync()
        self.assertEqual(self.current(), previous)

    def test_publication_io_and_atomic_exchange_failures_preserve_last_good(self):
        self.run_sync()
        previous = self.current()
        self.write('global_dataset_catalogs/new.json', CATALOG)
        self.checkpoint()
        with patch.object(sync, 'exchange_directories', side_effect=OSError('simulated atomic exchange failure')):
            with self.assertRaises(OSError):
                self.run_sync()
        self.assertEqual(self.current(), previous)
        files = sync.validate(self.source)
        with patch.object(sync.os, 'fsync', side_effect=OSError('simulated disk full')):
            with self.assertRaises(OSError):
                sync.publish(files, self.destination)
        self.assertEqual(self.current(), previous)

    def test_published_schema_manifest_or_catalog_tampering_is_rejected(self):
        self.run_sync()
        folder = self.destination / sync.DESTINATION
        for name in (sync.SCHEMA_FILE, sync.MANIFEST, 'global_dataset_catalogs/example.json'):
            with self.subTest(name=name):
                old = (folder / name).read_bytes()
                (folder / name).write_bytes(b'{}')
                with self.assertRaises((sync.SyncError, KeyError)):
                    sync.verify_bundle(folder)
                (folder / name).write_bytes(old)

    def test_catalog_version_equality_is_exact_and_not_coerced(self):
        for version in ('0.1', '0.1.0 ', '1.0.0', 0.1, None):
            with self.subTest(version=version):
                self.write('global_dataset_catalogs/example.json', CATALOG | {'schema_version': version})
                self.checkpoint()
                with self.assertRaisesRegex(sync.SyncError, 'exactly equal'):
                    self.run_sync()

    def test_schema_rename_requires_explicit_contract_and_preserves_exact_name(self):
        self.run_sync()
        previous = self.current()
        (self.catalog / sync.SCHEMA_FILE).rename(self.catalog / 'renamed.schema.json')
        self.checkpoint()
        with self.assertRaisesRegex(sync.SyncError, 'Missing source schema'):
            self.run_sync()
        self.assertEqual(self.current(), previous)
        sync.synchronize(self.source, self.destination, schema_file='renamed.schema.json')
        self.assertIn('renamed.schema.json', self.current())
        self.assertNotIn(sync.SCHEMA_FILE, self.current())

    def test_actual_cli_fails_with_diagnostics_and_preserves_last_good(self):
        self.run_sync()
        previous = self.current()
        (self.catalog / 'global_dataset_catalogs/example.json').write_bytes(b'{bad')
        self.checkpoint()
        diagnostics = self.root / 'diagnostics/result.json'
        process = subprocess.run([sys.executable, str(HERE / 'sync.py'),
                                  '--source-checkout', str(self.source),
                                  '--amadeus-checkout', str(self.destination),
                                  '--diagnostics', str(diagnostics)], capture_output=True)
        self.assertEqual(process.returncode, 1)
        result = json.loads(diagnostics.read_bytes())
        self.assertEqual(result['status'], 'FAIL')
        self.assertIn('example.json', result['error'])
        self.assertEqual(result['schema_sha256'], sync.digest((self.catalog / sync.SCHEMA_FILE).read_bytes()))
        self.assertEqual(diagnostics.with_suffix('.schema.json').read_bytes(), (self.catalog / sync.SCHEMA_FILE).read_bytes())
        self.assertEqual(self.current(), previous)

    def test_uppercase_json_extension_is_not_silently_omitted(self):
        self.write('global_dataset_catalogs/added.JSON', CATALOG)
        self.write('global_dataset_catalogs/unicode_é.json', CATALOG)
        self.checkpoint()
        self.run_sync()
        self.assertIn('global_dataset_catalogs/added.JSON', self.current())
        self.assertIn('global_dataset_catalogs/unicode_é.json', self.current())

    def git_destination(self):
        init(self.root / 'remote.git', bare=True)
        command('git', 'init', '--quiet', '-b', 'main', str(self.destination))
        for k, v in [('user.name', 'Catalog Test'), ('user.email', 'catalog-test@example.invalid')]:
            command('git', 'config', k, v, cwd=self.destination)
        command('git', 'remote', 'add', 'origin', str(self.root / 'remote.git'), cwd=self.destination)
        (self.destination / 'README.md').write_text('original')
        command('git', 'add', 'README.md', cwd=self.destination)
        command('git', 'commit', '--quiet', '-m', 'Initial', cwd=self.destination)
        command('git', 'push', '--quiet', 'origin', 'main', cwd=self.destination)
        return self.root / 'remote.git'

    def test_real_git_publication_is_atomic_scoped_and_idempotent(self):
        remote = self.git_destination()
        self.run_sync()
        (self.destination / 'README.md').write_text('unrelated staged user change')
        command('git', 'add', 'README.md', cwd=self.destination)
        index_before = (self.destination / '.git/index').read_bytes()
        result = commit.commit_publication(self.destination, 'main')
        self.assertTrue(result['changed'])
        self.assertEqual((self.destination / '.git/index').read_bytes(), index_before)
        self.assertEqual(command('git', '--git-dir', str(remote), 'show', 'main:README.md'), 'original')
        changes = command('git', '--git-dir', str(remote), 'diff-tree', '--no-commit-id', '--name-only', '-r', 'main').splitlines()
        self.assertTrue(changes)
        self.assertTrue(all(name.startswith('inst/schema-catalog/') for name in changes))
        self.assertFalse(commit.commit_publication(self.destination, 'main')['changed'])

    def test_real_git_push_rejection_preserves_previous_remote_commit(self):
        remote = self.git_destination()
        old = command('git', '--git-dir', str(remote), 'rev-parse', 'main')
        hook = remote / 'hooks/pre-receive'
        hook.write_text('#!/bin/sh\nexit 1\n')
        hook.chmod(0o755)
        self.run_sync()
        with self.assertRaisesRegex(sync.SyncError, 'push rejected'):
            commit.commit_publication(self.destination, 'main', attempts=2)
        self.assertEqual(command('git', '--git-dir', str(remote), 'rev-parse', 'main'), old)


class WorkflowTests(unittest.TestCase):
    def source_script(self):
        data = yaml.load((HERE / 'source-notifier.yaml').read_text(), Loader=yaml.BaseLoader)
        step = data['jobs']['notify']['steps'][0]
        return '\n'.join(step['run'].splitlines()[1:-1])

    def dispatch(self, pull_request=False, token='test-only-token'):
        with tempfile.TemporaryDirectory() as directory:
            event = {'pull_request': {'number': 12, 'base': {'ref': plan.DEFAULT_SOURCE_BRANCH},
                                     'head': {'sha': 'a' * 40}}} if pull_request else {}
            event_path = Path(directory) / 'event.json'
            event_path.write_text(json.dumps(event))
            env = {'GITHUB_EVENT_PATH': str(event_path), 'GITHUB_REPOSITORY': sync.SOURCE_REPOSITORY,
                   'GITHUB_SHA': 'b' * 40, 'GITHUB_REF': 'refs/heads/' + plan.DEFAULT_SOURCE_BRANCH,
                   'PUBLICATION_BRANCH': plan.DEFAULT_SOURCE_BRANCH, 'AMADEUS_CATALOG_DISPATCH_TOKEN': token}
            class Response:
                status = 204
                def __enter__(self): return self
                def __exit__(self, *args): return False
            with patch.dict(os.environ, env), patch('urllib.request.urlopen', return_value=Response()) as transport:
                exec(compile(self.source_script(), 'source-notification-workflow', 'exec'), {})
                request = transport.call_args.args[0]
                self.assertEqual(request.full_url, 'https://api.github.com/repos/NIEHS/amadeus/dispatches')
                self.assertEqual(request.method, 'POST')
                self.assertNotIn(token, request.data.decode())
                body = json.loads(request.data)
                return {'action': body['event_type'], 'client_payload': body['client_payload']}

    def test_actual_source_workflow_dispatch_payload_routes_push_to_publication(self):
        event = self.dispatch()
        result = plan.plan('repository_dispatch', event)
        self.assertEqual(result['publish'], 'true')
        self.assertEqual(result['source_ref'], plan.DEFAULT_SOURCE_BRANCH)

    def test_actual_source_workflow_pr_payload_is_pinned_and_cannot_publish(self):
        event = self.dispatch(pull_request=True)
        result = plan.plan('repository_dispatch', event)
        self.assertEqual(result['publish'], 'false')
        self.assertEqual(result['source_ref'], 'a' * 40)

    def test_missing_cross_repository_token_fails_actionably(self):
        with self.assertRaisesRegex(SystemExit, 'Missing AMADEUS_CATALOG_DISPATCH_TOKEN'):
            self.dispatch(token='')

    def test_wrong_source_dispatch_or_branch_is_rejected(self):
        event = self.dispatch()
        for key, value in [('source_repository', 'NIEHS/amadeus'), ('source_branch', 'unreviewed'), ('source_sha', 'bad')]:
            with self.subTest(key=key):
                altered = copy.deepcopy(event)
                altered['client_payload'][key] = value
                with self.assertRaises(sync.SyncError): plan.plan('repository_dispatch', altered)

    def test_manual_historical_refs_are_validation_only_and_pr_is_read_only(self):
        self.assertEqual(plan.plan('workflow_dispatch', {'inputs': {'source_ref': 'a' * 40}})['publish'], 'false')
        self.assertEqual(plan.plan('pull_request', {})['publish'], 'false')
        self.assertEqual(plan.plan('push', {'ref': 'refs/heads/feature'})['publish'], 'false')
        self.assertEqual(plan.plan('push', {'ref': 'refs/heads/main'})['publish'], 'true')
        with self.assertRaisesRegex(sync.SyncError, 'restricted'):
            plan.plan('workflow_dispatch', {'inputs': {'source_ref': 'a' * 40, 'publish': 'true'}})
        with self.assertRaisesRegex(sync.SyncError, 'Unsafe'):
            plan.plan('workflow_dispatch', {'inputs': {'source_ref': 'main\npublish=true'}})

    def test_workflow_triggers_source_paths_permissions_and_loop_prevention(self):
        workflow = yaml.load((ROOT / '.github/workflows/catalog-sync.yaml').read_text(), Loader=yaml.BaseLoader)
        source = yaml.load((HERE / 'source-notifier.yaml').read_text(), Loader=yaml.BaseLoader)
        self.assertEqual(workflow['on']['repository_dispatch']['types'], [plan.EVENT_TYPE])
        self.assertIn('pull_request', workflow['on'])
        self.assertIn('workflow_dispatch', workflow['on'])
        self.assertTrue(all(not p.startswith('inst/') for p in workflow['on']['push']['paths']))
        self.assertEqual(workflow['permissions']['contents'], 'read')
        self.assertEqual(workflow['jobs']['publish']['permissions']['contents'], 'write')
        self.assertIn("github.event_name != 'pull_request'", workflow['jobs']['publish']['if'])
        self.assertIn('build/catalog/**', source['on']['push']['paths'])
        self.assertIn('pull_request_target', source['on'])
        self.assertNotIn('checkout', str(source['jobs']))
        self.assertEqual(source['on']['push']['branches'], [plan.DEFAULT_SOURCE_BRANCH])


if __name__ == '__main__':
    unittest.main()
