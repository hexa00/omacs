#!/usr/bin/env python3
# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Start one disposable, loopback-only GitLab for the live MR acceptance driver."""

import argparse
from contextlib import contextmanager
from dataclasses import asdict, dataclass
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode
from urllib.request import HTTPRedirectHandler, ProxyHandler, Request, build_opener

HOST = '127.0.0.1'
PREFIX = 'omacs-live-mr-'
TMP = Path('/tmp')
VERSION = '19.6.2'
IMAGE = ('gitlab/gitlab-ce@'
         'sha256:926ff73d53698c1e3724e65a8be5cc980bd18104f87db6d8d461c6f7a84d7bba')
GROUP = 'review-fixture'
AUTHOR = 'review-author'
REVIEWER = 'review-reviewer'
DRAFT_NOTE = 'Pending draft from the GitLab page; do not publish it with this review.'
THREAD_BODY = ('The README still calls this a single-store example even though several stores '
               'use it. Please fix that wording in a separate documentation change.')

# The two regressions are the invoice and stock examples from the protocol probe.
# The rounding error predates the MR, but it affects the newly documented unit-price workflow.
FILES = {
    'README.md': '# Shop calculations\n\nA single-store example with no dependencies.\n',
    'invoice.py': '''\
"""Pricing for a small shop using integer cents."""


def item_total(unit_cents, quantity):
    """Return the subtotal for a uniform line of goods."""
    return unit_cents * quantity


def invoice_total(items, shipping_cents):
    """Total goods and shipping for one invoice."""
    goods = sum(item_total(price, count) for price, count in items)
    return goods + shipping_cents
''',
    'inventory.py': '''\
"""Stock counters for individual products."""


def reserve(stock, requested):
    """Return remaining stock, or raise if stock cannot cover the order."""
    if requested > stock:
        raise ValueError("not enough stock")
    return stock - requested


def replenish(stock, received):
    """Return stock after receiving a delivery."""
    return stock + received
''',
    'catalog.py': '''\
"""Convert catalogue prices to the integer cents used by invoice.py."""


def unit_cents(dollars):
    """Convert a Decimal price with up to two decimal places to exact cents."""
    return int(dollars) * 100
''',
}
FIXES = {
    'invoice.py': ('return goods - shipping_cents', 'return goods + shipping_cents'),
    'inventory.py': ('if requested >= stock:', 'if requested > stock:'),
}
ROUNDING = 'return int(dollars) * 100'
NEW_DEFECT = 'return stock + 1'

BOOTSTRAP = r'''
require 'json'
ApplicationSetting.current.update!(allow_project_creation_for_guest_and_below: true)
organization = Organizations::Organization.default_organization
users = { 'root' => User.find_by_username!('root') }
%w[author reviewer].each do |role|
  username = "review-#{role}"
  user = User.new(username: username, name: username, email: "#{username}@example.test",
                  password: SecureRandom.hex(30), projects_limit: 10, organization_id: organization.id)
  user.assign_personal_namespace(organization)
  user.skip_confirmation!
  user.save!
  user.organization_users.find_or_create_by!(organization_id: organization.id) do |membership|
    membership.access_level = :default
  end
  user.update!(can_create_group: true) if role == 'author'
  users[role] = user
end
puts JSON.generate(users.transform_values do |user|
  token = user.personal_access_tokens.create!(name: 'omacs live fixture', scopes: %w[api],
                                              expires_at: 7.days.from_now.to_date)
  { id: user.id, token: token.token }
end)
'''


@dataclass(frozen=True)
class Project:
    id: int
    path: str
    url: str
    author_clone: Path
    reviewer_clone: Path | None


@dataclass(frozen=True)
class MergeRequest:
    iid: int
    source_branch: str
    head_sha: str
    project: str
    source_project: str
    url: str
    defect_lines: dict[str, int]
    outside_diff_lines: dict[str, int]


@dataclass(frozen=True)
class Fixture:
    directory: Path
    container: str
    host: str
    port: int
    gitlab_version: str
    glab_version: str
    glab_config_dir: Path
    token_files: dict[str, Path]
    user_ids: dict[str, int]
    group: str
    group_id: int
    repository_root: Path
    other_clone: Path
    projects: dict[str, Project]
    mrs: dict[str, MergeRequest]
    existing_thread_id: str

    @property
    def address(self):
        return f'{self.host}:{self.port}'

    @property
    def url(self):
        return f'http://{self.address}'

    @property
    def tokens(self):
        """Return the scratch PATs; use token_files for serializable fixture metadata."""
        return {role: path.read_text().strip() for role, path in self.token_files.items()}


class _NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


_LOOPBACK = build_opener(ProxyHandler({}), _NoRedirect())


def _run(*args, env=None, cwd=None, data=None, timeout=120, check=True):
    result = subprocess.run(args, env=env, cwd=cwd, input=data, text=True,
                            capture_output=True, timeout=timeout,
                            stdin=subprocess.DEVNULL if data is None else None)
    if check and result.returncode:
        detail = result.stderr.strip() or result.stdout.strip()
        detail = re.sub(r'glpat-[\w-]+', '<redacted>', detail)
        raise RuntimeError(f'{shlex.join(map(str, args))}: exit {result.returncode}: {detail}')
    return result


def _environment(directory):
    env = {key: value for key, value in os.environ.items()
           if not key.startswith(('GLAB_', 'GITLAB_', 'GIT_', 'OAUTH_', 'CI_'))
           and key.upper() not in ('HTTP_PROXY', 'HTTPS_PROXY', 'ALL_PROXY', 'NO_PROXY', 'NO_PROMPT', 'CI')}
    env.update(GLAB_CONFIG_DIR=str(directory / 'glab'), GLAB_CHECK_UPDATE='false',
               GLAB_SEND_TELEMETRY='false', GLAB_NO_PROMPT='true', GLAB_PAGER='cat', NO_COLOR='1',
               GIT_CONFIG_GLOBAL=str(directory / 'gitconfig'), GIT_CONFIG_NOSYSTEM='1',
               GIT_TERMINAL_PROMPT='0', GIT_ASKPASS='/bin/false', OMACS_MR_FIXTURE_ROLE='reviewer')
    return env


def environment(fx):
    """Return a subprocess environment for the reviewer (including Git credentials)."""
    return _environment(fx.directory)


def _write_client_config(directory, address, version, tokens):
    version_number = re.search(r'\d+\.\d+\.\d+', version)[0]
    # Both alias forms point only at the fixture. RF79: 1.36.0 selects the bare
    # hostname from a clone, whereas 1.135.0 selects host:port.
    host_key = HOST if version_number == '1.36.0' else address
    config = directory / 'glab/config.yml'
    config.write_text(
        f'host: {host_key}\ncheck_update: false\nhosts:\n'
        + ''.join(f'    {key}:\n        token: {tokens["reviewer"]}\n'
                  f'        api_protocol: http\n        api_host: {address}\n        git_protocol: http\n'
                  for key in (host_key, address if host_key == HOST else HOST)))
    config.chmod(0o600)
    # Git supplies the address to the scoped helper in a credential record.
    # It never uses the PATs for the deliberately off-host clone (or any other URL).
    helper = directory / 'credential'
    helper.write_text(f'#!{sys.executable}\n' + f'''
import os
from pathlib import Path
import sys

role = os.environ.get('OMACS_MR_FIXTURE_ROLE')
fields = dict(line.strip().split('=', 1) for line in sys.stdin if '=' in line)
if sys.argv[1] == 'get' and fields.get('protocol') == 'http' and fields.get('host') == {address!r}:
    if role in ('author', 'reviewer'):
        print('username=review-' + role)
        print('password=' + Path(__file__).with_name(role + '.token').read_text().strip())
''')
    helper.chmod(0o700)
    (directory / 'gitconfig').write_text(
        f'[credential "http://{address}"]\n\thelper = !{shlex.quote(str(helper))}\n'
        '[core]\n\thooksPath = /dev/null\n')


def _git(directory, repo, *args, role='author'):
    env = _environment(directory)
    env['OMACS_MR_FIXTURE_ROLE'] = role
    return _run('git', '-C', str(repo), *map(str, args), env=env).stdout.strip()


class _ApiError(RuntimeError):
    def __init__(self, method, route, status, body):
        super().__init__(f'{method} {route}: HTTP {status}: {body}')
        self.status = status
        self.body = body


def _api(address, token, route, method='GET', payload=None, *, headers=False):
    request = Request(f'http://{address}/api/v4/{route}', method=method,
                      headers={'PRIVATE-TOKEN': token, 'Content-Type': 'application/json'},
                      data=None if payload is None else json.dumps(payload).encode())
    try:
        with _LOOPBACK.open(request, timeout=30) as response:
            body = response.read()
            value = json.loads(body) if body else None
            return (value, response.headers) if headers else value
    except HTTPError as error:
        with error:
            detail = error.read().decode(errors='replace').strip().replace(token, '<redacted>')
        raise _ApiError(method, route, error.code, detail) from None


def _until(read, description, *, timeout=120, interval=1):
    deadline = time.monotonic() + timeout
    while True:
        if result := read():
            return result
        if time.monotonic() >= deadline:
            raise RuntimeError(f'Timed out waiting for {description}')
        time.sleep(interval)


def _wait_ready(container, address):
    def responding():
        try:
            with _LOOPBACK.open(f'http://{address}/users/sign_in', timeout=3) as response:
                return response.status == 200
        except (URLError, TimeoutError, ConnectionError):
            state = _run('docker', 'inspect', '--format', '{{.State.Status}}', container).stdout.strip()
            if state not in ('running', 'created'):
                raise RuntimeError(f'{container} is {state}') from None
            return False

    try:
        _until(responding, f'GitLab at {address}', timeout=600, interval=4)
    except RuntimeError as error:
        logs = _run('docker', 'logs', '--tail', '40', container, check=False)
        tail = re.sub(r'glpat-[\w-]+', '<redacted>', logs.stdout + logs.stderr)
        raise RuntimeError(f'{error}\nDocker log tail:\n{tail}') from None


def _remove(name):
    result = _run('docker', 'rm', '-fv', name, check=False)
    if result.returncode and 'No such container' not in result.stderr:
        raise RuntimeError(f'docker rm -fv {name}: {result.stderr.strip()}')
    directory = TMP / name
    if directory.exists():
        shutil.rmtree(directory)


def stop(fx=None):
    """Remove one fixture, or (without an argument) all containers of this fixture."""
    if fx is not None:
        _remove(fx.container)
        return
    names = _run('docker', 'ps', '-a', '--format', '{{.Names}}').stdout.splitlines()
    for name in names:
        if name.startswith(PREFIX):
            _remove(name)


def _commit(directory, repo, message, *files):
    _git(directory, repo, 'update-index', '--add', '--', *files)
    _git(directory, repo, 'commit', '-qm', message)
    return _git(directory, repo, 'rev-parse', 'HEAD')


def _configure_identity(directory, repo, role):
    _git(directory, repo, 'config', 'user.name', f'review-{role}')
    _git(directory, repo, 'config', 'user.email', f'review-{role}@example.test')


def _clone(directory, url, repo, role):
    _git(directory, directory, 'clone', '-q', url, repo, role=role)
    _configure_identity(directory, repo, role)


def _replace(file, before, after):
    text = file.read_text()
    if text.count(before) != 1:
        raise RuntimeError(f'Expected one {before!r} in {file}')
    file.write_text(text.replace(before, after))


def _line(repo, name, snippet):
    lines = [number for number, text in enumerate((repo / name).read_text().splitlines(), 1)
             if snippet in text]
    if len(lines) != 1:
        raise RuntimeError(f'Expected one line matching {snippet!r} in {repo / name}')
    return lines[0]


def _plant(repo):
    for name, (bad, good) in FIXES.items():
        _replace(repo / name, good, bad)
    with (repo / 'README.md').open('a') as readme:
        readme.write('\nPrices from `catalog.unit_cents` feed `invoice.invoice_total`.\n'
                     'Stock is measured in whole units.\n')
    return _defect_lines(repo)


def _defect_lines(repo, *, fixed=None):
    return {name: _line(repo, name, bad) for name, (bad, _) in FIXES.items() if name != fixed}


def _await_branch(address, token, project, branch, head):
    route = f'projects/{project.id}/repository/branches/{quote(branch, safe="")}'

    def visible():
        try:
            return _api(address, token, route)['commit']['id'] == head
        except _ApiError as error:
            if error.status != 404:
                raise
            return False

    _until(visible, f'{project.path}:{branch} to have head {head}')


def _create_mr(address, token, project, payload):
    def create():
        try:
            return _api(address, token, f'projects/{project.id}/merge_requests', 'POST', payload)
        except _ApiError as error:
            # MR validation uses a branch-name cache, unlike the single-branch API.
            # This explicit validation rejection creates nothing; don't repeat a transport error.
            if error.status == 400:
                try:
                    validation = json.loads(error.body)
                except json.JSONDecodeError:
                    pass
                else:
                    if validation == {'message': {'source_branch': ['does not exist']}}:
                        return None
            raise

    return _until(create, f'{project.path}:{payload["source_branch"]} to be visible to MR validation')


def _await_refs(address, token, route, head):
    def computed():
        data = _api(address, token, route)
        refs = data.get('diff_refs') or {}
        if data.get('sha') == refs.get('head_sha') == head and all(refs.values()):
            return refs
        return None

    return _until(computed, f'{route} diff refs for {head}')


def _seed(directory, address, tokens, user_ids, repository_root):
    def author(route, method='GET', payload=None):
        return _api(address, tokens['author'], route, method, payload)

    group = author('groups', 'POST', {'name': 'Review Fixture', 'path': GROUP, 'visibility': 'private'})
    author(f'groups/{group["id"]}/members', 'POST',
           {'user_id': user_ids['reviewer'], 'access_level': 30})
    projects = {}
    for name in ('alpha', 'beta'):
        data = author('projects', 'POST', {'name': name, 'namespace_id': group['id'], 'visibility': 'private'})
        repo = directory / f'author-{name}'
        project = projects[name] = Project(data['id'], data['path_with_namespace'], data['http_url_to_repo'],
                                           repo, repository_root / name)
        repo.mkdir()
        _git(directory, repo, 'init', '-qb', 'main')
        _configure_identity(directory, repo, 'author')
        _git(directory, repo, 'remote', 'add', 'origin', project.url)
        for file, content in FILES.items():
            (repo / file).write_text(content)
        head = _commit(directory, repo, 'Base shop calculations', *FILES)
        _git(directory, repo, 'push', '-qu', 'origin', 'main')
        _await_branch(address, tokens['author'], project, 'main', head)

    fork_data = author(f'projects/{projects["alpha"].id}/fork', 'POST')
    fork = projects['fork'] = Project(fork_data['id'], fork_data['path_with_namespace'],
                                      fork_data['http_url_to_repo'], directory / 'author-fork', None)

    def fork_ready():
        status = author(f'projects/{fork.id}')['import_status']
        if status == 'failed':
            raise RuntimeError(f'Fork import failed for {fork.path}')
        return status in ('finished', 'none')

    _until(fork_ready, f'{fork.path} import')
    _clone(directory, fork.url, fork.author_clone, 'author')
    mrs = {}
    scenarios = (
        ('primary', 'alpha', 'feature', 'Calculate price and reserve stock', True),
        ('draft', 'alpha', 'draft-feature', 'Draft: Add shop documentation', False),
        ('fork', 'fork', 'fork-contribution', 'Document catalogue prices from a fork', False),
        ('collision', 'alpha', 'local-only', 'Adjust stock deliveries', False),
        ('agent', 'alpha', 'agent-definition', 'Add a project review-agent definition', False),
        ('second', 'alpha', 'second-feature', 'Calculate price and reserve stock independently', True),
        ('assigned', 'beta', 'assigned-feature', 'Document the inventory API', False),
    )
    for key, source, branch, title, plant in scenarios:
        project = projects[source]
        repo = project.author_clone
        _git(directory, repo, 'switch', '-qc', branch, 'main')
        defects = _plant(repo) if plant else {}
        outside_diff = {'catalog.py': _line(repo, 'catalog.py', ROUNDING)} if plant else {}
        if key == 'agent':
            file = '.omp/agents/review-agent.md'
            (repo / file).parent.mkdir(parents=True)
            (repo / file).write_text('---\nname: review-agent\ndescription: Local fixture agent\n'
                                     'tools: read\n---\nReview the Python calculations.\n')
            touched = (file,)
        elif key == 'collision':
            # This stays open after primary is merged, so step 27 has two reviewable MRs.
            _replace(repo / 'inventory.py', 'return stock + received', NEW_DEFECT)
            defects = {'inventory.py': _line(repo, 'inventory.py', NEW_DEFECT)}
            touched = ('inventory.py',)
        elif plant:
            touched = ('README.md', *defects)
        else:
            with (repo / 'README.md').open('a') as readme:
                readme.write(f'\n{title}.\n')
            touched = ('README.md',)
        head = _commit(directory, repo, title, *touched)
        _git(directory, repo, 'push', '-qu', 'origin', branch)
        _await_branch(address, tokens['author'], project, branch, head)
        target = 'alpha' if source == 'fork' else source
        payload = {'source_branch': branch, 'target_branch': 'main', 'title': title,
                   'description': ('Provide examples for invoice totals and reserving inventory. '
                                   'Amounts are integer cents, and reserving all stock is supported.'
                                   if plant else title + '.')}
        if key in ('collision', 'assigned'):
            payload['reviewer_ids'] = [user_ids['reviewer']]
        if source != target:
            payload['target_project_id'] = projects[target].id
        data = _create_mr(address, tokens['author'], project, payload)
        mrs[key] = MergeRequest(data['iid'], branch, head, target, source, data['web_url'], defects, outside_diff)

    for mr in mrs.values():
        _await_refs(address, tokens['author'], _route(projects, mr), mr.head_sha)
    thread = author(_route(projects, mrs['primary']) + '/discussions', 'POST', {'body': THREAD_BODY})

    for name in ('alpha', 'beta'):
        project = projects[name]
        _clone(directory, project.url, project.reviewer_clone, 'reviewer')
    alpha = projects['alpha']
    _git(directory, alpha.reviewer_clone, 'switch', '-qc', 'local-only', 'main', role='reviewer')
    with (alpha.reviewer_clone / 'README.md').open('a') as readme:
        readme.write('\nLocal uncommitted edit in the original clone.\n')
    (alpha.reviewer_clone / 'local-notes.txt').write_text('Local untracked file.\n')

    other = repository_root / 'other-host'
    _clone(directory, projects['beta'].url, other, 'reviewer')
    _git(directory, other, 'remote', 'set-url', 'origin', 'https://elsewhere.invalid/other/shop.git',
         role='reviewer')
    return group['id'], projects, mrs, thread['id'], other


def start():
    """Return a newly seeded fixture independent of any earlier run."""
    directory = Path(tempfile.mkdtemp(prefix=PREFIX, dir=TMP))
    container = directory.name
    try:
        (directory / 'glab').mkdir()
        (directory / 'glab/config.yml').write_text('check_update: false\n')
        repository_root = directory / 'repositories'
        repository_root.mkdir()
        env = dict(_environment(directory), XDG_CACHE_HOME=str(directory / 'cache'))
        glab_version = _run('glab', '--version', env=env).stdout.splitlines()[0]
        with socket.socket() as reserved:
            reserved.bind((HOST, 0))
            port = reserved.getsockname()[1]
        address = f'{HOST}:{port}'
        omnibus = f'''\
external_url "http://{address}"
nginx["listen_port"] = 80
nginx["listen_https"] = false
letsencrypt["enable"] = false
prometheus_monitoring["enable"] = false
puma["worker_processes"] = 2
sidekiq["concurrency"] = 5
'''
        _run('docker', 'run', '--detach', '--name', container, '--hostname', 'localhost',
             '--publish', f'{address}:80', '--shm-size', '256m',
             '-e', f'GITLAB_OMNIBUS_CONFIG={omnibus}', IMAGE, timeout=600)
        _wait_ready(container, address)
        accounts = _run('docker', 'exec', '-i', container, 'gitlab-rails', 'runner', '-',
                        data=BOOTSTRAP).stdout.splitlines()[-1]
        users = json.loads(accounts)
        token_files, ids, tokens = {}, {}, {}
        for role, data in users.items():
            file = directory / f'{role}.token'
            file.touch(mode=0o600)
            file.write_text(data['token'] + '\n')
            token_files[role], ids[role], tokens[role] = file, data['id'], data['token']
        version = _api(address, tokens['root'], 'version')['version']
        if version != VERSION:
            raise RuntimeError(f'Expected GitLab {VERSION}, got {version}')
        _write_client_config(directory, address, glab_version, tokens)
        group_id, projects, mrs, thread, other = _seed(directory, address, tokens, ids, repository_root)
        return Fixture(directory, container, HOST, port, version, glab_version, directory / 'glab',
                       token_files, ids, GROUP, group_id, repository_root, other, projects, mrs, thread)
    except BaseException:
        try:
            _remove(container)
        except RuntimeError as cleanup_error:
            print(cleanup_error, file=sys.stderr)
        raise


@contextmanager
def fixture():
    """Yield a new Fixture and always remove it on exit."""
    fx = start()
    try:
        yield fx
    finally:
        stop(fx)


def _route(projects, mr):
    return f'projects/{projects[mr.project].id}/merge_requests/{mr.iid}'


def _mr_api(fx, key, suffix='', method='GET', payload=None, *, role='author', headers=False):
    token = fx.token_files[role].read_text().strip()
    return _api(fx.address, token, _route(fx.projects, fx.mrs[key]) + suffix, method, payload, headers=headers)


def _pages(fx, key, path, role):
    rows, page = [], '1'
    while page:
        query = urlencode({'per_page': 100, 'page': page})
        data, headers = _mr_api(fx, key, f'/{path}?{query}', role=role, headers=True)
        rows.extend(data)
        page = headers.get('X-Next-Page')
    return rows


def discussions(fx, key='primary'):
    """Read all discussion threads as the author, including note positions."""
    return _pages(fx, key, 'discussions', 'author')


def draft_notes(fx, key='primary'):
    """Read the reviewer's pending drafts on the chosen MR."""
    return _pages(fx, key, 'draft_notes', 'reviewer')


def diff_refs(fx, key='primary'):
    """Read the current base/start/head triple as the author."""
    return _mr_api(fx, key)['diff_refs']


def await_list_head(fx, head, key='primary'):
    """Wait until GitLab's open-MR list exposes HEAD to the reviewer."""
    mr = fx.mrs[key]
    token = fx.token_files['reviewer'].read_text().strip()
    project = fx.projects[mr.project].id
    route = (f'projects/{project}/merge_requests?scope=all&state=opened'
             '&order_by=updated_at&sort=desc&per_page=100')

    def visible():
        return any(row['iid'] == mr.iid and row.get('sha') == head
                   for row in _api(fx.address, token, route))

    _until(visible, f'{mr.project}!{mr.iid} to list head {head} for the reviewer')


def create_thread(fx, body, key='primary'):
    """Create a discussion on the fixture as its author."""
    return _mr_api(fx, key, '/discussions', 'POST', {'body': body})


def reply(fx, discussion_id, body, key='primary'):
    """Reply to an existing thread as the author; return the new note."""
    return _mr_api(fx, key, f'/discussions/{quote(discussion_id, safe="")}/notes', 'POST', {'body': body})


def create_draft_note(fx, key='primary', body=DRAFT_NOTE, *, position=None):
    """Make a separate draft as the reviewer, like a pending draft from the web UI."""
    payload = {'note': body}
    if position is not None:
        payload['position'] = position
    return _mr_api(fx, key, '/draft_notes', 'POST', payload, role='reviewer')


def delete_draft_note(fx, note_id, key='primary'):
    """Remove a fixture-only pending note as the reviewer."""
    return _mr_api(fx, key, f'/draft_notes/{int(note_id)}', 'DELETE', role='reviewer')


def push_update(fx, key='primary', *, fix='invoice.py', discussion_id=None):
    """Fix one in-diff defect, move the catalogue issue, plant another stock bug and reply.

    Pass the first issue's file as fix to accommodate either finding order.
    The other in-diff defect's text survives at a shifted line.
    """
    mr = fx.mrs[key]
    repo = fx.projects[mr.source_project].author_clone
    _git(fx.directory, repo, 'switch', '-q', mr.source_branch)
    _replace(repo / fix, *FIXES[fix])
    surviving = next(name for name in FIXES if name != fix)
    text = (repo / surviving).read_text()
    (repo / surviving).write_text('# Pure shop calculations.\n\n' + text)
    _replace(repo / 'catalog.py', '    return int(dollars) * 100',
             '    whole_dollars = int(dollars)\n    return whole_dollars * 100')
    _replace(repo / 'inventory.py', 'return stock + received', NEW_DEFECT)
    head = _commit(fx.directory, repo, 'Address review feedback and adjust catalogue conversion',
                   'invoice.py', 'inventory.py', 'catalog.py')
    _git(fx.directory, repo, 'push', '-q', 'origin', mr.source_branch)
    refs = _await_refs(fx.address, fx.token_files['author'].read_text().strip(), _route(fx.projects, mr), head)
    if discussion_id is None and key == 'primary':
        discussion_id = fx.existing_thread_id
    if discussion_id is not None:
        reply(fx, discussion_id, 'Updated one calculation; the catalogue change is ready for another look.', key)
    return {'diff_refs': refs, 'fixed': fix, 'defect_lines': _defect_lines(repo, fixed=fix),
            'moved': {'catalog.py': _line(repo, 'catalog.py', 'return whole_dollars * 100')},
            'new': {'inventory.py': _line(repo, 'inventory.py', NEW_DEFECT)}}


def rebase(fx, key='primary', *, added_path='target-rebase.txt'):
    """Advance the target with a new tracked path, rebase and force-push the source.

    Use a fresh added_path for repeat tests (e.g. an untracked file in the review worktree).
    """
    mr = fx.mrs[key]
    repo = fx.projects[mr.project].author_clone
    source = fx.projects[mr.source_project].author_clone
    target_path = Path(added_path)
    if target_path.is_absolute() or '..' in target_path.parts or '.git' in target_path.parts:
        raise ValueError(f'Invalid target path: {added_path}')
    _git(fx.directory, repo, 'switch', '-q', 'main')
    file = repo / target_path
    file.parent.mkdir(parents=True, exist_ok=True)
    with file.open('x') as out:
        out.write('This file was added on the target branch before rebasing.\n')
    target = _commit(fx.directory, repo, 'Move the target branch', target_path)
    _git(fx.directory, repo, 'push', '-q', 'origin', 'main')
    _git(fx.directory, source, 'switch', '-q', mr.source_branch)
    if source != repo:
        _git(fx.directory, source, 'fetch', '-q', fx.projects[mr.project].url, 'main')
    _git(fx.directory, source, 'rebase', target)
    head = _git(fx.directory, source, 'rev-parse', 'HEAD')
    _git(fx.directory, source, 'push', '-q', '--force-with-lease', 'origin', mr.source_branch)
    return _await_refs(fx.address, fx.token_files['author'].read_text().strip(), _route(fx.projects, mr), head)


def merge(fx, key='primary'):
    """Merge as the author using the current head as the GitLab API guard."""
    def merge_status():
        mr = _mr_api(fx, key)
        return mr if mr['detailed_merge_status'] not in ('checking', 'unchecked', 'preparing', 'approvals_syncing') else None

    mr = _until(merge_status, f'{key} mergeability')
    if mr['detailed_merge_status'] != 'mergeable':
        raise RuntimeError(f'{key} is not mergeable: {mr["detailed_merge_status"]}')
    result = _mr_api(fx, key, '/merge', 'PUT', {'sha': mr['sha']})
    if result['state'] != 'merged':
        raise RuntimeError(f'{key} did not merge: {result["state"]}')
    return result


def _selftest(fx):
    project = fx.projects['alpha']

    def glab(route):
        result = _run('glab', 'api', route, '--include', cwd=project.reviewer_clone, env=environment(fx))
        headers, separator, body = result.stdout.partition('\n\n')
        if not separator or not re.match(r'HTTP/\S+ 2\d\d\b', headers):
            raise RuntimeError(f'glab api {route}: {result.stderr.strip() or headers}')
        return json.loads(body)

    version = glab('version')['version']
    if version != VERSION:
        raise RuntimeError(f'glab api version returned {version!r}, expected {VERSION!r}')
    print(f'PASS glab api version: {version} ({fx.glab_version})', flush=True)
    user = glab('user')['username']
    if user != REVIEWER:
        raise RuntimeError(f'glab api user returned {user!r}, expected {REVIEWER!r}')
    print(f'PASS glab api user: {user}', flush=True)
    route = 'projects/:fullpath/merge_requests?state=opened&scope=all&per_page=100'
    rows = glab(route)
    actual = {row['iid'] for row in rows if row['project_id'] == project.id}
    expected = {mr.iid for mr in fx.mrs.values() if mr.project == 'alpha'}
    if actual != expected or len(rows) != len(expected) or not any(row['draft'] for row in rows):
        raise RuntimeError(f'Expected alpha MRs {sorted(expected)} including a draft, got {rows!r}')
    print(f'PASS glab api {route}: alpha IIDs {sorted(actual)}', flush=True)
    for key in ('primary', 'fork'):
        mr = fx.mrs[key]
        ref = f'refs/merge-requests/{mr.iid}/head'
        _git(fx.directory, project.reviewer_clone, 'fetch', 'origin', ref, role='reviewer')
        head = _git(fx.directory, project.reviewer_clone, 'rev-parse', 'FETCH_HEAD', role='reviewer')
        if head != mr.head_sha:
            raise RuntimeError(f'{ref} fetched {head}, expected {mr.head_sha}')
        print(f'PASS git fetch origin {ref}: {head} ({key})', flush=True)

    before = diff_refs(fx)
    position = dict(before, position_type='text', new_path='inventory.py', old_path='inventory.py',
                    new_line=fx.mrs['primary'].defect_lines['inventory.py'])
    thread = _mr_api(fx, 'primary', '/discussions', 'POST', {'body': 'Inventory review', 'position': position})
    thread_id = thread['id']
    threads = {discussion['id']: discussion['notes'] for discussion in discussions(fx)}
    if (fx.existing_thread_id not in threads or
            threads[thread_id][0]['position']['new_line'] != position['new_line']):
        raise RuntimeError('Existing or positioned discussion was not visible to the author')
    note = create_draft_note(fx)
    pending = draft_notes(fx)
    if [draft['id'] for draft in pending] != [note['id']] or note['author_id'] != fx.user_ids['reviewer']:
        raise RuntimeError('Reviewer draft was not visible in the pending notes')
    update = push_update(fx, discussion_id=thread_id)['diff_refs']
    notes = next(item['notes'] for item in discussions(fx) if item['id'] == thread_id)
    if (notes[-1]['id'] == notes[0]['id'] or notes[-1]['author']['username'] != AUTHOR
            or update['base_sha'] != before['base_sha'] or update['head_sha'] == before['head_sha']):
        raise RuntimeError('Author push, discussion position or reply did not match the fixture')
    rebased = rebase(fx)
    if rebased['base_sha'] == update['base_sha'] or rebased['head_sha'] == update['head_sha']:
        raise RuntimeError('Rebase did not update the base and head')
    merge(fx)
    print('PASS positioned discussion, reviewer draft, author push and reply, rebase, merge', flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('command', choices=('up', 'down', 'selftest'))
    command = parser.parse_args().command
    if command == 'down':
        stop()
    elif command == 'up':
        print(json.dumps(asdict(start()), indent=2, default=str))
    else:
        with fixture() as fx:
            _selftest(fx)
        print('PASS fixture removed')


if __name__ == '__main__':
    def interrupt(_signum, _frame):
        raise KeyboardInterrupt

    signal.signal(signal.SIGTERM, interrupt)
    try:
        main()
    except (OSError, RuntimeError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(str(error))
    except KeyboardInterrupt:
        sys.exit(130)
