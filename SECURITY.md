# Security Policy

OWL holds accounting records, evidence, and the keys that protect them.
Reports that help keep those safe are taken seriously.

The threat model and the known limits of the design are documented in
[`docs/security.md`](docs/security.md) (in Japanese). Read it before
reporting: behaviour described there as a limit is a documented trade-off,
not a vulnerability, though disagreement with a trade-off is welcome as a
regular issue.

## Supported versions

OWL is pre-1.0. Only the latest state of `main` — and, once releases
exist, the latest release — receives security fixes. Older states are not
patched; fixes land on `main` and in the next release.

| Version        | Supported |
| -------------- | --------- |
| `main` (latest) | Yes      |
| Anything older | No        |

## Reporting a vulnerability

Report vulnerabilities **privately**, through GitHub's private
vulnerability reporting:

**[Report a vulnerability](https://github.com/kokimiza/owl/security/advisories/new)**

Do not open a public issue, pull request, or discussion for a suspected
vulnerability, and do not include exploit details in commit messages.

A useful report includes:

- the commit or version affected, and your operating system;
- what an attacker gains, and what access or position they need first
  (for example: a revoked device, a malicious peer on the LAN, a crafted
  evidence file, a tampered backup);
- minimal steps to reproduce, with synthetic data only.

Never attach a real ledger, evidence originals, private keys, or a
recovery code to a report. If reproducing seems to require real data,
describe the shape of the data instead.

## What to expect

The maintainer will acknowledge the report as soon as practical — OWL is
maintained by one person, so there is no guaranteed response time — and
will keep the report confidential while a fix is prepared. Disclosure is
coordinated: please allow a fix to reach `main` and a release before
publishing details. Reporters are credited in the advisory unless they ask
not to be.

## Scope

In scope: `owl`, `hushway`, `shittaka`, and the bundled `hasskey` and
`haraglide` packages, including the sync protocol, key handling, backup
and restore, and the export paths.

Vulnerabilities in third-party dependencies should also be reported
upstream; if OWL is affected in a way that needs an OWL-side change, a
private report here is still welcome.
