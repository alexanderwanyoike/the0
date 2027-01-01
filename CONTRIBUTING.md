# Contributing to the0

Thank you for your interest in contributing to the0! This document provides guidelines and instructions for contributing to this project.

## Table of Contents

- [Code of Conduct](#code-of-conduct)
- [Getting Started](#getting-started)
- [Types of Contributions](#types-of-contributions)
- [Development Workflow](#development-workflow)
- [Reporting Bugs](#reporting-bugs)
- [Suggesting Enhancements](#suggesting-enhancements)
- [Example Bots](#example-bots)
- [Code Contributions](#code-contributions)
- [Coding Conventions](#coding-conventions)
- [Testing Requirements](#testing-requirements)
- [Documentation Standards](#documentation-standards)
- [Pull Request Process](#pull-request-process)
- [Releasing SDKs](#releasing-sdks)
- [Communication](#communication)
- [Recognition](#recognition)
- [License](#license)

## Code of Conduct

This project adheres to the [Contributor Covenant Code of Conduct](CODE_OF_CONDUCT.md). By participating, you are expected to uphold this code. Please report unacceptable behavior to the project maintainers.

## Getting Started

### Prerequisites

- **Docker** 20.10+ with **Compose** plugin (the CLI uses Docker Compose under the hood)
- **Node.js** 22 and **yarn** (for frontend and API development)
- **Go** 1.26 (for CLI and runtime services)
- **Python** 3.9+ (for the Python SDK)
- **Git** for version control
- At least 4GB RAM available for containers

### Development Environment Setup

1. **Fork and clone the repository:**
   ```bash
   gh repo fork alexanderwanyoike/the0 --clone
   cd the0
   ```

2. **Start all services:**
   ```bash
   the0 local start
   ```

3. **Access services:**
   - Frontend: http://localhost:3001
   - API: http://localhost:3000
   - MinIO Console: http://localhost:9001 (admin/the0password)

4. **Install development tools:**
   ```bash
   # Install CLI
   cd cli
   make install

   # Install frontend dependencies
   cd ../frontend
   yarn install

   # Install API dependencies
   cd ../api
   yarn install
   ```

## Types of Contributions

We welcome various types of contributions:

- **Bug Reports** - Help us identify and fix issues
- **Feature Requests** - Suggest new capabilities or improvements
- **Code Contributions** - Fix bugs, implement features, improve performance
- **Documentation** - Improve guides, add examples, fix typos
- **Testing** - Add test coverage, improve test infrastructure
- **Example Bots** - Show something new about the0 (read the [rules](#example-bots) first)
- **Infrastructure** - Improve deployment, CI/CD, development tools

## Development Workflow

the0 uses a `main <- dev <- feature branch` flow. Branch from `dev`, commit in small atomic steps, push to your fork and open a pull request into `dev`. Release PRs (`dev` into `main`) are opened by maintainers.

Branch names, commit messages, the test-first commit order and the PR description format are defined in [CODING_STANDARDS.md](CODING_STANDARDS.md#workflow).

## Reporting Bugs

Before creating a bug report:

1. **Check existing issues** to avoid duplicates
2. **Test on the latest version** to ensure the bug still exists
3. **Gather information** about your environment

Use the [Bug Report Template](.github/ISSUE_TEMPLATE/bug_report.yml) and include:

- Clear, descriptive title
- Steps to reproduce the issue
- Expected vs actual behavior
- Environment details (OS, Docker version, etc.)
- Relevant logs or error messages
- Screenshots if applicable

## Suggesting Enhancements

Use the [Feature Request Template](.github/ISSUE_TEMPLATE/feature_request.yml) and include:

- Clear description of the proposed feature
- Use case and problem it solves
- Potential implementation approach (optional)
- Alternatives you've considered

## Example Bots

Example bots in `example-bots/` teach people how to build on the0. Before you write one, open a [feature request](.github/ISSUE_TEMPLATE/feature_request.yml) and wait for a maintainer to agree.

We accept an example when:

- It shows something about the0 that no current example shows.
- It does not send users to a service that earns from their trades.
- You state any link that you have to a product or service that it uses.

We can remove an example if a service that it uses stops working and nobody fixes it.

If your bot does not fit, you are welcome to publish it in your own repository.

## Code Contributions

### Component-Specific Guidelines

**Frontend (Next.js + React):**
- Located in `/frontend`
- Uses TypeScript, React 19, Next.js 15
- State management: React Context
- UI components: shadcn/ui + Radix UI
- Styling: Tailwind CSS
- Testing: Jest + React Testing Library

**API (NestJS):**
- Located in `/api`
- Uses TypeScript, NestJS
- Database: PostgreSQL (Drizzle ORM)
- Testing: Jest with NestJS testing utilities

**Runtime Services (Go):**
- Located in `/runtime`
- Uses Go 1.26
- Services: bot-runner, scheduler
- Testing: Go testing package

**CLI (Go):**
- Located in `/cli`
- Uses Go + Cobra framework
- Install with `make install`

### AI-Assisted Development

We welcome AI-assisted development:

- **Tools Accepted**: Claude, ChatGPT, GitHub Copilot, Cursor, etc.
- **Quality Requirement**: All AI-generated code must be reviewed and tested
- **Context Engineering**: Prefer context engineering over "vibe coding"
- **Transparency**: You may mention AI tools used, but it's optional
- **Responsibility**: You are responsible for code quality regardless of how it was created

## Coding Conventions

[CODING_STANDARDS.md](CODING_STANDARDS.md) is the source of truth for how code is written in each service, how commits and pull requests are shaped, and the test-first workflow. Reviews check changes against it.

## Testing Requirements

**All code contributions must include tests.**

### Frontend Testing

```bash
cd frontend
yarn test              # Run tests
yarn test:watch        # Watch mode
```

- Unit tests for components, hooks, utilities
- Integration tests for page flows
- Use React Testing Library
- Mock api modules with `jest.mock`

### API Testing

```bash
cd api
yarn test              # Unit, integration and HTTP-level tests
```

- Unit tests for services and controllers
- Integration tests for database operations
- E2E tests for critical workflows

### Runtime/CLI Testing

```bash
cd runtime
go test ./...

cd cli
go test ./...
```

- Unit tests for core logic
- Integration tests with Docker test containers

## Documentation Standards

- Update README.md if changing user-facing features
- Document new configuration options
- Add JSDoc/GoDoc comments for public APIs
- Update CHANGELOG.md for significant changes
- Include examples for new features

## Pull Request Process

### Before Submitting

- [ ] Code follows project conventions
- [ ] Tests added and passing
- [ ] Documentation updated
- [ ] Commit messages are clear
- [ ] Branch is up to date with dev
- [ ] No merge conflicts

### Submitting

1. **Fill out the PR template** completely
2. **Link related issues** using keywords (Fixes #123, Closes #456)
3. **Request review** from maintainers
4. **Respond to feedback** promptly
5. **Keep PR focused** - one feature/fix per PR

### Review Process

- Maintainers will review within 48-72 hours
- CI must pass (tests and builds)
- At least one approval required
- Address all review comments
- Maintain professional, respectful communication

### Merge Strategy

- **Merge commit** for feature and release branches, so the atomic commits stay in history
- Maintainers will handle the merge

## Releasing SDKs

SDKs ship with platform releases. To release a new SDK version:

1. Bump the version in the SDK's manifest, in a normal PR to `dev`.
2. Release the platform as usual. Pushing the `vX.Y.Z` tag runs `.github/workflows/sdk-publish.yml` and `.github/workflows/sdk-npm-publish.yml`. Each registry gets its own job, which publishes only when that registry does not have the version yet, so every bumped SDK publishes and the rest are skipped.

| SDK | Version lives in | Published to |
|---|---|---|
| Python | `sdk/python/pyproject.toml` | PyPI `the0-sdk` |
| Rust | `sdk/rust/Cargo.toml` | crates.io `the0-sdk` |
| .NET | `sdk/dotnet/The0.csproj` (`<Version>`) | nuget.org `The0.Sdk` |
| Scala | `sdk/scala/build.sbt` | GitHub Packages `dev.the0:the0-sdk_3` |
| Node.js | `sdk/nodejs/package.json` | npm `the0-node` |
| React | `sdk/react/package.json` | npm `the0-react` |
| Haskell | `sdk/haskell/the0-sdk.cabal` | nothing: bots pin the release tag |
| C++ | `sdk/cpp/CMakeLists.txt` | nothing: bots fetch the release tag |

A failed job does not stop the others. Fix the cause and re-run the failed job on the tag; anything already published is skipped.

**Dry run.** `sdk-publish.yml` takes a `dry_run` input on manual runs. It runs the version checks, tests, builds and the crates.io and nuget.org token exchanges, and skips only the publish steps. GitHub only dispatches workflows that exist on the default branch, so this works once the workflow is on `dev`:

```bash
gh workflow run sdk-publish.yml --ref <branch> -f dry_run=true
```

Only SDKs whose version is not on its registry yet get past the version check. PyPI exchanges its token inside the publish step, so only a real release proves the PyPI setup.

### One-time registry setup

Publishing uses trusted publishing (OIDC), so the repository holds no long-lived registry tokens. Each registry must trust the workflow once:

- **PyPI:** on the `the0-sdk` project, open Manage, then Publishing, and add a GitHub publisher with owner `alexanderwanyoike`, repository `the0`, workflow `sdk-publish.yml`, and no environment.
- **crates.io:** on the `the0-sdk` crate, open Settings, then Trusted Publishing, and add a GitHub publisher with owner `alexanderwanyoike`, repository `the0`, workflow `sdk-publish.yml`, and no environment.
- **nuget.org:** from your username menu, open Trusted Publishing and add a policy owned by the account that owns `The0.Sdk`, with repository owner `alexanderwanyoike`, repository `the0`, workflow file `sdk-publish.yml`, and no environment. Then add a repository variable (Settings, Secrets and variables, Actions, Variables) named `NUGET_USER` holding that account's nuget.org username (the profile name, not the email address).
- **GitHub Packages:** nothing to do. The job publishes with the workflow's own `GITHUB_TOKEN`, and Maven packages inherit the repository's permissions.
- **npm:** already set up. `the0-node` and `the0-react` trust `sdk-npm-publish.yml`, so that file must never be renamed.

## Communication

- **Discord**: [Join our community](https://discord.gg/8xpMh3RR3) - `#contributors` channel
- **GitHub Issues**: For bugs and feature requests
- **GitHub Discussions**: For questions and general discussion
- **Pull Requests**: For code review and technical discussion

Response time expectations:
- Bug reports: 24-48 hours
- Feature requests: 1 week
- Pull requests: 48-72 hours
- Questions on Discord: Best effort, community-driven

## Recognition

Contributors are recognized in:

- **README.md** contributors section
- **Release notes** for significant contributions
- **GitHub insights** automatically tracks contributions

We deeply appreciate every contribution, large or small!

## License

By contributing to the0, you agree that your contributions will be licensed under the [Apache License 2.0](LICENSE).

---

**Thank you for contributing to the0!** Your efforts help build a better platform for algorithmic trading.
