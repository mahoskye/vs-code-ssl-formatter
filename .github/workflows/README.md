# GitHub Actions Workflows

This directory contains automated CI/CD workflows for the SSL VS Code Extension.

## 🔄 Workflows

### 1. CI (Continuous Integration) - `ci.yml`

**Triggers:**
- Push to `master`
- Pull requests to `master`

**What it does:**
- Tests on multiple platforms: Ubuntu, Windows, macOS
- Tests on Node.js versions: 22, 24
- Runs linting, compilation, and unit and integration tests
- On Linux: checks the grammar matches ssl-style-guide (`npm run check:grammar`)
  and that there are no unused files, exports or dependencies (`npm run knip`)
- Checks for console.log in production code
- Checks for TODO/FIXME comments
- Packages every platform target (`scripts/package-platforms.mjs`),
  smoke-tests the linux-x64 vsix in a clean VS Code profile, and
  uploads all packages as artifacts

**Status Badge:**
```markdown
![CI](https://github.com/mahoskye/vs-code-ssl-formatter/workflows/CI/badge.svg)
```

### 2. Publish - `publish.yml`

**Triggers:**
- Automatic: When a GitHub release is published
- Manual: Via workflow dispatch in GitHub Actions UI

**What it does:**
- Refuses to run for pre-releases, and refuses to publish if the
  release tag does not match the `package.json` version
- Runs lint, compile, and unit tests before publishing
- Packages every platform target plus the universal fallback,
  smoke-tests the linux-x64 vsix, and uploads the packages as artifacts
- On a release, a second job publishes those exact files to the VS Code
  Marketplace. A manual dispatch stops after packaging.

**Setup Required:**
Publishing uses the Marketplace's
[Trusted Publishing](https://code.visualstudio.com/api/working-with-extensions/publishing-extension),
so there is no token to store or renew. The `mahoskye` publisher needs one
policy, created at https://marketplace.visualstudio.com/manage under
**Trusted Publishing**:

| Field | Value |
| --- | --- |
| Repository owner | `mahoskye` |
| Repository | `vs-code-ssl-formatter` |
| Workflow | `publish.yml` |
| Environment | empty |

The policy names the workflow file, so renaming `publish.yml` or giving the
publish job a GitHub environment means updating the policy too.

**To Publish:**
1. Update version in `package.json`
2. Create a new GitHub Release with a tag (e.g., `v0.4.1`)
3. Workflow runs automatically and publishes to marketplace

### 3. CodeQL Security Scan - `codeql.yml`

**Triggers:**
- Push to `master` branch
- Pull requests to `master` branch
- Weekly on Mondays at 00:00 UTC

**What it does:**
- Analyzes code for security vulnerabilities
- Detects common coding errors
- Reports found issues in Security tab

## 📊 Viewing Results

### CI Status
- View test results in the "Actions" tab of your GitHub repository
- Each commit/PR will show a checkmark (✅) or X (❌)

### Artifacts
- After CI runs, download the packaged `.vsix` file from the workflow run
- Useful for testing before official release

### Security Alerts
- View CodeQL results in the "Security" > "Code scanning" tab
- GitHub will create alerts for any issues found

## 🛠️ Local Testing

Before pushing, ensure all checks pass locally:

```bash
# Run the same checks as CI
npm run lint
npm run compile
npm run test:unit

# Check for console.log
grep -r "console\.log" src/ --include="*.ts" --exclude="**/logger.ts"

# Check for TODOs
grep -r "TODO\|FIXME" src/ --include="*.ts"
```

## 🚀 Manual Package Creation

To create a VSIX package locally:

```bash
# Package the extension (uses the repo's pinned @vscode/vsce)
npm run package

# This creates a .vsix file you can install manually in VS Code
```

## 📝 Notes

- CI runs on all platforms to catch platform-specific issues
- Matrix testing ensures compatibility across Node.js versions
- The publish workflow needs the Trusted Publishing policy described above
- All workflows use `npm ci` for faster, reproducible installs
- Artifacts are retained for 30 days
