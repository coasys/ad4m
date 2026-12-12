#!/usr/bin/env node
// The Android versionCode and iOS build number of a release version, for scripts/build-we.sh.
// Android installs an update only over a lower versionCode, and TestFlight takes each build number
// once, so the number has to grow with the version: 0.13.1-staging.27 < 0.13.1 < 0.13.2-staging.1.
//
//   node scripts/we-version-code.cjs <version>

/** `major * 10^8 + minor * 10^6 + patch * 10^4 + n`: n is the prerelease number, 9999 for a final. */
function versionCode(version) {
  const match = /^(\d+)\.(\d+)\.(\d+)(?:-[0-9A-Za-z-]+\.(\d+))?$/.exec(version)
  if (!match) {
    throw new Error(`no version code for '${version}': expected x.y.z or x.y.z-<name>.<number>`)
  }
  const [major, minor, patch] = match.slice(1, 4).map(Number)
  const prerelease = match[4] === undefined ? 9999 : Number(match[4])
  // 20 is the last major whose codes stay under Android's limit of 2100000000.
  if (major > 20 || minor > 99 || patch > 99 || prerelease > (match[4] === undefined ? 9999 : 9998)) {
    throw new Error(`no version code for '${version}': a part is out of range`)
  }
  return major * 100000000 + minor * 1000000 + patch * 10000 + prerelease
}

module.exports = { versionCode }

if (require.main === module) {
  try {
    console.log(versionCode(process.argv[2] ?? ''))
  } catch (error) {
    console.error(`we-version-code: ${error.message}`)
    process.exit(1)
  }
}
