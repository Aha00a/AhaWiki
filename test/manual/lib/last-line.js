// The line a harness ends with: it sums up the ones before it, and says that all of them have run.
// scripts/harnesses.mjs waits for it. For a page that prints its checks in one go, a line that
// starts with PASS or FAIL for each: `result.textContent = withLastLine(out).join('\n')`.
window.withLastLine = (lines) => {
    const checks = lines.filter((line) => /^(PASS|FAIL) /.test(line));
    const failed = checks.filter((line) => line.startsWith('FAIL')).length;
    return [...lines, failed ? `FAIL — ${failed} of ${checks.length}` : `PASS — ${checks.length} checks`];
};
