import { releaseSubject } from './release-follow.mjs';

// The first four lines are the existing .served format. Attach only short
// public Rax changes from this deployment, never a full repository log.
export function releaseRecord(git, previous, sha) {
  const latest = git('show', '-s', '--format=%H%n%cI%n%an%n%s', sha);
  if (!/^[a-f0-9]{40}$/.test(previous) || previous === sha) return latest;
  try {
    git('merge-base', '--is-ancestor', previous, sha);
    const log = git('log', '-20', '--format=%s', previous + '..' + sha, '--', 'rax/');
    const subjects = [...new Set(log.split('\n').map(releaseSubject).filter(Boolean))].slice(0, 4);
    return [latest, ...subjects.map(subject => 'Rax: ' + subject)].join('\n');
  } catch {
    // Shallow checkout or rollback. The served tip still names this build.
    return latest;
  }
}
