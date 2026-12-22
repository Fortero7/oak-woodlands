### Git Notes
Run these in the RStudio Terminal tab, not the R Console.

### Before Starting Work
```bash
git pull
```

### Before Leaving
```bash
git add -A
git status
git commit -m "Describe what changed"
git push
```

- `add` chooses the changes to save, and `-A` means all of them.
- `status` lists what will be committed.
- `commit` saves a snapshot on this computer.
- `push` sends it to GitHub.

### Checking Things
```bash
git status
git diff
git log --oneline -10
```

- `status` shows which files have changed.
- `diff` shows the changes that haven't been added yet. Press q to exit.
- `log` shows the last 10 commits.

### Undoing Things
Throw away changes to a file since the last commit. This can't be undone.
```bash
git restore path/to/file.R
```

Undo the last commit but keep the changes. Only use this before pushing.
```bash
git reset --soft HEAD~1
```

### If a Push Is Rejected
The other computer pushed changes that this one doesn't have yet. Commit first, then:
```bash
git pull --no-rebase
git push
```

### If There Is a Merge Conflict
Both computers changed the same lines. Git marks them in the file with <<<<<<<, =======, and >>>>>>>.

1. Open the file and keep the version I want.
2. Delete the three marker lines.
3. Commit and push as usual.