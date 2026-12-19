# Branching strategy

- `main` is protected: changes arrive only through a pull request from `development`.
- `development` collects finished tasks, one pull request per task.
- Each task lives in its own branch `task-N`, created from `development`.

## Workflow for a task

    git checkout development
    git pull origin development
    git checkout -b task-N
    # work, commit
    git push -u origin task-N
    gh pr create --base development --head task-N --title "Task N"

After the pull request is merged into `development`, start the next task from the updated `development`.

## Release to main

    gh pr create --base main --head development --title "Merge development into main"
