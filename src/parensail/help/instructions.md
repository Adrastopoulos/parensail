# Instructions

Tell the agent how you and your projects work.

## AGENTS.md

`AGENTS.md` in the workspace has the rules of a project. In a subdirectory of a repository, the files of the directories above count too. The one of a subdirectory below is read when the agent works there. `AGENTS.md` beside the settings has your own rules for all projects.

A file can link to other Markdown files of the same project.

## Skills

A skill is a folder `NAME/SKILL.md` with a description. The agent sees the descriptions and loads a skill when it needs it. Skills are in `.agents/skills` of the workspace, in `skills` beside the settings, and in `~/.agents/skills`. `(skills)` lists them.

`:guidance-dir` in the settings names another place for your own files. It replaces both places in your home.

## Rules

A rule is a file `NAME.md` in a folder `rules` beside `skills`. `(rules)` lists them. Its YAML front matter says when it counts:

- `alwaysApply: true` adds it to every chat.
- `description` lists it, and the agent loads it when it fits.
- `condition` is a regular expression, or a list of them. A cell that matches is held once, so that the agent reads the rule first. This works only in your own files, not in those of a project.
