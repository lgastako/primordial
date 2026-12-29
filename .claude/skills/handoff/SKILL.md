---
name: handoff
description: Wrap up this session and write a short blurb to continue from in a new one.
disable-model-invocation: true
argument-hint: "[what the next session should focus on]"
---

The user is going to end this session and begin a new one, to start with a fresh context.
The new session will know only what is in the repository, in `git bug`, and in the blurb you write.
Don't start any new work.

If the user said what comes next, it is here: $ARGUMENTS

1. **Commit anything you have outstanding**, following the rules in `CLAUDE.md`. If something is
   unfinished or its tests fail, don't pass it off as done: say so in the commit message and in the
   blurb. Leave changes that aren't yours alone, and mention them.
2. **Capture anything transient from this session in `git bug` issues, as necessary**: decisions
   and their reasons, bugs noticed but not fixed, ideas put off, approaches that failed. Look
   through the existing issues first (`git bug bug`), and comment on one that fits instead of making
   a new one. Close those that are finished. Skip what the code, the commits or `CLAUDE.md`
   already say; if nothing is left, make no issues.
3. **Write a short, concise blurb** for the user to copy and paste into the next session, to continue
   where we left off. Put it in a code block, as the last thing in your reply. It should say what
   was being worked on and where it stands, what to do next, and the ids of the issues that
   matter. Point to issues, commits and files instead of repeating what they say.

Before the blurb, tell the user in a line or two what you committed and which issues you changed.
