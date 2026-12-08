# Contributing to CapyScheme

Thanks for wanting to contribute! CapyScheme is a Scheme runtime written in Rust, and like its namesake, it is a calm, friendly creature that will nevertheless bite if provoked.

Here's how to make everyone's life (and your PR) go smoothly.

## The Short Version
- Be a decent human being.
- Understand the code you submit.
- Open a PR.
- Receive feedback without being a jerk.

## House Rules

### 1. No bigotry
No racism, sexism, homophobia, transphobia, xenophobia, ableism, or any other flavor of "some people are worth less than others."

This is not a debate club. We will not "hear you out," and we have no patience for sealioning or "just asking questions." Your PR could make the JIT ten times faster and you will still get shown the door.

### 2. Leave culture-war politics at the door
Keep right-wing, reactionary, or discriminatory politics out of issues, PRs, commit messages, code comments, and discussions. If your worldview depends on someone else having fewer rights, this is not the project for you, and no amount of code will change that.

This also goes for ideological purity tests about tools or workflows. Everyone else: you're welcome here.

### 3. LLM usage: Tools yes, slop no
We aren't luddites, and we don't care which editor, autocomplete, or agent you use to write code. What we do care about is **ownership**. 

If you pasted a prompt into a chat box, hit Enter until it compiled, and opened a PR without reading the diff, go touch grass. We will close it immediately.

If you use an LLM, these rules are non-negotiable:
- **You are the architect.** The design, tradeoffs, and edge cases are yours. A model can type faster than you; it doesn't get to decide what we build.
- **You read every line.** Review your own diff as if a stranger wrote it because in a very real sense, one did.
- **You can defend it cold.** If a maintainer asks *"why did you do it this way?"*, the answer must come from your own head. *"The AI wrote it"* or pasting the question back into a chat window isn't good enough.

You don't need to disclose that you used an LLM, though if asked directly, be honest. If you can't explain your change in your own words, it isn't ready regardless of who or what wrote it.

## How to Contribute

### Reporting bugs
Open an issue including:
- What you did
- What you expected vs. what actually happened
- Your OS, Rust version (`rustc --version`), and CapyScheme commit/version
- A minimal Scheme snippet that reproduces the issue, if possible

### Suggesting features
Open an issue first, especially for larger changes. Explain the **problem** you're trying to solve, not just the solution you've already fallen in love with. This saves everyone from a 2,000-line PR that gets politely declined.

### Sending a pull request
1. Fork the repo and create a branch from `stage`.
2. Keep changes focused: one logical change per PR.
3. Add tests for new behavior and bug fixes.
4. Run the build and test suite locally:
   ```sh
   cd pkgs/ && ../stage-2/capy test
   cargo test
   ```
5. Run `cargo fmt` and `cargo clippy` and address their warnings.
6. Open the PR with a clear description of what changed and why.

### Code style
Follow the existing style. When in doubt, match the surrounding code.

### Licensing
By contributing, you agree that your contributions will be licensed under the project's license (**LGPLv3**). Do not submit code you don't have the right to share.