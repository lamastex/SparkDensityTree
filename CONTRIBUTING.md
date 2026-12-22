# Contributing to SparkDensityTree

Thank you for your interest in contributing. SparkDensityTree welcomes contributions of every size: a fix, a speed-up,
a test, an example, documentation, a bug report or a question.

## Ways to contribute

- **Report a problem or ask a question** by opening an issue on
  [git.vake.works/lamastex/SparkDensityTree](https://git.vake.works/lamastex/SparkDensityTree) or on the GitHub mirror,
  [github.com/lamastex/SparkDensityTree](https://github.com/lamastex/SparkDensityTree).
- **Propose a change** by opening a pull request on either. Small, focused pull requests are reviewed fastest.
- **Pick up open work** from [`ROADMAP.md`](ROADMAP.md); [`docs/EXAMPLES.md`](docs/EXAMPLES.md) shows how to run the
  examples on your own cluster.

## Development

- Toolchain: Scala 2.12, Spark 3.1, JDK 11, sbt. `sbt test` must pass before a pull request is reviewed.
- The shared test vectors in `src/test/resources/l1mde/vectors` are the contract between the Scala library, the
  Haskell reference (`src/main/haskell`) and the Lean library ProveDog, which writes them. They are not edited from the
  Scala side; a change that needs new vectors says so in its pull request.
- Match the existing style: types stay close to the mathematics they implement, an exact decision is never made by a
  floating-point comparison, and a bad input is a refusal returned as a value. See
  [`docs/TRACEABILITY.md`](docs/TRACEABILITY.md) for how the code is organised.
- A performance change must not change any output: the specs and the vectors are the check.

## Developer Certificate of Origin (DCO)

Every commit must be signed off, certifying that you wrote it or otherwise have the right to submit it under the
project's licence, as set out in the [Developer Certificate of Origin](https://developercertificate.org):

```
git commit -s
```

This adds a line `Signed-off-by: Your Name <your.email@example.com>` to the commit message. Pull requests with
commits that are not signed off cannot be merged. There is no Contributor License Agreement.

## Authorship and the use of tools

This project adopts the following rules, in the words of the projects that wrote them.

**The contributor is the author.** From [LLVM's AI Tool Use Policy](https://llvm.org/docs/AIToolPolicy.html):

> "[C]ontributors can use whatever tools they would like to craft their contributions, but there must be a human in
> the loop. Contributors must read and review all AI-generated code or text before they ask other project members to
> review it. The contributor is always the author and is fully accountable for their contributions."

**Only a person signs off.** From the Linux kernel's
[AI Coding Assistants](https://docs.kernel.org/process/coding-assistants.html):

> "AI agents MUST NOT add Signed-off-by tags. Only humans can legally certify the Developer Certificate of Origin
> (DCO)."

The person submitting is responsible for reviewing all tool-generated work, for licence compliance, for adding their
own `Signed-off-by`, and for the whole contribution.

**No tool acts on its own.** LLVM's policy "bans agents that take action in our digital spaces without human
approval"; so does this project, for commits, pull requests, issues and comments alike.

**Nothing is attached to a contribution.** From the [Apache License 2.0](LICENSE), Section 5:

> "Unless You explicitly state otherwise, any Contribution intentionally submitted for inclusion in the Work by You to
> the Licensor shall be under the terms and conditions of this License, without any additional terms or conditions."

A contribution prepared with any tool is accepted only if, in the words of the
[ASF Generative Tooling Guidance](https://www.apache.org/legal/generative-tooling.html), "[t]he terms and conditions
of the generative AI tool do not place any restrictions on use of the output that would be inconsistent with the
[Open Source Definition](https://opensource.org/osd), and grant the contributor sufficient rights in the output to
license it" under the Apache License 2.0.

**Tools are not credited.** Commit messages, file headers and `AUTHORS` name people and the legal entities they
contribute for. No tool, of any kind, is named as an author, co-author or contributor, and commits carry no line
crediting one.

## Licence

SparkDensityTree is licensed under the [Apache License, Version 2.0](LICENSE). By submitting a contribution, you agree
that it is licensed under the same licence (Section 5 of the licence). You keep the copyright of your contribution;
new files carry the header used throughout the project, and contributors are listed in [`AUTHORS`](AUTHORS).

If you contribute on behalf of, or while employed by, an organisation, make sure you have the right to do so; the
sign-off is your certification of that right.
