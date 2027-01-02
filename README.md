<p align="center">
  <img src="assets/banner.png" width="750" alt="dojo.el">
</p>

<p align="center">
  <strong>AI can write your code. Dojo helps you stay able to write it yourself.</strong>
</p>

<p align="center">
  <a href="#how-it-works">How it works</a> ·
  <a href="#try-it-offline">Try it</a> ·
  <a href="#setup">Setup</a> ·
  <a href="#keys">Keys</a> ·
  <a href="#reference">Reference</a> ·
  <a href="VISION.md">Vision</a>
</p>

Name anything you want to learn, in any language. Dojo turns it into a short
coding exercise, a *kata*, with instructions, starter code and tests. You solve
it by hand in Emacs, then return to the exact line you left.

![Dojo in Emacs with instructions on the left and a C solution and tests on the right](assets/kata.png)

## How it works

1. **Ask.** Press <kbd>C-c k n</kbd> and type a topic, such as “Borrowing in Rust”
   or “Joins in SQL”.
2. **Solve.** Write the solution and run the tests with <kbd>C-c k t</kbd>. Katas
   start small: one idea, about five minutes.
3. **Compare.** Submit with <kbd>C-c k s</kbd>, then see the best solution beside
   yours with <kbd>C-c k S</kbd>.
4. **Continue.** Press <kbd>C-c k n</kbd> <kbd>RET</kbd> for the next step. Dojo
   chooses it from what you have solved.

**Stuck?** <kbd>C-c k m</kbd> gives you a hint, not the answer. After three hints
you can read the solution, then write it from memory.

**Don't understand a word or an error?** With
[gloss.el](https://github.com/sk4rd/gloss.el), mark it and run `M-x gloss-ask`.
Dojo asks Gloss to give hints while the kata is unsolved.

**Want to practice a change you're reviewing?** With Dojo loaded, press
<kbd>C-c h K</kbd> on a pending [Golem](https://git.sk4rd.com/miko/golem.el)
hunk to start a kata from that code. Dojo sets `golem-inhibit` in the
exercise buffers until you clear the kata.

**Too hard?** <kbd>C-c k e</kbd> gives you a smaller kata and keeps the first one
for later.

**Every kata is checked before you see it.** The starter code must fail the
tests and a hidden solution must pass them.

**Your project stays yours.** Dojo never changes your project files. It sends
project code only if you select it. A hint request includes your solution, the
tests, their output and your recent hints. Tests run in a sandbox without network.

## Try it offline

You need Linux, Emacs 29.4 or later, [Bubblewrap](https://github.com/containers/bubblewrap)
(`bwrap`) and a C compiler (`cc`). Emacs 29 also needs `transient` 0.7.2 or later
from GNU ELPA. This sample kata needs no AI and leaves your Emacs config alone.

```sh
git clone https://github.com/sk4rd/dojo.el
cd dojo.el
emacs -Q -L . -l dojo -f dojo-bind-default-keys -f dojo-start-sample-kata
```

Press <kbd>C-c k t</kbd>. The tests fail on purpose, and your job is to make them
pass.

## Setup

**1. Install Dojo.** Clone it into your Emacs directory, here `~/.emacs.d`:

```sh
git clone https://github.com/sk4rd/dojo.el ~/.emacs.d/site-lisp/dojo
```

Add this to your `init.el`:

```elisp
(add-to-list 'load-path (expand-file-name "site-lisp/dojo" user-emacs-directory))
(require 'dojo)
(dojo-bind-default-keys)
```

**2. Add an AI.** Install [`clankers.el`](https://github.com/sk4rd/clankers.el#setup) the
same way. It connects Dojo to what you already have:

- **A subscription:** the `claude`, `codex`, `opencode` or `agy` command, signed in.
- **An API key:** OpenAI, Anthropic, Gemini, DeepSeek, Mistral, Groq or OpenRouter.
- **A model on your computer:** Ollama, LM Studio or llama.cpp.

**3. Connect.** Restart Emacs and press <kbd>C-c k -a</kbd> to choose the AI. Then press
<kbd>C-c k n</kbd> and start your first kata.

## Keys

<kbd>C-c k</kbd> opens a menu with every command, so you don't need to memorize these.

| After <kbd>C-c k</kbd> | Action |
| --- | --- |
| <kbd>n</kbd> | Start a kata |
| <kbd>t</kbd> / <kbd>s</kbd> | Run the tests / submit |
| <kbd>m</kbd> | Get a hint |
| <kbd>e</kbd> | Too hard: get a smaller kata |
| <kbd>p</kbd> | Pause for a short drill on one concept |
| <kbd>S</kbd> | Show the solution, after three hints or after you submit |
| <kbd>!</kbd> | Challenge a test that looks wrong |
| <kbd>1</kbd> / <kbd>2</kbd> / <kbd>3</kbd> | Show Instructions / Output / Mentor |
| <kbd>R</kbd> | Reset the solution |
| <kbd>q</kbd> | Return to where you were |
| <kbd>k</kbd> | Open the log of all your katas |
| <kbd>-a</kbd> | Choose the AI, account, model, effort and speed |
| <kbd>-s</kbd> | Change the size of new katas |

After you submit, <kbd>P</kbd> asks for a review, <kbd>f</kbd> for a follow-up kata
and <kbd>a</kbd> for pointers on using the skill in your project.

## Reference

<details>
<summary><strong>Languages</strong></summary>

C, C++, Rust, Go, Python, JavaScript, TypeScript, SQL, Nix and Emacs Lisp are
set up. You need the language's own tools on `exec-path`, for example `rustc` and
`cc` for Rust or `sqlite3` for SQL. Dojo does not use Cargo.

If a language has an interpreter of the same name, Dojo runs the test file
directly, for example `ruby tests.rb`. Add any other language yourself:

```elisp
(add-to-list 'dojo-workspace-languages
             '("haskell" "Haskell" ("haskell-test" ("hs") ("runghc" test))))
```

The symbols `solution` and `test` stand for the two file names.

Tests run on temporary copies. Tools in your home directory, for example from
rustup, nvm or pyenv, are mounted read-only. If a tool needs more files, add
their directory to `dojo-sandbox-extra-directories`. A test step can take 10
seconds (`dojo-test-timeout-seconds`), or 60 while Dojo checks a new kata
(`dojo-check-timeout-seconds`).

</details>

<details>
<summary><strong>What the AI sees</strong></summary>

- **For a new kata:** your request, any code you selected, and the language,
  title and result of your 12 newest katas.
- **For help with a kata:** its instructions, your solution, the tests and their
  output. A hint also includes your six latest hints.
- **For a follow-up or project pointers:** your note on the kata you solved and your
  original request, with your answers to questions about it. Pointers also send the code
  you selected and the relative path of the file you came from.

The AI gets no tools, so it cannot read your files or run commands.

</details>

<details>
<summary><strong>Kata size and the log</strong></summary>

Set `dojo-exercise-size` to `small` (about 5 minutes), `medium` (10-25) or
`large` (25-45). <kbd>C-c k -s</kbd> changes it for this Emacs session.

If you work somewhere else while a kata is made, the mode line shows
**Kata ready**. Press <kbd>C-c k o</kbd> to open it.

In the log, <kbd>RET</kbd> resumes a kata or tries a cleared one again,
<kbd>o</kbd> reopens it as you submitted it, <kbd>TAB</kbd> shows notes and
<kbd>e</kbd> opens the Org file. The log marks edited tests and solutions you
read. A new attempt never changes the earlier one. Only active time counts,
and the clock stops after five idle minutes (`dojo-idle-minutes`). Everything
lives under `dojo-directory`, usually `~/.local/state/emacs/dojo/`.

</details>

<details>
<summary><strong>Accounts, keys and limits</strong></summary>

<kbd>C-c k -a</kbd> also adds a second account of the same company, changes an API key and
turns on fast mode where the AI has one. Keys are saved in your desktop keyring if you
agree, never in a plain file. Your choice counts for Dojo only and stays after a restart.
`M-x clankers-menu` sets the AI for every package that uses Clankers.

If an AI reaches its limit or fails, press **[Continue]** in Mentor to try again, sign in
or send the same question to another AI.

The [Clankers README](https://github.com/sk4rd/clankers.el#choose-your-ai) explains each AI
and how to add your own server.

</details>

<details>
<summary><strong>Run Dojo's own tests</strong></summary>

The core suite runs without AI packages. The Rust and SQL integration tests
run when `rustc` and `sqlite3` are available, respectively.

```sh
emacs -Q --batch -L . -l test/dojo-test.el \
  -f ert-run-tests-batch-and-exit
```

For the full suite, also install Python 3, `rustc` and `sqlite3`, and add Clankers. A
small program plays the AI, so you need no account.

```sh
emacs -Q --batch -L . -L ../clankers.el \
  -l test/dojo-test.el -l test/dojo-ai-test.el \
  -f ert-run-tests-batch-and-exit
```

</details>

[MIT license](LICENSE)
