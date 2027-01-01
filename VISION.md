# The vision of dojo.el

Dojo helps you build your own coding skill by hand, in a time when an agent
could write the code for you. It is for everyone who uses Emacs on Linux. You
bring your own API key or your own subscription.

## The loop

1. **Ask.** One command, any topic, any language. Katas start small, and
   <kbd>RET</kbd> takes the next step in your latest topic. Dojo sends the titles
   and results of recent katas, and code only if you select it. If the language
   is not clear, Sensei asks.
2. **Check.** Dojo runs the kata before you see it. The starter code must fail
   the tests. A hidden reference solution must pass them. Sensei gets one
   chance to correct a bad kata.
3. **Practice.** You work in one tab. If you do something else when the kata is
   ready, Dojo waits until you open it.
4. **Get help.** If the kata is too hard, one key gives you a smaller one and
   keeps the first for later. If you are stuck, you get hints. First a guiding question, then an unrelated example, then an
   outline in plain English. After that you can read the solution. Dojo then
   closes it, and you write it from memory. A short concept drill can pause the
   kata.
5. **Finish.** The tests pass and you submit. Then you can see the best
   solution beside yours. A review, pointers for your project and a follow-up
   kata are optional.
6. **Return.** You go back to the exact line you came from, and you write the
   real code yourself.

## The log

There is one log for all projects. It shows your notes, active minutes and the
total number of katas you cleared. It marks edited tests and solutions you read.
You can reopen a cleared kata as you submitted it, or try it again from the
start. Drills do not count toward the total.

## Always true

- Dojo never changes your project.
- Dojo never runs tests outside the sandbox.
- Dojo never deletes your history.
- Dojo never writes the code for your project. Pointers contain no code.

## Not in scope

- macOS and Windows
- Streaks, weekly goals and reminders
- Levels, scores and placement tests
- Automatic warm-up katas, quizzes and spaced repetition
- Scanning your diffs, or tracking if you used what you learned
- Help inside your project files
