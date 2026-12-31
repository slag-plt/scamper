<!--
The patch notes students are shown the first time they open a new version of
Scamper (issue #306). This file is the data; src/app/web/patch-notes.ts only
parses it.

The format is the whole specification:

  - `# <version>` starts an entry. `# next` is the one notes accumulate
    under before a release has been named.
  - `> <text>` directly under a heading is that release's optional headline.
  - `- <text>` is one note. One per pull request, one sentence, written for
    a student in terms of what they will notice.

Anything else -- blank lines, this comment -- is ignored, so there is no
punctuation to get wrong. That is the point: .gitattributes merges this file
by union so concurrent pull requests append side by side, and a bullet cannot
collide into a syntax error the way an array element could.

Despite the .md name, THE TEXT OF A NOTE IS NOT MARKDOWN. PatchNotesModal.vue
renders each one with `{{ item }}`, plain-text interpolation with no Markdown
pass, so a code span or a link would be shown to students verbatim, backticks
and all -- which is what happened to the 4.1.1 notes. Name procedures bare.
test/regressions/patch-notes-plain-text.test.ts pins this.

Order does not matter within an entry. See docs/releasing.md.
-->

# next

- An account can now hold up to 500 projects, 1,000 files in each of them, and 250 MB in all with the earlier versions of your files, and Scamper tells you when there is no more room and how to make some.
- You can type your program as soon as you have made a new file, and a file that you rename or copy keeps its .scm.
- In your account, File History now has each file as it was before the first edit, and no longer names whoever made that edit for all of the text.
- At most 1,000 files, or 100 MB of them, can be copied at once.
- If your browser blocks cookies, signing in now tells you so instead of seeming to do nothing.
- With no file open, Scamper now offers to start a new program, open an example or upload a file, and it tells you when your files are saved only in this browser.
- When you sign in, your program now stops and all panels are hidden until you are done, so that no program can see your password.
- When your program runs again, the output now stays where you had scrolled to, and a screen reader says how many results and errors there were.
- When your program uses a name that is not defined, the editor and the output now both say which import has it, such as (import image).
- What is wrong with your code is now listed in a Code Problems pane under it, and the output of your last working run stays until your code can run again.
- If Scamper cannot be loaded, as when your connection drops for a moment, it now says so and lets you reload, instead of staying blank.
- If you open Scamper in a second tab, you can now go on there with everything you have typed in the first, instead of having to close that one.
- Signing in, or making a file or a project, no longer fails once in a while for no reason after a few quiet seconds.
- If you are signed in on a network that lets Scamper load but blocks its live connection, you can still read, run and download your files but not edit them, and the file drawer says so.
- In Chrome and Edge, a letter typed on a line too wide for the editor no longer lands in the wrong place now and then.
- A program can no longer run JavaScript, which could have acted in your name when you opened a program that somebody else wrote.
- In a private window where Scamper cannot keep files, it now says so and asks you to sign in to reach the files in your account, instead of loading forever.
- In a private window where Scamper cannot keep files, it now says so instead of loading forever, and lets you sign in to reach the files in your account, or work without saving until you download your files or sign in to keep them.
- In a private window where Scamper cannot keep files, it now says so instead of loading forever, and lets you sign in to reach the files in your account, or work without saving, with a button to download your files.
- A click on a tile, or on the name of a group, now opens a preview of all its files that follows each keystroke without telling the group, and Open to Edit there opens their project to help them in it.
- The page of a lab now shows a tile for each group that follows what they type, at the place where they type it, and names the groups that have not edited anything for five minutes.
- In a lab, the preview of a group now also shows each student's email address, since everyone can choose the name that others see.
- Instructors have a new page, Labs, to make a lab from one of their projects, send its link to their students, and see what each of them has started.
- Your instructor can send you a link to a lab, which gives you a project of your own with the lab's files.
- In a project that others edit too, File history now says who edited the file before each version.
- File history now keeps the last 200 versions of each file in your account instead of 50, lists them under a heading for each day, and lets you move between them with the arrow keys.
- When others have the same file of a project open, you now see their names at the top right, and in the text where they are typing and what they have selected.
- You can now share a file from Scratch: click Share at the top right while it is open, and Scamper moves it into a project of its own, with copies of the files that it imports.
- You can now work on a project together: click Share at the top right of any project but Scratch to make a link, and whoever follows it and signs in sees your changes as you type, and you see theirs.
- When you sign in, Scamper now offers to copy the projects that you made in this browser into your account, and Copy to Project in the File menu puts a copy of the open file into another project.
- A new project is no longer lost if you press Create while the page with your projects is still loading.
- Your files can now be in projects, such as one for each lab: click Projects at the top right to make one, and find your files from before in the project Scratch.
- Export All as Zip now keeps files in other text encodings, such as one saved by an older spreadsheet, exactly as they are.
- If you are signed in and the server does not answer when you reload Scamper, it now says so and keeps trying, instead of showing the files that are only in your browser.
- If you are signed in, you can now have Scamper open in several tabs at once, even on the same file.
- After ten wrong passwords in a row you now wait a little before each further try, and everyone signs in once more after this update.
- You can now change your password, and the name that others see: choose Your Account in the File menu, or click your name at the top of the Projects page.
- If you are signed in and the connection fails for a moment while Scamper opens, it now tries once more before it shows the files that are only in your browser.
- Losing the connection no longer interrupts your typing, and a message that opens while you type is not closed by the next space or Enter.
- Imports must now come before everything else in a file, a file that is imported more than once is loaded only once, and a program whose import fails now shows that error and stops instead of carrying on without it.
- The file drawer now shows folders: make one with the new button at its top, use the menu of a folder to add files to it, rename it or delete it, and choose Move to in the menu of a file to put it in a folder.
- The file drawer has a search field that lists the files with your text in their name or contents, and clicking a file found by its contents opens it at the first match.
- Preferences, What's New and the sign-in window now open every time, even after you close them with Esc or by clicking outside them.
- Pressing play twice no longer plays a sound twice, a sound stops when your program runs again, Live Evaluation is now called Autorun everywhere, and Scamper tells you if you can retrieve a file that you are about to delete.
- The View menu can now show lists, pairs, vectors and structs as boxes and pointers, and the new Environment panel draws everything your program defined that way.
- When your changes cannot be saved, such as when the connection drops, your file now stays open instead of losing them when you open, rename or upload a file, and closing the file or signing out asks first.
- Greatly sped up function contract-checking.
- When you stop a program, or Autorun stops one that takes too long, the output now says which statement was running, and a click on that goes to the line.
- File history now says so when the saved versions of a file cannot be loaded, instead of showing none, and asks before it restores a version over a file that is not all text.
- A tree is now shown as a picture, and with set-renderer! from the new renderer library your program can say how its own values are shown, such as a struct as the text or image a procedure makes from it.
- A value too wide for the REPL or the output pane is now broken over several lines, as code is, and the editor's keys for indenting and reformatting code now work at the REPL's prompt too.
- The new procedure (dark-mode?) returns #t when Scamper is in dark mode, so your program can choose colors that suit it.
- If you are signed in, Scamper now notices that a name is taken by a file you just made on another computer, and no longer replaces that file with a new one.
- Colors now appear as small squares, so a list of them fits on one line; rest the pointer on a square to see the color's components.
- An error about a function that never stops calling itself now names the function and shows where that happens, and one about the wrong number of arguments is shorter.
- Output that you cannot see leaves a sign: its tab shows a dot or the number of errors, the errors are counted beside the title Output, and a button takes you to new output below.
- In a trace, pointing at or clicking the name of a function you wrote now shows its definition.
- Names with a hyphen, such as string-append, are now suggested by all that you have typed of them, and Step now also works right after a statement and in a comment behind it.
- When a part of an if, define, lambda, let, cond or other form is missing or left over, the message now says which one, such as that an if has no else-branch.
- An rgb color now prints as a call to rgb, so you can paste it back into your program, and a struct of your own named hsv is no longer mistaken for a color.
- The View menu can now show values as text, so a drawing in the output, the REPL or the Values panel is written as code instead of drawn; the output already there changes without running again.
- map, andmap, ormap and string-map now run four to five times faster on long lists.
- Two new libraries: tree has binary trees and the procedures from the CSC 151 reading, and section fills in some of a procedure's arguments, so (Sf*v - 1) is a procedure that subtracts 1.
- If you are signed in, changes that could not be saved, such as when you were offline, are now kept in the browser and saved to your account the next time you open Scamper there.
- Scenes replace canvases: (scene width height placements) is a picture made from drawings placed with (image-at x y drawing), reactive-scene shows the scene your view returns, and the canvas library, reactive-canvas and animate-with are gone.
- Highlight an expression and choose Show Values to see every value it takes, one row for each call, in a tab beside the output.
- An error now shows the value it was given, which argument was wrong and the call it happened in, and the code it is about is underlined in the editor; click the error to go there.
- The documentation of circle, rectangle and the other shapes now lists the colors they really accept: a color name, or a color made by rgb or hsv.
- Plots now draw rgb and hsv colors instead of black, and take a list of colors for their bars or slices; give them the color itself, since rgb->string and hsv->string now write it as Scheme code, such as (rgb 255 0 0 255).
- hsv->rgb now rounds to the nearest color rather than down, the new procedure value->string gives any value as text, and the image library has new procedures for colors, such as rgb->hex, hex->rgb, color-red and color-equal?.
- The REPL button now reloads a REPL that is already in view, and a new file starts out with the .scm suffix.
- The main button of a message, such as OK, stays readable when the mouse is on it.
- The list of keyboard shortcuts now says how to leave the editor without a mouse: press Esc and then Tab, or Ctrl+M to have Tab always move on, and a screen reader now also says which file you are in.
- If you use Scamper with the keyboard, answering a message no longer takes you to the top of the page: you are back where you were, or at the file you renamed or moved.
- A whole class can now sign in at the same moment, and nobody who is signed in is shown as signed out because many others opened Scamper just then.
- In a Gradescope autograder, (gradescope-test-suite tests 0.99) now scores a submission by the fraction of tests passed, up to the limit given.
- A program that never finishes no longer freezes the page, so Autorun and example checks can stop it.
- with-handler now accepts a library procedure such as string-length as its handler, and a handler that cannot take the message is reported as an ordinary error instead of ending your program.
- sort and equal? now work on very long lists, which used to stop with a call stack error.
- equal? now gives an answer for values that contain themselves, and a map keeps the key "__proto__" whichever procedure puts it there.
- You can drag a file onto a folder in the file drawer to move it there, and drop files from your computer onto a folder to upload them into it.
- The image library is now four, and importing image still gives you all of them: color, drawing, scene, and image for what works on any image; image-width, image-height, image-color, image-recolor, image-description and describe-image are gone, so use drawing-width, drawing-height, drawing-color, drawing-recolor and drawing-description instead.
- rotate no longer adds empty space around a drawing, so rotated shapes sit closer to their neighbors and may move a little in pictures you already have.
- list-take, list-drop and list-tail now report a count that is negative or more than the length of the list, instead of using what is there, so write (list-take l (min 10 (length l))) for at most ten elements.
- Error messages now show values as Scamper code, ex. (pair 1 2) when you call a pair as a procedure, and cut long ones short.
- Files can now be in folders: a program can save a file such as notes/hello.txt and read it back, and an import is looked up next to the file that it is in.
- The notebook view is gone; every file now opens as its source with the output beside it.
- A function from a file you import now uses the libraries and files that its own file imports, rather than the ones your program does, so each file must import everything it uses.
- When something goes wrong with a file, Scamper now tells you in a message you can close instead of covering the whole page, and the sidebar shows when your changes are not saved.
- A file can now export a name that it imported, so one file can pass on what several others define, and exporting a name that is not defined is now an error when the file is imported.
- A file with the same name as a library, such as image, no longer makes the editor say that the names of that library are undefined.
- Preferences has a new Vim keys setting, off to begin with, which gives the editor the modes and commands of the Vim editor.
- A new Debug Console in the View menu shows what your program passes to probe, a new function that prints a value and returns it, so you can wrap it around any part of an expression; and a button now works when it is made by another button, or by a file that you import.
- Suggestions, warnings, documentation, jumping to a definition, and the syntax tree now keep working while your code has a syntax error, and a missing bracket or quote is marked where it was left open.
- Documentation in the editor, and jumping to a definition, now go by what a name means in your program, so your own circle is no longer described as the library's, and hovering over a name tells you if its import is missing.
- More values print properly: a map or struct with fields named tag and range, a sound sample, which now shows its length, and a value that contains itself or is hundreds of levels deep; and with-file says so plainly when it cannot read a file.
- Stepping through a call to map, filter, reduce, fold, andmap, ormap, vector-map, vector-filter, compose or |> now shows how it gets its result, instead of jumping straight to it.
- A match or let pattern can now take apart a whole list with (list x y), or a vector with (vector x y).
- News from the people who run your Scamper server, such as when it will be down, now shows in a line at the top of the page, which you can hide.
- The editor now warns about a pattern that can never match, such as (cosn x y) with its name misspelled or (cons x) with a part missing.
- A trace no longer mixes up two variables with the same name, such as a parameter of a lambda and a definition at the top of your program.
- If you are signed in, a file left open on one computer no longer overwrites newer work from another: Scamper shows you the newer version, and if you changed the file in both places it keeps both.
- Copying your files from this browser into your account now includes pictures and sounds, and tells you if a file could not be copied.
- With no file open, typing a quote no longer adds it to the message in the editor.
- If your connection fails while you rename or delete a file, its saved versions are no longer left behind.
- A program that reads or writes the file it is in now works with the text in your editor.
- If you are signed in, the top of the page now says whether your changes are saved, still being saved, or not saved yet.
- If you are signed in, you can now have the same file open on several computers at once, and each shows what you type on the others as you type it.
- The link to a shared project says whose project it is, and you join it with a button.

# 4.11.0

- The new tree button shows your program's syntax tree in its own window, as an outline you can explore with the arrow keys or a screen reader, with a written description, or as a diagram.

# 4.10.0

- New predicates: (member? v lst) returns #t iff v is in lst; (true? v) and (false? v) return #t iff v is #t and #f, respectively.

# 4.9.0

- Map display syntax is now unified with literal syntax, ex. {"a" 1 "b" 2}, and make-hash takes a variable number of arguments, interpreted as key-value pairs.
- Enhanced checks to determine if a value binding is a function for the purposes of docstring warnings.
- New predicate and helper procedures: (non pred) negates pred; (vector-of pred) checks whether its input is a vector whose elements satisfy pred; (vector-copy ...) creates a copy of (a part of) the input vector; (cons? v) asks whether a value is a non-empty list.
- Updated reported location of error messages in guards of derived conditional expressions.
- Fixed a bug where the output of mutating functions (e.g., mutating vector) did not correctly report pre- and post-update contents.
- The color documentation now warns that darkgray is lighter than gray, as CSS defines it, and points to dimgray for a gray that really is darker.
- A trace no longer skips the step where a call becomes its value, which it used to do for procedures that take optional arguments, such as substring and most of the image shapes.
- A trace of a program that reads a file now shows the step where the read becomes the file's contents, instead of jumping straight to the final answer.
- You may now use British names for colors (e.g., grey, dimgrey and lightgrey work wherever gray, dimgray and lightgray do).
- When a guard is not a boolean, the error now names the form you actually wrote — and, or, cond — instead of blaming if, which you never wrote.
- A cond whose guard is not a boolean now underlines only the clause at fault instead of the whole form, and the same narrowing applies to the operands of and and or.

# 4.8.2

- Programs that work pixel by pixel, such as those using pixel-map, now run noticeably faster.

# 4.8.1

> Reactive animations run smoothly and stay responsive.

- Animations made with reactive-canvas no longer flicker; each frame now appears all at once.
- A reactive program that cannot keep up with its timer, the mouse, or a held key no longer falls further and further behind; it skips ahead instead of replaying everything it missed, so clicks and key presses still land promptly.

# 4.8.0

> Clearer errors when a number is out of range, and two new procedures.

- random now reports an error if the count is not positive, since there is nothing to choose from.
- An error about a map key that is not a string no longer begins with a strange internal name.
- Importing two libraries that share a function, such as canvas and image, no longer warns that a variable is already defined.
- The new string-titlecase capitalizes the first letter of every word in a string and lower-cases the rest.
- id is now available, the identity function, which returns whatever value you give it, for when you need a function that leaves its input alone.
- reduce-left now passes the combining function the accumulated value first and the current element second, matching reduce, so reduce-left of - over 1, 2 and 3 is -4 rather than 2.
- repeat now reports an error when given a negative count, instead of reporting a confusing Javascript error.
- list-ref now reports an error when given a negative index, instead of quietly answering the first element.
- Ctrl-I now re-indents your file on Windows and Linux, where it had been selecting code instead.
- A struct constructor that takes one field now says "expects 1 argument" instead of "expects 1 arguments".

# 4.7.0

- tally and tally-value are now available, counting how many elements of a list pass a test or how many are equal to a given value.
- andmap and ormap are now available, answering whether a test holds for every element of a list or for at least one, and they stop as soon as the answer is known.
- reduce-left is now available, combining a list from the left starting with its first element and passing the combining function the current element first, the way fold-left does.
- make-list, make-vector and make-string now report an error when given a negative length, instead of quietly answering an empty result.
- string->number now takes an optional base, so string->number of "ff" with base 16 is 255 and "1010" with base 2 is 10.
- The documentation for - and / now explains that a single argument gives the negation or the reciprocal.
- The function that squares a number is now called sqr, so it no longer clashes with the square that draws a shape from the image library.
- New eq? and eqv? predicates tell whether two values are the very same object, so two separately created reference cells, vectors, or maps can now be told apart.
- The language reference now explains that a hole is written with exactly two question marks, and that reaching one points at where you wrote it.
- Importing two libraries no longer warns that js-var is already defined.
- Ctrl+; (Cmd+; on a Mac) now adds one semicolon to the front of each selected line and Ctrl+Shift+; takes one away, so you can build up and peel back a two- or three-semicolon comment a layer at a time; Ctrl+/ still toggles as before.
- Code in a reading's hidden preamble no longer shows up in the transcript alongside its output.
- The empty list now shows as null in an embedded reading, matching the editor and the command line.
- An error about calling a function with the wrong number of arguments now names the function and says at least when the function accepts more.

# 4.6.0

- error now reports an error when given more than a message, instead of quietly ignoring the extra values.
- else is now part of the cond form itself and may only be a cond's last clause, so defining it as a name is reported right where you wrote it instead of breaking every later cond.
- integer->char now reports an error when given a number that is not a character's code, instead of reporting a confusing Javascript error.
- substring now reports an error when its start or end is outside the string, or its start comes after its end, instead of quietly trimming the indices or swapping them.
- char-upcase, char-downcase and char-foldcase now leave a character alone when its other case is more than one character, so (char-upcase #\ß) is #\ß rather than a two-letter character no other procedure understood.
- max and min now require at least one number, so (max) reports a plain arity error at your own line instead of quietly answering -Infinity.
- A character like #\zzz that names no character, or a string escape Scamper does not support, is now reported as an ordinary error pointing at it instead of stopping the program with no message.
- A statement that produces nothing, such as vector-set!, no longer leaves an empty gap under it in the notebook view or in a reading.
- Copying the REPL transcript no longer writes the word void for a statement that showed you nothing.
- The comparisons =, <, >, <= and >= still take any number of arguments but now need at least two, as do the character and string comparisons, so (< x) reports an arity error instead of quietly answering #t.
- An error from a struct's accessor or constructor now names that accessor or constructor even when map, filter, sort, or fold is what called it, instead of naming a helper from inside Scamper's library that you never wrote.
- An error about a wrong argument now names the procedure you called, so (not 1) reports not rather than the bare error it used to report, and the name in the message is one you can look up.
- An error about a list now says what the list should hold, so a chart given a list of strings reports expected a list of numbers, and the messages from hsv, tag-set-children! and a bubble chart now name the value that was actually wrong.
# 4.5.0

- An error inside a file you imported now says which file it is in, instead of pointing at a spot in the file you have open.
- string-ref now reports an error when given an index outside the string, instead of returning a nonsense character.
- The number comparisons =, <, >, <= and >= now take any number of arguments, so (< 1 2 3) works the way it already did for characters and strings.
- pixel-map now reports an error when the function you give it does not return a color, instead of quietly producing a blank canvas.
- Stopping a program during an import now stops the imported file too, so it can no longer report an error after the run was cancelled.
- Pressing stop while a program is loading an imported file now really stops it, instead of running that file and carrying on past the import.
- A trace of a define now finishes at the value it binds, and a lambda shows as a step of its own instead of being skipped entirely.
- Selecting text no longer hides the highlight on the line your selection ends on.
- You can now ask whether a value is a function with function?, the same question procedure? answers, under the name the readings use.
- The rex library is clearer at its edges: rex-none names the pattern that matches nothing and is what an empty rex-any-of or rex-char-set gives you, and rex-char-set now takes characters like ^ and - literally instead of as regular expression syntax.
- The documentation search now finds a function from part of its name, so searching for image-save finds image-save!, and what you typed in full comes first.
- You can now use l-s and r-s to make a one-argument procedure out of a two-argument one by fixing its left or right argument, so (r-s expt 2) squares a number and (r-s > 2) tests for greater than 2.
- You can now use add1, sub1, increment, and decrement to add or subtract one, which saves writing a lambda when you pass one of them to map or compose.
- An error about the wrong number of arguments to a function you passed to map, fold, or filter now points at your own line instead of a line inside Scamper's library.
- Calling range or vector-range with no arguments now reports a plain arity error at your own code instead of a message from inside the library.
- Giving sample-node a list instead of a vector now says so, rather than reporting a confusing Javascript error.
- rex-any-of with no regexes now matches nothing at all, instead of matching the empty string everywhere.
- Pressing stop now stops a program that is waiting on a file or an image, instead of letting it continue once the file finishes loading.
- cons now documents that its second argument must be a list, and reports a non-list one in the same words as every other wrong argument.
- The trace step limit now tops out at a number the page can actually survive, and Preferences says how long a large one takes, so raising it can no longer lose your tab.
- An HTML element now prints as [HTMLElement] instead of [Blob: {}] when a program's output is shown as text, such as on the command line or in a copied transcript.
- Type errors now always say which argument was wrong, and call a number that is not whole a floating point number.
- A struct accessor or constructor given the wrong value now underlines that call and names itself, instead of blaming the function that contains it.
- An error raised by a procedure you passed to vector-map, vector-for-each, or compose now points at your own line instead of a line inside Scamper's library.
- Pressing stop during an import no longer prints the import's error afterwards.
- A statement whose value is void, such as one calling vector-set! or ref-set!, now shows nothing in the output pane instead of printing the word void.
- Greyscaling and averaging colors now give whole-numbered components instead of values like 31.999999999999996.
- Giving a plot or dataset function the wrong kind of argument now says which type it expected, rather than reporting a confusing Javascript error.
- any-of, all-of, on-timer and tag-set-children! now say so when given the wrong kind of value, instead of failing later or not at all.
- The documentation for rex-concat and rex-any-of now names the same parameter as their signatures.
- ignore now actually hides the value it swallows, so it no longer splits the output across two lines when it appears inside a larger value.
- The special forms are now described on the Language Reference page under the Help menu, instead of appearing in the function documentation as odd names ending in a sun symbol that could be called and gave wrong answers.

# 4.4.0

- Stepping a statement that never finishes now stops after a set number of steps and tells you so, instead of freezing the page — set that number under Preferences in the Edit menu.
- Every library now says what it is for: the documentation page shows a line about the module you are looking at, and hovering over an import tells you what you just imported.
- You can now step through anything you have typed in the REPL, using the button that appears on it or by right-clicking it.
- Restarting the REPL now keeps the commands you have typed, so the up arrow still brings them back.
- with-dash now works: passing it a list of dash lengths draws a dashed shape instead of raising an error.
- regex is now called with just a pattern, as (regex "colou?r"), rather than requiring a second argument that was never used.
- canvas-get-pixel now works on a canvas — it used to report that it expected a drawing, which is the one thing it cannot take.
- Rotating a drawing that is already rotated no longer adds extra blank margin — two 30-degree turns now measure the same as a single 60-degree turn.
- A pattern match that fails once no longer breaks itself for the rest of the session.
- set-maximum-recursion-depth! now really does raise the recursion limit, so a program that stopped with a max call stack depth error can be given more room — up to 200,000 — instead of the call quietly doing nothing.
- Stepping through a program no longer shows a stray step from inside a built-in function that calls a function of yours.
- Stopping a program, or having a trace cut short at the step limit, no longer leaves the page sluggish.
- A trace that stops at the step limit no longer cuts short the program running beside it, or ends in an internal error.
- A match that runs out of cases now tells you where it is, instead of reporting "Inexhaustive pattern match failure" with no location to look at.
- (string) with no characters now gives you the empty string and (append) with no lists gives you the empty list, instead of an internal error message or nothing at all.
- Preferences, in the Edit menu or on Ctrl+, (Cmd+, on a Mac), gathers every Scamper setting in one place and explains what each one costs — including how deep your programs may recurse, which until now you could only ask for from inside a program, and only until the next run.
- The REPL now has a Copy button that puts the whole transcript on your clipboard, and dragging across several entries finally highlights as you go.
- If Scamper ever gets stuck — a file too big to open, or an editor that will not start — the new page at files.html lists everything stored in your browser so you can download what you want to keep and delete what is in the way, without losing the rest of your work.
- The documentation for apply☀︎ used to name two argument types that do not exist, which made the docs page describe it wrongly; it now lists them correctly, as a procedure and a list.
- The docs now show wn, hn, qn, en, sn, tn, and percussion as the values they are rather than as functions to call, so the page no longer tells you to write (qn), and they show the first function that compose, o, any-of, and all-of require.
- Stepping through a program is about twice as fast, so a trace appears sooner.
- (-) and (/) with no numbers now tell you they need at least one instead of reporting an internal error, and beside, above and overlay with no images now give an empty image that no longer makes the picture around it disappear.
- (compose) and (o) with no functions now give you back a function that leaves its argument alone, and (any-of) and (all-of) with no predicates give you one that always answers #f and #t, instead of an arity error.
- A let binding whose value does not fit its pattern now points at the binding that failed, instead of reporting the mismatch with no location to look at.
- When a built-in function stops with an unexpected internal error — a bad regex pattern, say — the error now points at your call instead of at a line inside Scamper's own libraries.
- You can now write ?? on its own, without parentheses, wherever you have not written an expression yet: Scamper complains only if it actually reaches one, and points at the ?? it reached instead of reporting a type error.
- The image library gains polygons, diamonds, wedges, right triangles and equilateral triangles, procedures for asking a shape what it is and how big it is, and a description you can give any image — which is what a screen reader now reads out, made up for you if you do not write one.

# 4.3.0

- pixel-map, map, filter, fold-right, and reduce-right now work on large images and long lists instead of stopping with a max call stack depth error.
- Suggestions no longer pop up on their own as you type — press Ctrl+Space for completions and Ctrl+Shift+Space for a function's parameters, or turn on Suggest as You Type in the Edit menu.
- font now takes its family, bold, and italic arguments optionally, so (font "Arial") works, font and text now report a bad argument instead of quietly ignoring it, and canvas-text! now accepts a font at all.
- The line width of outlined-circle is now optional and defaults to 1, as (outlined-circle 30 "red"), like every other outlined shape.
- The documentation for rotate no longer warns that it is buggy — the off-centre turn it described was fixed some releases ago, so the note was simply out of date.
- Color swatches now label themselves in plain black or white, chosen for readability, instead of a computed color that could be hard to read on transparent or vivid colors.
- Documenting a constant in your own file, as name: predicate, no longer warns that the docstring is attached to something that is not a function.
- all-color-names is now called with no arguments, as (all-color-names), rather than requiring a meaningless one.
- An image you have uploaded can now be read straight into a program with (image-load "cat.png"), and a canvas written back out with (image-save! canvas "out.png").
- Programs now run several times faster — pixel-map over a photograph finishes in seconds rather than half a minute — and an error raised inside a built-in function now underlines the call you wrote instead of reporting no location at all.

# 4.2.0

- A test in a reading page now looks green when it passes and red when it fails, instead of looking the same either way, and values it prints are in the same typewriter face as the code above them.
- A separator at the very start or end of a string no longer leaves an empty string behind in the result of string-split, so (string-split "snicker snack" "ck") gives you two pieces rather than three.
- The second argument to substring is now optional, so (substring "alphabetical" 5) gives you "betical" instead of an error.
- circle, solid-circle, and outlined-circle now take the diameter rather than the radius, so (solid-circle 100 "red") is the same size as (solid-square 100 "red"); double the number in a drawing you already have to keep it the size it was.
- An outlined shape can now say how wide to draw its outline and is no longer cut off at its edges; outlined-circle now requires that width, as (outlined-circle 30 "red" 10), while every other shape takes it optionally.
- The empty string now prints as "" rather than as #t, and the string "value" now prints as itself.

# 4.1.1

- The Run button no longer shows square corners poking out of it when you hover over it.
- A program that has finished is no longer sometimes treated as still running, which could leave the Run button stuck on Stop or stop the rest of a reading page from running.
- The documentation now lists null, which was missing from it, and shows a constant such as pi as a value rather than as a function you would call.
- On the documentation page, setting a filter to "and" without ticking anything in it no longer wipes out your search results.
- Choosing a file in a reading page's example now runs the code that was waiting for it, instead of doing nothing.
- A colour name written with capitals, such as (color-name->rgb "RED"), now gives you that colour instead of quietly giving you nothing.
- When assoc-ref cannot find a key, it now shows you the key it looked for rather than a piece of jargon.
- Saving a file in Safari now works instead of failing with a message about createWritable, so you can use Scamper there without signing in.

# 4.1.0

- Your file can now be shown as a notebook: each definition or expression in its own box, with what it printed underneath, and the comments between them as formatted text.
- The output now opens in a pane beside your code rather than in a window floating over it.
- The separate run window has been removed.
- The View menu can now show the internal files Scamper keeps, such as saved file histories, which open read-only.
- Pressing Run on a file with no code in it no longer fails silently.
- Audio pipelines now accept a sample, so a sample-node can drive one.
- Your file now runs by itself when you open it and a moment after you stop typing; the Run button says "Autorun" while it does, and Run > Live Evaluation turns it off.
- Scamper now indents your code as you type, re-indents or reformats a whole file to the standard style, and wraps long expressions in the output instead of running them off the edge.
- An @example line in a docstring now gets a checkmark when your code agrees with it and a cross when it does not; Run > Check Examples turns this off.
- Files that are not Scamper programs now open properly: plain text without the Scheme squiggles, Markdown and CSV with their own colouring, images as a picture, and other files with a note instead of gibberish.
- A string containing a newline or a tab now prints as "a\nb" on one line instead of breaking across two.
- Reformatting your file now keeps the blank lines you left between paragraphs of comments.
- Scamper examples can now be embedded in a web page as a live transcript, so a reading can show code beside what it produces.
- A struct or define-export now appears once above its output instead of being repeated for every definition it stands for.
- A REPL window opens on your file so you can try things against its definitions one line at a time, without changing the file; it offers the same completions and documentation as the editor, including the names your file and your earlier lines defined.
- Searching for a function now happens on the documentation page itself, which looks like the rest of Scamper rather than a separate page of its own.
- A comment block at the top of your file no longer runs into the documentation on the first function below it, so that function keeps its checked examples and argument checks.
- A reactive canvas or container can subscribe to more than one event again, so a program can react to a timer, the mouse, and the keyboard at the same time.
- Pictures, charts, and compositions in an embedded reading now appear as themselves rather than as the text of the expression that made them.
- A new gradescope library turns your test results into the file Gradescope reads, so an instructor can autograde Scamper work with the same tests you write.

# 4.0.0

> AY 2026–2027 release

- Major updates to Scamper for the 26–27 academic year!
- Scamper is now backed by a server for cloud-based file sharing. See the current CSC 151 instructor for an account.
- The UI has been overhauled to better reflect the feature set of a modern IDE.
- Both the language and libraries have been revised heavily. See the documentation for relevant updates.
