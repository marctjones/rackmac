# Rackmac beside other office programs

Marc asked on 2026-12-29 how speed and resources compare with LibreOffice, Pages, Numbers and Keynote. The results are in
`studies/redesign/results/cloud-libreoffice-2026-12-29.txt`. They are there to be compared, and set no limit.

- `make_files.py FOLDER` makes the files, with python-docx, openpyxl and python-pptx, which belong to neither program. A PDF of `long.docx` and an
  `.xlsx` with saved values were then made with LibreOffice.
- `run.sh` and `measure.py` watch a program from outside, on Linux: they press keys and turn the wheel by XTest, and look at the X screen's
  pixels until they change. It needs gcc, xvfb, openbox, xdotool, dbus and python3 with numpy and Pillow, and opens nothing on the person's screen.
- LibreOffice's home folder had two answers in its settings, so that no question came in between: no tip of the day, and save in Microsoft's formats without asking.
- `compare.sh FILES OUT ROUNDS all|typing` measures versions of Rackmac, LibreOffice and Emacs in turn on one machine. `compare` in `.github/workflows/window.yml` does
  that on machines of GitHub's, when Marc asks for it: 0.3.0, 0.4.0, 0.8.0, 0.9.0 and the branch it is started on. `averages.py FOLDER...` compares within each machine
  first, and then averages.
- `typing` types some 500 letters in each run, without a pause and after pauses, and keeps every letter's time, since a freeze comes seldom and at a moment of its own.
- 0.3.0 was made on Racket's own windows. It has no Office files and no packager for Linux, so it runs from its compiled files; its size on disk can't be compared.
- Emacs is measured without anybody's settings. In its first minutes it compiles what it loads, in the background, and uses a processor for that; so its home folder is one in which it has finished.
- `table.py FILE` puts the lines that `run.sh` prints side by side.
- `mem.rkt MAIN.RKT [FILE]` runs Rackmac in its window and says where its memory is. `stages.rkt ROOT` says what each layer takes when it is loaded.
- `mac.sh FOLDER [ROUNDS]` is for a Mac that has Pages, Numbers and Keynote. **It opens windows, so only the person at that Mac starts it.** Its steps were
  tried on Linux with stand-ins for macOS's own commands, and never on a Mac.
