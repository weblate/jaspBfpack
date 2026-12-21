# Notes on This Module for Coding Agents

Read all of @.agents/AGENTS.md before you do or answer anything, even a short question, and in parts if your tool cuts long output. It holds the instructions that all JASP modules share. If that file is missing, they are not set up: tell the user, and read `AGENTS.md` in https://github.com/jasp-stats/jasp-agent-instructions before you change anything.

Below is only what holds for this module alone. Keep it short, and change it together with the code it describes.

For saved BFpack analyses, source `tests/testthat/helper-jaspfiles.R` and call `runJaspFileAnalysis(file, index)`. Supply a filename in `tests/testthat/jaspfiles/other/` or a full path. The helper maps old options and keeps the original column names so manual hypotheses still match the data.
