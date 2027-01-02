# FPC Understand

FPC-Understand is a Free Pascal code analysing tool written in Free Pascal.
Its main purpose is to statically analyse Free Pascal code and give easy access to its architecture informations.

![Unit dependencies of fpc_understand](images/fpc_understand_unit_dependencies.png)

These informations are:
- Unit dependencies
- Class hierarchy
- Statistics like: lines of code, cyclomatic complexity ...
- Callgraph of units, classes and methods
- List of risks: where is the code hard to maintain, why, and what can be done
- Report of everything as PDF (PDF/A-2b) or Markdown
- Review support by code editing and comments

![Code_Line_Analysis](images/Preview_Line_Analysis.png)

![Risks](images/fpc_understand_risks.png)

The included source editor has a comment function. The created comments can be exported as .csv.

![Codereviews](images/fpc_understand_review_view.png)

The program is mainly designed to work with Lazarus .lpi files, but it is not forced to use .lpi files, it can also analyze a folder with Pascal files.

The tables can be exported as .csv, the unit dependency graph and the charts as image (.svg or .png), the callgraph as both.

## How to compile ?

Compile the code using Lazarus 2.2.0 or higher, all plattforms where you can run Lazarus on should be able to compile and run FPC Understand as it is not dependand to any higher level library.

## How to use ?

1. Start the program and click "Import a Lazarus project (*.lpi)" on the start page (or drop a .lpi file onto the window). All units of the project are read and arranged by their dependencies.
2. Click a unit in the graph or in the list on the left side to see which units it uses and by which units it is used.
3. Analyze the units with the buttons of the toolbar (see below).
4. "File" -> "Save project" stores the arrangement of the graph, the settings and the review comments in a .fpu file. The start page and "File" -> "Recent projects" list the last used projects.

When the program starts it asks whether the last project should be loaded. "File" -> "Load last project at start" defines if it asks, always or never loads the last project.

Without a .lpi file: click "Import a folder with Pascal files" on the start page (or drop the folder onto the window). All .pas, .pp and .lpr files of the folder and its subfolders are analyzed, .inc files are read where they are included with {$I ...}. Folders that start with a dot and the backup folders of Lazarus and Delphi are skipped. New files are found automatically with the next reload (F5).

To choose single files open "Project" -> "Project settings" (F4), choose the project root folder and add the source files in page "Files". Here you can also add files that are not included in the .lpi file, edit the .lpi file, or exclude files from the analysis. The limits and colors of the cyclomatic complexity are defined in page "General".

After changing the source code press F5 to read all files again, windows that are already open are updated. Reading large projects shows a progress window and can be canceled.

## The dependency graph

| Action | Mouse / Key |
| --- | --- |
| Select a unit and highlight its dependencies | Click |
| Add a unit to / remove it from the selection | Ctrl + click or Shift + click |
| Select multiple units | Drag a rectangle with the left mouse button |
| Move the selected units | Drag one of them |
| Open the code or an analysis of a unit | Double click |
| Zoom | Ctrl + mouse wheel, Ctrl + "+" / Ctrl + "-", Ctrl + 0 = 100% |
| Scroll | Mouse wheel, Shift + mouse wheel = left / right |
| Move the view | Drag with the middle mouse button, or space + left mouse button |
| Show the whole graph | F8 |
| Search a unit | Ctrl + F |

- The color at the left side of a unit shows the complexity of its most complex method.
- "Arrange" aligns all visible units by their dependencies.
- "Externals" shows also the units that are not part of the project (LCL, FCL, ...).
- "Simplify" hides dependencies that also exist indirectly (if a uses b and b uses c, then "a uses c" is not shown).
- The context menu (right mouse button) contains everything else, e.g. marking cycles, children and parents, hiding units or editing the .lpi file.

## How do i get to the calculated values ?

1. Select nothing (= all) or as much units you want to get the calculations of
2. Open the wanted calculation via the toolbar, the menu "Analyze", Ctrl + 1 .. 6, or by double clicking on one of the selected units

| Analysis | Content |
| --- | --- |
| Statistics | Lines, classes, methods and the distribution of the complexity, details per unit |
| Classes | Class hierarchy |
| Complexity | Cyclomatic complexity of each method |
| Callgraph | Which unit / class / method calls which |
| Charts | Project map, size and complexity, the most complex and largest methods and files, coupling of the units, dependency matrix. A click on a title enlarges the chart |
| Risks | The places that are hard to maintain, the worst first |

The analysis windows do not block the graph, they can stay open side by side. Click on a column header to sort a table, double click a line (or press Enter) to open the code at this position.

## Risks

The list shows methods and units that are complex, large, used by many units or hardly commented, and units that use each other (cycles). It is a hint where changes easily cause errors, it does not find bugs or security holes. The limits are defined in the project settings (F4), page "Risks".

A risk that is fine as it is can be accepted with a reason. It is then hidden until its level gets worse. The accepted risks are stored in the .fpu file and are listed in the report. Overloaded methods are distinguished by their order only, so an acceptance can move to another overload if a new one is added above it.

## Report

"File" -> "Create report" (Ctrl + P) writes all results into one document: summary, risks, dependencies, charts, and (if "Complete" is chosen) the details of each unit, the class hierarchy, the most called methods and the review comments.

- PDF: PDF/A-2b for archives and document management systems, with bookmarks and links. All graphics are vector graphics, a large dependency graph gets its own large page.
- Markdown: one .md file, the graphics are stored as .svg in a folder beside it.
- Poster: the dependency graph in its real size on multiple A4 or A3 sheets to print and glue together, the first page shows the order of the sheets.

The report can also be created from the command line, without any window (on Linux an X server is still needed, e.g. xvfb-run). The exit code is 0 if everything worked:

```
FPC_Understand <project> --report <file.pdf or file.md> [--short] [--poster <file.pdf>] [--a3]
```

`<project>` is a .fpu file, a .lpi file or a folder.

## Review comments

Open the code of a unit (Ctrl + E, or a double click in one of the tables), move the cursor to the wanted line and click "Add comment" (Ctrl + K). The comments are stored in the .fpu file, "Edit" -> "Mark files with comments" shows in which units they are, "Project" -> "Export line comments" writes them into a .csv file.


## Known issues:
- Units with the same name

  -> If a project contains multiple units with the same name, they are shown with their relative filename. Which of them is meant by a "uses" is a guess: first the unit in the same folder, then the folder of the .lpi file and the search paths, then the nearest folder. A path given by "uses foo in 'path/foo.pas'" is not evaluated.

- The callgraph analysis is more a heuristic than a real code "understanding" 

  -> function pointers are not evaluated, function calls that have the same name are merged into the same node