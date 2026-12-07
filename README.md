# Interactive HTML BOM plugin for Altium Designer
## Supports Altium Designer

This plugin inspired with [InteractiveHtmlBomForAD](https://github.com/lianlian33/InteractiveHtmlBomForAD), but (i hope) less of bugs and more of features.

Plugin is ready to use as OutJob Report Output. Based on plugin for KiCad [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom).

This plugin generates a convenient Bill of Materials (BOM) listing with the
ability to visually correlate and easily search for components and their placements
on the PCB. It is particularly useful when hand-soldering a prototype, as it allows
users to quickly find locations of components groups on the board. It is also possible
to reverse lookup the component group by clicking on a footprint on the board drawing.

The plugin utilizes Altium Designer pascal script and API to read Project/SCH/PCB data and render silkscreen,
footprint pads, text, and drawings.

There is an option to include tracks/zones data as well as netlist information allowing
dynamic highlight of nets on the board.

Generated html page is fully self contained, doesn't need internet connection to work
and can be packaged with documentation of your project or hosted anywhere on the web.

![Example](example.gif)

## How to Run
Plugin could be used in a few ways, as a OutJob or as a Script.

### Script
1. Download the entire set of files on your computer or clone repository the way your prefer.
2. Integrate the script into Altium Designer.\
If you are a newcomer to Altium scripts, [please read the "how to" help page](https://github.com/Altium-Designer-addons/scripts-libraries/blob/master/HowTo_execute_scripts.md).
3. Run script from pcb layout.
4. A GUI will open. Select options and run.

### OutJob
1. Download the entire set of files on your computer or clone repository the way your prefer.
2. Add AltiBOM.pas to Project.
3. In Output Job File add new Report Output, select AltiBOM.pas in Script Output.
4. Configure and generate content.

![GUI Screenshot](GUI_Example.png)

Note: May take a long time to run depending on board size, board density, & speed of computer. It took my PC 5 seconds to place 200 components and about 50 seconds to place 2000 components on a much more dense board. My PC is relatively fast, so your mileage may vary.

## Features

### Format
Set output format for generated file.
1. HTML - fully self contained html page, generated without any dependencies, based on [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom) with custom js
2. JS - js file for my own needs
3. JSON Generic - json file complies to the [schema](https://github.com/openscopeproject/InteractiveHtmlBom/tree/master/InteractiveHtmlBom/ecad/schema), that is needed to generate the [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom). See project wiki for [installation](https://github.com/openscopeproject/InteractiveHtmlBom/wiki/Installation) and [usage](https://github.com/openscopeproject/InteractiveHtmlBom/wiki/Usage) instructions.

### Assembly notes
The generated HTML page has a **Notes** column in the BOM table. Click a cell and type a note for that part while assembling, e.g. "fix silk on this" or "pads should be bigger".
In grouped mode a note is applied to every part in the row; switch to ungrouped mode to give parts in the same group different notes.
The notepad button in the top bar opens a window for general notes about the whole board.

Notes are saved in the browser (like the checkboxes). They are included in the settings Export/Import, and can be saved as a text file with **Export** in the notes window or the save menu.

### Not mounted (DNP) components
Components that are set to *Not Fitted* in the selected variant are no longer left out of the HTML/JS output. They are listed in a separate **Not mounted (DNP)** section at the bottom of the BOM, so they can still be found on the board if they need to be mounted. On the board drawing they are faded and crossed out.
When run from the GUI, the message at the end shows which variant was used and how many not fitted parts were found. The variant is the one selected in the Projects panel.
The generic JSON output still leaves them out.

### Open output when done
Tick *Open output when done* in the dialog to open the generated file (in your browser for HTML) as soon as it is saved.

### Board outline and cutouts
The board drawing uses the board shape and *Board Cutout* regions, drawn as a filled board with the cutouts as holes.

### Working with the BOM table
- **Lock a selection:** double click a row to select and lock it (green outline). Moving the mouse over other rows no longer changes the selection. A single click on another row, a click on the board, or the arrow keys release the lock.
- **Ref lookup:** shows matches as you type (`R` lists all R parts, `R1` narrows to R1, R10, R100...). Click **show group** next to a part to clear the lookup and jump to the whole group with the same value.
- **Zoom to fit:** the button in the corner of each board view (or right click the board).
- **Cross out DNP parts:** can be turned off in the settings menu.

## Customization
This plugin extends the original [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom), focusing specifically on data extraction from Altium Designer. Any customization of the UI/UX of the generated document is outside the scope of this work. That said, I do my best to address questions as they arise, but before posting, please review the relevant documentation [here](https://github.com/openscopeproject/InteractiveHtmlBom/wiki/Customization) and [here](https://github.com/openscopeproject/InteractiveHtmlBom/issues/405).

## License and credits

Plugin code is licensed under MIT license, see `LICENSE` for more info.
