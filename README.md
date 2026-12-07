# AltiBOM

**Interactive HTML BOM for Altium Designer.**

AltiBOM is an Altium Designer script that turns your PCB project into a single, self-contained HTML page: a Bill of Materials (BOM) table next to a drawing of the board. Click a BOM row to see where those parts go on the board, or click a part on the board to find its row. It is made for hand assembly of prototypes and small batches.

The page needs no internet connection and no extra files. Open it in any browser, keep it with your project documentation, or send it to whoever builds the board.

## Features

### BOM and board view
- BOM table grouped by value and footprint, or ungrouped (one row per part), or as a netlist.
- Front, back or both sides of the board, with the BOM on the left or on top.
- The board is drawn as a filled shape from the real board outline. **Board cutouts** are shown as holes.
- The selected parts are highlighted in **green** on the board.
- **Zoom to fit** button in the corner of each board view (right-clicking the board does the same).
- Optional tracks, zones and nets, so a net can be highlighted on the board.
- Checkbox columns (by default *Sourced* and *Placed*) to tick off parts as you go. Progress is shown in the stats menu.
- Dark mode.

### Not mounted (DNP) parts
Parts that are *Not Fitted* in the current variant are not mixed in with the parts to place. Instead they are:
- listed in a separate **Not mounted (DNP)** section at the bottom of the BOM, so you can still find them if they need to be fitted later;
- faded and **crossed out in red** on the board drawing (this can be turned off in the settings menu);
- left out of the placed/sourced totals.

This works both for parts set to not fitted one by one and for parts set to not fitted on a compiled sheet (the sheet tabs at the bottom of the schematic editor).

### Assembly notes
- **Notes column:** click the Notes cell of a row and type, for example "fix silk on this" or "pads should be bigger". In grouped mode the note applies to every part in the row; switch to ungrouped mode to give parts in the same group different notes.
- **General notes:** the notepad button in the top bar opens a window for notes about the whole board. It can be moved and resized.
- Notes are saved in the browser, like the checkboxes. The Filter box also searches notes.
- **Export** (in the notes window or the save menu) saves all notes to a text file, listing each part with its value and DNP state, ready to send back to the designer. Notes are also included in the CSV/TXT BOM export and in the settings Export/Import.

### Finding parts quickly
- **Filter:** searches all visible columns and the notes.
- **Ref lookup:** filters as you type. `R` shows all R parts, `R1` narrows to R1, R10, R100... When you have found the part, click **show group** next to it to jump to all parts with the same value.
- **Lock a selection:** double-click a row to select and lock it (green outline and a small lock). Moving the mouse over other rows on the way to the board no longer changes the selection. A single click on another row, a click on the board or the arrow keys release the lock.

### Keyboard shortcuts
| Key | Action |
| --- | --- |
| Up / Down | Previous / next row |
| `n` | Tick *Placed* on the current row and go to the next one |
| Left / Right | Rotate the board |
| Alt+F / Alt+R | Go to Filter / Ref lookup |
| Alt+Z / Alt+X / Alt+C | BOM only / BOM left / BOM top |
| Alt+V / Alt+B / Alt+N | Front / both / back |
| Alt+1...9 | Toggle checkbox column 1...9 on the current row |

## Installation

AltiBOM is not installed into Altium; Altium runs it from the folder the project files are in.

- Keep all project files together in one folder. The script reads the `web` folder and the `altium-*.js` files from the same folder as `AltiBOM.pas`.
- Do not move or rename the folder after adding it to Altium, or Altium will lose track of it.
- To update, replace the files in the same folder. Altium uses the new version the next time the script runs. If the script is open in Altium, accept the reload prompt or reopen the script project.

### Run as a script
1. In Altium, open `AltiBOM.PrjScr` (**File → Open**).
2. Open your board project and make the **PCB document** the active window.
3. **File → Run Script…**, select `AltiBOM.pas` → **RunGUI**.
4. Set the options and click **Generate**.

Tip: add `AltiBOM.PrjScr` under **Preferences → Scripting System → Global Projects** so it is always available in Run Script.

### Run from an Output Job
1. Add `AltiBOM.pas` to your board project (**Add Existing to Project…**).
2. In the Output Job file, add a **Script Output** under Report Outputs and select `AltiBOM.pas`.
3. Right-click it → **Configure** to set the options, then generate.

## Settings

![GUI Screenshot](GUI_Example.png)

| Setting | What it does |
| --- | --- |
| Title / Company / Revision | Shown at the top of the page |
| Dark mode, Highlighting first pin, Fab layer | Default view settings of the page |
| Add Nets / Add Tracks | Include nets, tracks and zones (larger file) |
| Layer | All parts, or top / bottom only |
| Format | **HTML** (the interactive page), **JS** (data only) or **JSON Generic** (for the original InteractiveHtmlBom tool) |
| Override 'Value' with | Parameter to use as the value |
| Component Fields as Columns | Parameters shown as BOM columns |
| Group parameters | Parameters that decide which parts are grouped in one row |
| Open output when done | Opens the generated page in your browser when it is saved |

While generating, the dialog shows what it is doing ("Working, please wait…"). Large boards can take a while.

### Output location
The file is saved in the project's output folder (**Project → Project Options → Options → Output Path**, usually `Project Outputs for <project>`), named after the project. From an Output Job it goes to the output container's folder. When run from the dialog, a message at the end shows:
- where the file was saved,
- which variant was used,
- how many not fitted parts were found.

### Variants
AltiBOM uses the variant selected in the **Projects panel**. Choose the variant there before generating. The variant setting of an Output Job is not passed to the script.

If some not fitted parts in the variant cannot be found on the PCB, the end message says so and a `<project>.altibom-debug.txt` file is saved next to the output, listing the variant entries and PCB parts.

The JSON Generic format leaves not fitted parts out completely, as before.

## Customization
The page is based on [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom). Its [customization guide](https://github.com/openscopeproject/InteractiveHtmlBom/wiki/Customization) applies: your own CSS, JavaScript, header and footer go in `web/user-file-examples` (`user.css`, `user.js`, `userheader.html`, `userfooter.html`).

## Changelog

Changes from the original script.

**Added**
- *Not mounted (DNP)* section at the bottom of the BOM for parts that are *Not Fitted* in the variant.
- DNP parts are faded and crossed out on the board drawing, with a setting to turn the crosses off.
- Notes column for notes on each part.
- General notes window.
- Export of all notes to a text file.
- Board drawn as a filled shape from the board outline, with board cutouts shown as holes.
- Zoom-to-fit button on each board view.
- Double-clicking a BOM row locks the selection.
- "Show group" button in the ref lookup.
- *Open output when done* option in the dialog.
- Progress text and a wait cursor in the dialog while generating.
- End message with the output path, the variant used and the number of DNP parts.
- Debug file when some not-fitted parts can't be matched to the PCB.

**Changed**
- Ref lookup now filters as you type.
- Selected parts are highlighted in green instead of red.

**Fixed**
- Parts set to not fitted on a compiled sheet are now detected.

## License and credits

MIT license, see `LICENSE`.

- Based on [InteractiveHTMLBOM4Altium2](https://github.com/zharovdv/InteractiveHTMLBOM4Altium2), inspired by [InteractiveHtmlBomForAD](https://github.com/lianlian33/InteractiveHtmlBomForAD).
- The HTML page is based on [InteractiveHtmlBom](https://github.com/openscopeproject/InteractiveHtmlBom).
