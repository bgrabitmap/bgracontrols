# Legacy LFM colors and the picker

Loads `umain.lfm`, using only the original `TColor` and opacity properties:

- four `TBCComboBox` controls, including shared background, border, shadow and
  gradient settings;
- `TBGRAShape`, `TBCCheckComboBox`, `TBGRAKnob`, `TSuperSpinner`, `TBCSVGViewer`
  and `TSuperLED`.

Cases include custom RGB, system colors, `clNone`, `clDefault`, LCL colors
without a CSS name and alpha values 0, 1, 76, 128, 178, 254 and 255.
The literal fixture does not depend on the current component writer.

Checks:

- literal values read from the LFM and the combo items;
- 107 linked pairs: each adapter equals its owner's original pair, its text
  reads back to the same value, the picker shows that text, and OK leaves the
  pair unchanged;
- LED border edits do not change the independent shared fill opacity;
- saving the form writes none of the linked `AlphaColor` properties;
- loading that saved form and checking its pairs and text round-trips again
  preserves the same values (214 pair checks, 107 picker confirmations).

Picker dialogs are confirmed once per original loaded pair; the reloaded form
is checked without reopening all dialogs, since this second pass tests the
streaming round-trip. Allow a few minutes on slower/HiDPI machines.

The timer waits until the picker is modal: constructing/scaling the dialog
can process messages before its initial color has been assigned.

Needs a real widgetset and a display: `.github/workflows/make.pas` only
compiles it. By hand:

```sh
lazbuild --build-all test_legacy_colors.lpi
./test_legacy_colors # .exe on Windows
```

`--demo` shows the loaded form and adds a manual checklist exercise:

1. Open the checked-combo dropdown: A is unchecked and B is checked.
2. **Insert X first**: X/A are unchecked, B stays checked.
3. **Delete first** twice: after removing X and A, B is still checked.
4. **Clear; add X/Y**: neither new item is checked.
5. **Reset A/B** restores the initial state. Clicking a checkbox or pressing
   Space should toggle once and increment the displayed user-change count once.

The status below the buttons displays current item/check pairs. The separate
`bccheckcombobox/test_checks.lpr` automates more lifecycle, legacy API,
notification and input-handler scenarios. Those are handler tests, not
synthesized native keyboard/mouse interaction.

Visually, the original four combos should render normally; the extra shape has
an intentionally transparent red fill and an opaque system-highlight border.
The knob's position indicator (alpha 1) is almost invisible, the spinner's fill
(alpha 254) is almost opaque, the empty SVG viewer tests its background only,
and the LED has an intentionally transparent border. These are stored legacy
values, not rendering defects. Runtime-added demo widgets scale with the form.
