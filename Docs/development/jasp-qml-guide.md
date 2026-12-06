QML interfaces guide
=============================================

QML (Qt Modeling Language) is a user interface markup language that JASP uses to show the analysis input panel. In this panel the user can specify what options should be set to what values and thereby change the tables and plots that the analysis computes. QML is a very flexible language that allows us to easily generate checkboxes, dropdowns and other common interface components.  
To create a more uniform layout and make it easier to add new analyses we have provided a number of standardized components. These components should satisfy most analyses, and are explained in this document.  
One important paradigm in QML is containment: the implementation of a component is hidden, only public properties (specified by the component itself) can be used to manipulate the component.  
QML uses JavaScript expressions to set values of these properties. Another important paradigm in QML is property binding: this means that when you set a property of a component with a JavaScript expression that uses values of other elements, whenever the values of those elements change, the property value will change automatically:
  ```qml
  CheckBox { id: addFrequencyTable; name: "frequencyTables"; label: qsTr("Frequency tables") }
  IntegerField { name: "maximumDistinctValues"; label: qsTr("Maximum distinct values"); enabled: addFrequencyTable.checked }
  ```
  In this example, the `enabled` property of the IntegerField is bound to the addFrequencyTable CheckBox `checked` property: whenever the `checked` property changes, the `enabled` property will change automatically. Here the expression `addFrequencyTable.checked` is simple, but it can be much more complex using several other properties of other components.  
For more explanation on QML, you can read [wikipedia on QML](https://en.wikipedia.org/wiki/QML) or the [official site](https://doc.qt.io/qt-6/qtqml-index.html)  
To write a QML form you should follow the [styleguide](jasp-qml-style-example.qml).

## Reference documentation
This guide explains how the JASP controls fit together. The complete list of controls and of their properties is the [JASP QML Controls reference](../../QMLComponents/doc/md_out/index.md). That reference is generated from the QDoc comments (`/*! ... */`) in the QML sources in [QMLComponents/components/JASP/Controls](../../QMLComponents/components/JASP/Controls): `qdoc` turns them into HTML, `pandoc` converts that into the Markdown pages in [QMLComponents/doc/md_out](../../QMLComponents/doc/md_out), and the result is committed back to the repository. This is done by the [generate-qml-docs](../../.github/workflows/generate-qml-docs.yml) GitHub workflow, which is only started by hand (Actions > generate-qml-docs > Run workflow); [QMLComponents/doc/README.md](../../QMLComponents/doc/README.md) explains how to generate the pages locally.

The generated pages can lag behind the QML sources until the workflow is run again. If a page and the source disagree, the QML file (and the C++ base class it is built on, in [QMLComponents/controls](../../QMLComponents/controls)) is right. When you add or change a property of a control, update its QDoc comment as well.

In the sections below each control gets a short description, its most common properties and a link to its reference page.

Table of Contents:
- [QML interfaces guide](#qml-interfaces-guide)
  - [Reference documentation](#reference-documentation)
  - [Components](#components)
    - [Name](#name)
    - [Label or title](#label-or-title)
    - [Info](#info)
    - [Properties that all controls have](#properties-that-all-controls-have)
    - [General Input](#general-input)
      - [CheckBox](#checkbox)
      - [Switch](#switch)
      - [RadioButton](#radiobutton)
      - [DropDown](#dropdown)
      - [ColorPalette](#colorpalette)
      - [Slider](#slider)
      - [DoubleField](#doublefield)
      - [IntegerField](#integerfield)
      - [PercentField](#percentfield)
      - [CIField](#cifield)
      - [TextField](#textfield)
      - [FormulaField](#formulafield)
      - [ComputedColumnField](#computedcolumnfield)
      - [FileSelector](#fileselector)
      - [TextArea](#textarea)
    - [Variable Specification](#variable-specification)
      - [VariablesForm](#variablesform)
      - [AvailableVariablesList](#availablevariableslist)
      - [Sources](#sources)
      - [AssignedVariablesList](#assignedvariableslist)
      - [AssignedPairsVariablesList](#assignedpairsvariableslist)
      - [ModelTermsList](#modeltermslist)
      - [FactorLevelList](#factorlevellist)
      - [FactorsForm](#factorsform)
      - [Selecting a data set: dataSetSelectionOption](#selecting-a-data-set-datasetselectionoption)
    - [Complex components](#complex-components)
      - [ComponentsList](#componentslist)
      - [TabView](#tabview)
      - [InputListView](#inputlistview)
      - [TableView](#tableview)
    - [Grouping](#grouping)
      - [Group](#group)
      - [Section](#section)
      - [Divider](#divider)
      - [Label](#label)
    - [Ready-made groups](#ready-made-groups)
      - [SetSeed](#setseed)
      - [BayesFactorType](#bayesfactortype)
  - [Layout of Components](#layout-of-components)
      - [Layout.rowSpan](#layoutrowspan)
      - [Layout.columnSpan](#layoutcolumnspan)
      - [Layouts](#layouts)
  - [Connecting Multiple Components](#connecting-multiple-components)
  - [Configurable Constants](#configurable-constants)
  - [An Example](#an-example)
    - [1. Specifying Imports](#1-specifying-imports)
    - [2. Adding the Form](#2-adding-the-form)
    - [3. Adding the Components](#3-adding-the-components)
  - [Advanced Usage](#advanced-usage)
  - [Custom Imports](#custom-imports)


## Components
The components can roughly be divided in three classes. One that deals with general inputs (e.g., checkboxes), one that deals with assigning variables and one that groups components together. Each will be covered in the following section.
Some remarks about these components:
- They are all QML items, so they automatically get generic QML properties like `enabled` or `visible`.
- In several examples you may encounter `qsTr()`, it is important that this function wraps around all user-visible text, this function makes translating the interface possible. If you use non-latin characters, it is then better to use the `\uXXXX` encoding (XXXX being the Unicode code point of the character), to be sure that that it passes the translation process (avoid the HTML encoding `&#xxx;`).
- The components described below may generally be nested to an arbitrary level (e.g., a checkbox in a group in a checkbox).
- Values such as `JASP.MinMax` or `JASP.Interaction` are enumerations registered in the QML module `JASP`: a form that uses them must `import JASP` (see [Specifying Imports](#1-specifying-imports)).

### Name
All (well almost all) of these components have a property `name` that is also used in JASP-files to store the value the user selected. That means that whenever you change `name` for a component for a newer version of your analysis/module the stored value will be ignored. To make sure the user entered information isn't lost you can add an [Upgrades.qml to your module](jasp-upgrade-qml.md).

### Label or title
Most of the components have a label or a title (each word of a title should be capitalized). Unlike the name, the label or title must be translated via the `qsTr()` function. For non-latin characters, use the `\uXXXX` encoding.

### Info
Each component also has a field called `info` which is used to generate documentation from. By wrapping the text in the above mentioned `qsTr` this also allows us to translate the documentation for each module in parts. So you would have something like:
```qml
CheckBox { name: "aCheckBox"; label: qsTr("A check box"); info: qsTr("Can be turned on or off and sends a boolean to the R code") }
```
The info will be combined with that of all the other components and displayed as markdown in the help window. The info is also shown as the tooltip of the component, unless `toolTip` is set.

### Properties that all controls have
Besides `name`, `info`, `enabled` and `visible`, most controls have these properties: they are defined in [jaspcontrol.h](../../QMLComponents/controls/jaspcontrol.h) for the controls built on `JASPControl`. Some controls (for example Section, Divider, Label, the layouts and the ready-made table views) are not, so check the reference before using them there:
- `toolTip`: text shown when the mouse hovers over the control. Use it when the tooltip should be shorter or simpler than the `info` text; by default the tooltip is the `info`.
- `infoLabel`: the label used for this control in the generated help, in place of its label or title. This is how a control without a label, such as a `VariablesForm`, gets a heading in the help (`infoLabel: qsTr("Input")`).
- `indent`: if `true`, the control is moved to the right by the standard indentation (it sets `Layout.leftMargin`).
- `preferredWidth`, `preferredHeight`: the size in pixels the control asks from its layout (they set `Layout.preferredWidth` and `Layout.preferredHeight`). For instance `preferredWidth: form.availableWidth` makes a control as wide as the form, and `preferredHeight: jaspTheme.smallDefaultVariablesFormHeight` is commonly used for a small `VariablesForm`.

### General Input
These components are quite common in questionnaires and input forms on websites, they include the checkbox, radiobutton, dropdown, slider and textfields where text may be entered.

#### CheckBox
Check button that can be toggled on and off. If some components are nested inside a CheckBox, they are automatically enabled or disabled when the CheckBox is set or not. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-checkbox.md).

Common properties:
- `name`, `label`: identifier of the option and the text shown to the right of the checkbox.
- `checked`: [default: `false`] whether it is checked by default.
- `childrenOnSameRow`: [default: `false`] show the nested components on the same row as the checkbox, instead of below it.
- `columns`: [default: `1`] number of columns used for the nested components.
- `enableChildrenOnChecked`: [default: `true`] set it to `false` to keep the nested components enabled when the checkbox is not checked.

<details>
	<summary>Examples</summary>

  ```qml
  CheckBox { name: "pearson"; label: qsTr("Pearson"); checked: true }
  ```
  ![Image example](img/qml-guide/CheckBox_example_1.png)

  ```qml
  CheckBox
  {
    name: "homogeneityCorrections"
    label: qsTr("Homogeneity corrections")
    columns: 3
    CheckBox { name: "homogeneityNone";   label: qsTr("None")           ; checked: true }
    CheckBox { name: "homogeneityBrown";	label: qsTr("Brown-Forsythe") ; checked: true }
    CheckBox { name: "homogeneityWelch";	label: qsTr("Welch")          ; checked: true }
  }
  ```
  ![Image example](img/qml-guide/CheckBox_example_2.png)

</details>

#### Switch
A toggle switch: it sends a boolean to R, like a CheckBox, but looks different. It has `name`, `label` and `checked`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-switch.md).

#### RadioButton
A RadioButton is used with other RadioButton's inside a `RadioButtonGroup`. Contrary to CheckBox, only 1 RadioButton can be checked at the same time. The value of the group (sent to R under the `name` of the group) is the `value` of the checked RadioButton. References: [RadioButtonGroup](../../QMLComponents/doc/md_out/qml-jasp-controls-radiobuttongroup.md), [RadioButton](../../QMLComponents/doc/md_out/qml-jasp-controls-radiobutton.md).

RadioButtonGroup properties:
- `name`: identifier of the option.
- `title`: text that is shown above the set of radiobuttons.
- `radioButtonsOnSameRow`: [default: `false`] place the buttons horizontally instead of vertically under the title.
- `columns`: [default: `1`] number of columns used to display the RadioButtons.

RadioButton properties:
- `value`: the value of the `RadioButtonGroup` when this radiobutton is checked.
- `label`: the text that is shown to the right of the radiobutton.
- `checked`: [default: `false`] whether this button is checked by default; one radiobutton should have this property set to `true`.
- `childrenOnSameRow`, `columns`, `enableChildrenOnChecked`: as for the CheckBox, for the components nested in the radiobutton.

<details>
	<summary>Examples</summary>

  ```qml
  RadioButtonGroup
  {
    name: "countProp"
    title: qsTr("Display")
    RadioButton { value: "descCounts"; label: qsTr("Counts"); checked: true }
    RadioButton { value: "descProps"; label: qsTr("Proportions") }
  }
  ```
  ![Image example](img/qml-guide/RadioButton_example_1.png)

  ```qml
  RadioButtonGroup
  {
    name: "steppingMethodCriteriaType"
    title: qsTr("Stepping Method Criteria")
    RadioButton
    {
      value: "usePValue"; label: qsTr("Use p value"); checked: true
      columns: 2
      DoubleField { name: "steppingMethodCriteriaPEntry";		label: qsTr("Entry");	fieldWidth: 60; defaultValue: 0.05; max: 1; decimals: 3 }
      DoubleField { name: "steppingMethodCriteriaPRemoval";	label: qsTr("Removal");	fieldWidth: 60; defaultValue: 0.1; max: 1; decimals: 3 }
    }
    RadioButton
    {
      value: "useFValue"; label: qsTr("Use F value")
      columns: 2
      DoubleField { name: "steppingMethodCriteriaFEntry";		label: qsTr("Entry");	fieldWidth: 60; defaultValue: 3.84; decimals: 3 }
      DoubleField { name: "steppingMethodCriteriaFRemoval";	label: qsTr("Removal");	fieldWidth: 60; defaultValue: 2.71; decimals: 3 }
    }
  }
  ```
  ![Image example](img/qml-guide/RadioButton_example_2.png)

</details>

#### DropDown
A list of values of which the user selects one. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-dropdown.md).

Common properties:
- `name`, `label`: identifier of the option and the text shown to the left of the dropdown (above it if `setLabelAbove` is `true`).
- `values`: array of values shown in the dropdown. With an array of strings, the value and the label are the same. With an array of `{ label: ..., value: ... }` objects, the label shown to the user can be different from the value sent to R (see the example below).
- `source`: take the values from a VariablesList or another kind of source (see [Sources](#sources)). With none of `values`, `source` and `rSource` set, all columns of the data set are used.
- `indexDefaultValue` or `startValue`: the index, or the value, of the item that is selected by default.
- `currentValue`, `currentText` (also `currentLabel`), `currentIndex`: the value, label and index of the selected item.
- `currentColumnType`: [read-only] if the values are variables of the data set, the type of the selected variable (`scale`, `ordinal`, `nominal`).
- `addEmptyValue`: [default: `false`] add an empty value as first element, shown with the `placeholderText` (default: `<no choice>`).
- `fieldWidth`: width of the dropdown in pixels.

<details>
	<summary>Examples</summary>

  ```qml
  DropDown
  {
    name: "orthogonalSelector"
    values: ["none", "varimax", "quartimax", "bentlerT", "equamax", "varimin"]
  }
  ```
  ![Image example](img/qml-guide/DropDown_example_1.png)

  ```qml
  DropDown
  {
    name: "sumOfSquares"
    indexDefaultValue: 2
    label: qsTr("Sum of squares")
    values:
    [
      { label: "Type Ⅰ", value: "type1"},
      { label: "Type Ⅱ", value: "type2"},
      { label: "Type Ⅲ", value: "type3"}
    ]
  }
  ```
  ![Image example](img/qml-guide/DropDown_example_2.png)

</details>

#### ColorPalette
A DropDown with the color palettes of the JASP plots; its option is called `colorPalette` and defaults to `"colorblind"`. Just add `ColorPalette {}`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-colorpalette.md).

#### Slider
Slider is used to select a value by sliding a handle along a track; the value is also shown in a field below the slider. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-slider.md).

Common properties: `name`, `label` (shown above the slider), `value` (default `0.5`), `min` (default `0`), `max` (default `1`), `decimals` (default `2`) and `vertical` (default `true`).

<details>
	<summary>Examples</summary>

  ```qml
  Slider
  {
    name: "highlight"
    label: qsTr("Highlight")
    value: 0.4
  }
  ```
  ![Image example](img/qml-guide/Slider_example_1.png)

</details>


#### DoubleField
A field for a decimal number. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-doublefield.md).

Common properties:
- `name`, `label`: identifier of the option and the text shown to the left of the field.
- `afterLabel`: [default: `""`] text shown to the right of the field.
- `defaultValue`: [default: `0`] the default value; just be sure to use a dot and not a comma.
- `min`, `max`: [default: `0` (or `-Infinity` if `negativeValues` is `true`) and `Infinity`] the range a user can enter.
- `negativeValues`: [default: `false`] allow negative values (only used when `min` is not set).
- `inclusive`: [default: `JASP.MinMax`, possible values: `JASP.MinMax`, `JASP.MinOnly`, `JASP.MaxOnly`, `JASP.None`] whether `min` and `max` themselves are allowed. For example if `min` is `1` and `inclusive` is `JASP.MinMax` or `JASP.MinOnly` then value `1` is allowed.
- `decimals`: [default: `3`] how many decimals the user can enter.
- `fieldWidth`: width of the field in pixels.


<details>
	<summary>Examples</summary>

  ```qml
  DoubleField
  {
    name: "eigenValuesBox"
    label: qsTr("Eigenvalues above")
    defaultValue: 1
    decimals: 1
  }
  ```
  ![Image example](img/qml-guide/DoubleField_example_1.png)

  ```qml
  DoubleField
  {
    name: "priorFixedEffects"
    label: qsTr("r scale fixed effects")
    defaultValue: 0.5
    fieldWidth: 50
    max: 2
    decimals: 1
  }
  ```
  ![Image example](img/qml-guide/DoubleField_example_2.png)

</details>

#### IntegerField
A field for an integer. It has the same properties as the DoubleField (except `decimals`); without `min` and `max` the range is 0 (or -2147483647 if `negativeValues` is `true`) up to 2147483647. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-integerfield.md).

<details>
	<summary>Examples</summary>

  ```qml
  IntegerField
  {
    name: "fixedSamplesNumber"
    label: qsTr("No. samples")
    defaultValue: 10000
    fieldWidth: 60
  }
  ```
  ![Image example](img/qml-guide/IntegerField_example_1.png)

  ```qml
  IntegerField
  {
    name: "percentileValuesEqualGroupsNo"
    min: 1
    max: 1000
    defaultValue: 4
    afterLabel: qsTr(" equal groups")
  }
  ```
  ![Image example](img/qml-guide/IntegerField_example_2.png)

</details>

#### PercentField
A DoubleField for a percentage between 0 and 100: `defaultValue` is `50`, `decimals` is `0` and the `afterLabel` is `%`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-percentfield.md).

<details>
	<summary>Examples</summary>

  ```qml
  PercentField { name: "confidenceLevel"; label: qsTr("Confidence interval"); defaultValue: 95 }
  ```
  ![Image example](img/qml-guide/PercentField_example_1.png)

</details>

#### CIField
A PercentField for the width of a confidence or credible interval: `defaultValue` is `95`, `decimals` is `1`, and the bounds 0 and 100 are excluded (`inclusive: JASP.None`). [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-cifield.md).

```qml
CIField { name: "estimatesPlotsCI"; label: qsTr("Confidence interval") }
```

#### TextField
A field for a string. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-textfield.md).

Common properties: `name`, `label`, `afterLabel`, `defaultValue` (default `""`), `placeholderText` (shown until the user enters something, not sent to R) and `fieldWidth` (in pixels).

<details>
	<summary>Examples</summary>

  ```qml
  TextField { name: "labelYAxis"; label: qsTr("Label y-axis"); fieldWidth: 200 }
  ```
  ![Image example](img/qml-guide/TextField_example_1.png)

</details>

#### FormulaField
A TextField for an R expression that must give a number, for example `1/3`, `pi` or `sin(30)`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-formulafield.md).
Besides the TextField properties it has:
- `min`, `max`: [default: `-Infinity` and `Infinity`] the range of the result.
- `inclusive`: [default: `JASP.MinMax`] as for the DoubleField.
- `realValue`: [read-only] the value of the formula, computed when the user edits it.

```qml
FormulaField { name: "priorMean"; label: qsTr("Prior mean"); defaultValue: "0"; min: -10; max: 10 }
```

#### ComputedColumnField
A TextField in which the user types the name of a new column that the analysis will fill. JASP checks that the name is valid and free. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-computedcolumnfield.md).

```qml
ComputedColumnField { name: "residualsColumn"; label: qsTr("Column name"); placeholderText: qsTr("e.g., residuals") }
```

#### FileSelector
A TextField with a *Browse* button that opens a file dialog; the option is the path. Set `save` (default `true`) to choose between a save and an open dialog, `filter` (e.g. `"*.csv"`) to restrict the file types, and `directory: true` to select a folder. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-fileselector.md).

```qml
FileSelector { name: "exportFile"; label: qsTr("Save as"); save: true; filter: "*.csv" }
```

#### TextArea
For an input with text that can have many lines, use this component. As an `Enter` just adds a new line, and thus does not finish the editing, in order to apply the text you entered, you need to type `Ctrl-Enter` (`Cmd-Enter` on macOS). [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-textarea.md).

Common properties:
- `name`, `title`: identifier of the option and the title displayed above the TextArea.
- `text`: the text. This can be used also to set the default text the user will see when opening the analysis.
- `textType`: [default: `JASP.TextTypeDefault`] the specialized mode the TextArea is used in. The values are defined in [jaspcontrol.h](../../QMLComponents/controls/jaspcontrol.h):
  * `JASP.TextTypeLavaan`, `JASP.TextTypeMetaSem`, `JASP.TextTypeCSem`, `JASP.TextTypeRcode` and `JASP.TextTypeJAGSmodel`: the TextArea holds lavaan, metaSEM, cSEM, R or JAGS code. JASP finds the data columns used in the code; lavaan, metaSEM and cSEM code is also checked in R, while R and JAGS code is not checked before it is applied. For JAGS there is also the ready-made [JAGSTextArea](../../QMLComponents/doc/md_out/qml-jasp-controls-jagstextarea.md).
  * `JASP.TextTypeSource`: the TextArea can be used as source for a VariablesList: all unique strings separated by a separator (by default a new line) will be the terms of the VariablesList.
  * `JASP.TextTypeModel`: still accepted, but it currently behaves like `JASP.TextTypeDefault`.
- `separator`, `separators`: [default: `"\n"`] string or array of strings used to split the text of a `JASP.TextTypeSource` TextArea.
- `applyScriptInfo`: [default: `Ctrl + Enter to apply`] information given at the bottom-right of the TextArea.

### Variable Specification
Most analyses are performed on variables. JASP offers a few ways of visualizing these variables in the input form. The general idea is that you get a field of available variables (taken from the dataset) and then one or more fields that the variables can be dragged to.

#### VariablesForm
Variable fields are usually wrapped in a `VariablesForm`. It places the AvailableVariablesList on the left and the other lists on the right, adds the assign buttons between them and makes the lists fit its height. A VariablesForm must contain exactly one AvailableVariablesList. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-variablesform.md).

Set the height on the VariablesForm itself, usually with `preferredHeight` (e.g. `preferredHeight: jaspTheme.smallDefaultVariablesFormHeight`); `infoLabel` gives it a heading in the help. Other controls, such as a DropDown or a CheckBox, can also be placed in a VariablesForm: they are stacked on the right side together with the lists, in the order in which they are declared.

#### AvailableVariablesList
The list the variables are dragged from. Its `name` is never sent to R. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-availablevariableslist.md).

Common properties:
- `name`: identifier of the list.
- `label` (or `title`): text shown above the list.
- `source`, `values`, `rSource`: where the variables come from (see [Sources](#sources)). If none of them is given, all variables of the data set are used.
- `width`: [default: 2/5 of the VariablesForm width] width in pixels.
- `count`: [read-only] the number of rows of the list.

<details>
	<summary>Examples</summary>

  ```qml
  VariablesForm
  {
    AvailableVariablesList { name: "allVariables" }
    AssignedVariablesList  { name: "fixedFactors"; label: qsTr("Fixed Factors"); allowedColumns: ["ordinal", "nominal"] }
  }

  VariablesForm
  {
    preferredHeight: 200
    AvailableVariablesList { name: "postHocTestsAvailable"; source: "fixedFactors" }
    AssignedVariablesList {  name: "postHocTestsVariables"; rowComponent: CheckBox { name: "check" } }
  }

  VariablesForm
  {
    preferredHeight: 200
    AvailableVariablesList { name: "checkedPostHocAvailable"; source: [ { name: "postHocTestsVariables", condition: "check" } ] }
    AssignedVariablesList { name: "checkedPostHoc" }
  }
  ```
  ![Image example](img/qml-guide/availableVariablesList_example_1_1.png)
  ![Image example](img/qml-guide/availableVariablesList_example_1_2.png)

</details>

#### Sources
VariablesLists, DropDowns, ComponentsLists, TabViews and TableViews can take their values from another control with the `source` property. The source is the `id` or the `name` of a control (or an array of ids or names) that has values, such as a VariablesList, a [TextArea](#textarea) with `textType: JASP.TextTypeSource`, a DropDown or an InputListView. To specify several sources, use an array: `["source1", "source2"]`. If you want to specify what you want to read from the source, you can use an object with these attributes (they are read in [sourceitem.cpp](../../QMLComponents/controls/sourceitem.cpp)):
  * `name`: the name of the source.
  * `use`: what you want to read from the source:
  	* if you want to read the levels of a `singleVariable` Variables List source, type: `source: [{name: "splitby", use: "levels"}]`.
  	* if you want only some variables with specific types, type: `[{name: "source", use: "type=nominal|ordinal"}]`.
  	* if you do not want the interaction terms of the source, type: `[{name: "modelTerms", use: "noInteraction"}]`.
  * `discard` (or `discardSource`): another source (or sources) whose values are removed. For example `source: [{ name: "modelTerms", discard: "covariates" }]`
  * `condition`: if a Variables List source has some row components, and you want to retrieve the variables whose components have some specific values, type: `[ { name: "contrasts", condition: "contrast == 'custom'" } ]` where `contrast` is the name of a DropDown component (added in the `contrasts` Variables List). In the condition, the name of a row component stands for its value; this only works for components with a simple value (a boolean, number or string). In this example only variables with contrast having `custom` as value will be read from the source `contrasts`.
  * `values`: if you want to add specific values to the list, you can add them in this way `source: [ { values: ["one", "two"] }, "myvariables" ]`. Here the values `one` and `two` are prepended to the names of the variables of the Variables List `myvariables`. If you want to display a label (that can be translated) different from the value used in the analysis, use: `source: [ { values: [ { label: qsTr("One"), value: "one" }, { label: qsTr("Two"), value: "two" } ] }, "myvariables" ]`.
  * `rSource`: name of an R source. This source should be generated in R with the `createJaspQmlSource` function of jaspBase.
  * `combineTerms`: combine the variables of the source. By default this is `JASP.NoCombination`, but it can be set to `JASP.CombinationCross` (all combinations), `JASP.CombinationInteraction` (gives only one term with all variables of the source, eg. var1 * var2 * var3), `JASP.Combination2Way` (all combinations of 2 variables), `JASP.Combination3Way`, `JASP.Combination4Way` or `JASP.Combination5Way`.
  * if you want to display not the variable names of the source, but the values of some component of this list, use the syntax `name.component`. For example, if the source `myvariables` has a TextField named `field`, a Variables List with source `source: "myvariables.field"` will display all values of the TextField component in place of the variable names.

Two shortcuts exist: `values: ["one", "two"]` is the same as `source: [ { values: ["one", "two"] } ]` (you can also use an integer n: in this case the values are just 1, 2, ... n), and `rSource: "myRSource"` is the same as `source: [ { rSource: "myRSource" } ]`.

#### AssignedVariablesList
A list the user drags variables to; the assigned variables are sent to R. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-assignedvariableslist.md).

Common properties:
- `name`, `label` (or `title`): identifier of the option and the text shown above the list.
- `allowedColumns`: [default: empty, possible values: `"scale"`, `"ordinal"`, `"nominal"`] the allowed column types, displayed as icons at the bottom-right of the list. Variables of another type can be converted automatically to an allowed type. All types are allowed if it is empty.
- `singleVariable`: [default: `false`] accept only one variable; `maxRows` [default: `-1`, no limit] sets another maximum.
- `columns`: [default: `1`] number of columns of the list.
- `listViewType`: [default: `JASP.AssignedVariables`] `JASP.Interaction` makes a list of model terms with interactions (see ANOVA), `JASP.Layers` a list of layers (see Contingency Tables) and `JASP.RepeatedMeasures` a list of repeated measures cells (see [FactorLevelList](#factorlevellist)).
- `addInteractionsByDefault`: [default: `true`] whether interactions are added automatically when the available list gains variables. Dragging several variables together into the list still adds their interaction. Only used if `listViewType` is `JASP.Interaction`.
- `height`: by default the lists share the height of the VariablesForm. If you set the height of one AssignedVariablesList, the others share what is left.
- `count`: [read-only] the number of rows of the list.
- `rowComponent`, `rowComponentTitle`: components added to each row, see below.
- `optionKey`: [default: `variable`, for `JASP.Interaction` lists `components`] a plain list usually gives an array of strings. With row components, or when the list contains interactions, each element is an object: the variable (or the components of the term) is stored under the `optionKey` key, and the value of each row component under its name.

It is possible to add one or more components for each assigned variable with the `rowComponent` property. If you want to add just one extra component, a CheckBox for example, just add it here:
```qml
rowComponent: CheckBox { name: "enableNumber"; checked: true }
```

If you want several components, then wrap it with a `Row` item, like this:
```qml
rowComponent: Row
{
	CheckBox { id: enableNumber; name: "enableNumber"; checked: true }
	IntegerField { name: "number"; defaultValue: rowIndex; enabled: enableNumber.checked }
}
```
![Image example](img/qml-guide/RowComponents_example.png)

You can use so-called context properties in the components:
* `rowIndex`: gives the row number in the list
* `rowValue`: gives the name of the variable in the same row
* `rowType`: gives the type of the variable in the same row
* `listView`: the list itself

With `rowType` you can, for example, enable a component only for variables of some type:
```qml
rowComponent: CheckBox { name: "enableNumber"; checked: true; enabled: rowType === "scale" }
```

<details>
	<summary>Examples</summary>

  ```qml
  VariablesForm
  {
    AvailableVariablesList { name: "allVariables" }
    AssignedVariablesList
    {
      name: "dependent"
      label: qsTr("Dependent Variable")
      allowedColumns: ["scale"]
      singleVariable: true
    }
  }
  ```
  ![Image example](img/qml-guide/AssignedVariablesList_example_1.png)

  ```qml
  VariablesForm
  {
    AvailableVariablesList { name: "allVariables" }
    AssignedVariablesList
    {
      name: "modelTerms"
      label: qsTr("Model terms")
      listViewType: JASP.Interaction

      rowComponentTitle: qsTr("Add to null model")
      rowComponent: CheckBox { name: "isNuisance" }
    }
  }
  ```
  ![Image example](img/qml-guide/AssignedVariablesList_example_2.png)

</details>

#### AssignedPairsVariablesList
An assigned list with two columns, in which the user assigns pairs of variables (as in the Paired Samples T-Test). Each element of the option is a pair of variable names. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-assignedpairsvariableslist.md).

```qml
VariablesForm
{
	AvailableVariablesList		{ name: "allVariables" }
	AssignedPairsVariablesList	{ name: "pairs"; title: qsTr("Variable Pairs"); allowedColumns: ["scale"] }
}
```

#### ModelTermsList
A ready-made `JASP.Interaction` list for ANOVA-like model terms (option `modelTerms`), with an "Add to null model" checkbox per term. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-modeltermslist.md).

#### FactorLevelList
With this component, the user can set names of factors, and for each factor, the names of its levels. This is used in Repeated Measures ANOVA, together with an [AssignedRepeatedMeasuresCells](../../QMLComponents/doc/md_out/qml-jasp-controls-assignedrepeatedmeasurescells.md) list (an AssignedVariablesList with `listViewType: JASP.RepeatedMeasures`) that has the FactorLevelList as source. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-factorlevellist.md).

Common properties: `name`, `title`, `factorName` and `levelName` (default names of the factors and levels, default `Factor` and `Level`), `minFactors` (default `1`) and `minLevels` (default `2`).

<details>
	<summary>Examples</summary>

  ```qml
  VariablesForm
  {
    AvailableVariablesList { name: "allVariablesList" }
    FactorLevelList
    {
      name: "repeatedMeasuresFactors"
      title: qsTr("Repeated Measures Factors")
      height: 180
      factorName: qsTr("RM Factor")
    }
    AssignedRepeatedMeasuresCells
    {
      name: "repeatedMeasuresCells"
      title: qsTr("Repeated Measures Cells")
      source: "repeatedMeasuresFactors"
    }
  }
  ```
  ![Image example](img/qml-guide/RepeatedMeasuresFactorsList_example_1.png)

</details>

#### FactorsForm
A form in which the user creates factors (as in factor analysis) and assigns variables to each of them; the user can add and remove factors. Common properties are `name`, `initNumberFactors` (default `1`), `allowedColumns` (default `["scale"]`) and `allowInteraction`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-factorsform.md).

#### Selecting a data set: dataSetSelectionOption
If the data has several data sets or filters, a list can let the user select which one its variables come from. Set `dataSetSelectionOption` on an AvailableVariablesList (or on another VariablesList, or on a TextArea) to the name of an option. The list then gets its own data set/filter dropdown and shows the variables of that selection, and the option stores the selection (a filter id). An AssignedVariablesList fed by an AvailableVariablesList that declares `dataSetSelectionOption` follows the selection of that list, so several VariablesForms in one form can each work on a different data set.

Declaring `dataSetSelectionOption` is what makes an analysis multi-dataset aware; nothing has to be set in `Description.qml`. The property is defined in [variableslistbase.h](../../QMLComponents/controls/variableslistbase.h) and [textareabase.h](../../QMLComponents/controls/textareabase.h); it is not yet in the generated reference. [tst_dataSetSelectionVariablesList.qml](../../Tests/qmlTests/tst_dataSetSelectionVariablesList.qml) contains a complete form.

```qml
VariablesForm
{
	AvailableVariablesList	{ name: "allVariablesA"; dataSetSelectionOption: "dataSetA" }
	AssignedVariablesList	{ name: "dependentA"; title: qsTr("Dependent Variable"); singleVariable: true }
}
```

### Complex components
ComponentsList, TabView, InputListView and TableView are complex components that allow to view a variable number of input or other components

#### ComponentsList
This allows to display a list of components either from a source or from user input. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-componentslist.md).
- `name`, `title`: identifier of the option and the text shown above the list.
- `headerLabels`: [default: `[]`] titles placed as header above each column of components.
- `rowComponent`: as for the Variables List, the components that are repeated for each row. In a row you can use `rowValue`, `rowLabel` and `rowIndex`.
- `source`, `values`: as for the Variables List (see [Sources](#sources)). If a source is used, the number of rows depends on the number of elements of this source.
- `addItemManually`: [default: `true` if neither `source` nor `rSource` is set, else `false`] show a '+' icon so that the user can add new rows, and a 'X' icon to delete a row.
- `minimumItems`: [default: `0`] if `addItemManually` is true, then at least this number of rows will be displayed. These rows do not get the 'X' icon.
- `maximumItems`: [default: `-1`] if `addItemManually` is true, the maximum number of rows: if the maximum is reached, the '+' icon won't be displayed.
- `optionKey`: [default: `value`] the value of this component is an array of objects: in each object the components of the row are stored under their names, and the value of the source (or of `values`) under the `optionKey` key.

```qml
ComponentsList
{
	name:				"customCutoffs"
	title:				qsTr("Cut-offs")
	headerLabels:		[qsTr("Value"), qsTr("Label")]
	minimumItems:		1
	rowComponent:		Row
	{
		DoubleField	{ name: "cutoffValue";	negativeValues: true }
		TextField	{ name: "cutoffLabel" }
	}
}
```

#### TabView
This is in fact the same as the ComponentsList, but the elements are displayed in tabs; the component repeated for each tab is set with `content` (an alias of `rowComponent`). [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-tabview.md).

#### InputListView
This component is nearly the same as the ComponentsList, but here there is no source or '+' icon to add a new row: the last row is an input field where the user types the name of a new row. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-inputlistview.md).
Properties
- `name`, `title`: identifier of the option and the text shown above the list.
- `placeHolder`: [default: `"New Value"`] text that is displayed in the input field as long as the user did not give a value. When a value is given a new input is then automatically added.
- `defaultValues`: [default: `[]`] the values of the first rows.
- `minRows`: [default: `0`] the first `minRows` rows get no delete icon. It does not create rows: use `defaultValues` for that.
- `rowComponent`, `rowComponentTitle`: as for AssignedVariablesList, other components added to each row, and their title.
- `optionKey`: [default: `"value"`] with a rowComponent, each row is an object: the values of the row components are stored under their names, and the name of the row under the `optionKey` key.

<details>
	<summary>Example</summary>

  ```qml
  InputListView
  {
      name                  : "groupNames"
      title                 : qsTr("Group name")
      optionKey             : "group"
      defaultValues         : ["Group 1", "Group 2"]
      placeHolder           : qsTr("New Group")
      minRows               : 2
      rowComponentTitle     : qsTr("Group color")

      rowComponent          : DropDown
                              {
                                  name: "groupColors"
                                  values: ["red", "blue", "yellow", "green", "purple", "orange"]
                              }
  }
  ```
  ![Image example](img/qml-guide/InputListView_Example.png)

</details>


#### TableView
This component presents the input fields in a table. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-tableview.md).

Properties
- `name`: identifier of the option.
- `modelType`: [default: `JASP.Simple`] the kind of table: `JASP.Simple`, `JASP.GridInput`, `JASP.CustomContrasts`, `JASP.MultinomialChi2Model`, `JASP.JAGSDataInputModel` or `JASP.FilteredDataEntryModel`.
- `itemType`: [default: `JASP.Double`, can be also `JASP.Integer` or `JASP.String`] the type of the cells.
- `itemTypePerColumn`, `itemTypePerRow`: [optional] arrays of item types (`JASP.String`, `JASP.Double`, `JASP.Integer`) for the first columns or rows; the other cells use `itemType`.
- `initialColumnCount`, `initialRowCount`, `columnNames`, `rowNames`, `cornerText`: the size and the headers of the table.
- `colName`: for `JASP.FilteredDataEntryModel`, the name of the generated column (default `data`). For `JASP.CustomContrasts` it names the factor whose levels make the rows (`CustomContrastsTableView` exposes it as `columnName`, and `ContrastsList` sets that to the factor of each row); left empty, the factors come from the source.
- `source`: the source of the values the table is based on (see [Sources](#sources)).

There are ready-made tables for common cases: [SimpleTableView](../../QMLComponents/doc/md_out/qml-jasp-controls-simpletableview.md), [Chi2TestTableView](../../QMLComponents/doc/md_out/qml-jasp-controls-chi2testtableview.md), [CustomContrastsTableView](../../QMLComponents/doc/md_out/qml-jasp-controls-customcontraststableview.md) and [JagsTableView](../../QMLComponents/doc/md_out/qml-jasp-controls-jagstableview.md); they add Add/Delete/Reset buttons to the table.

<details>
	<summary>Example</summary>

  ```qml
  VariablesForm
  {
      AvailableVariablesList	{ name: "allVariables" }
      AssignedVariablesList	{ name: "factor"; title: qsTr("Factor"); singleVariable: true; allowedColumns: ["nominal"] }
  }

  TableView
  {
      name				: "testValues"
      modelType			: JASP.MultinomialChi2Model
      itemType			: JASP.Double
      source				: "factor"
  }
  ```

</details>

#### Overloadable functions
There are 5 functions that can be overloaded to customize the table behavior for each cell.
Their default definitions are:
- `getColHeaderText(headerText, columnIndex)			{ return (columnNames.length > columnIndex)	? columnNames[columnIndex]	: headerText; }`
- `getRowHeaderText(headerText, rowIndex)				{ return (rowNames.length > rowIndex)		? rowNames[rowIndex]		: headerText; }`
- `getDefaultValue(columnIndex, rowIndex)				{ return defaultValue;	}`
- `getValidator(columnIndex, rowIndex)				{ return validator;	}`
- `getEditable(columnIndex, rowIndex)					{ return true;	}`

`getColHeaderText` can be used to customize the names above the table (i.e., the column headers).
For example, if we want the first column to be called 'A', the second, 'B' and so forth, we could do `getColHeaderText(headerText, columnIndex)			{ return String.fromCharCode(65 + columnIndex); }` (see [here](https://theasciicode.com.ar/) for why 65).
Recall that in QML indexing starts at 0, so for the first column the value of `columnIndex` will be 0.
`getRowHeaderText` can be used to customize the names left of the table (i.e., the row headers).
It functions basically the same as `getColHeaderText`.
`getDefaultValue` can be used to customize the default value of each table cell.
For example, suppose we want a table to be filled with increasing values, we could do
```js
getDefaultValue(columnIndex, rowIndex) {
	return rowIndex + columnIndex * rowCount;
}
```
to create a table with the following default values:
```
	A	B	C
A	0	3	6
B	1	4	7
C	2	5	8
```
`getValidator` is useful when a table requires mixed input (e.g., strings and doubles).
For example, the cells in the first row should take a string, but those in all other rows should take doubles.
We can specify a custom validator for each cell by overloading `getValidator` *and* setting `itemTypePerRow`.
`getEditable` returns whether a cell can be edited; return `false` for the cells the user should not change.
<details>
	<summary>Example</summary>

```qml
	TableView
	{
		name			: "mixedTable"
		modelType		: JASP.Simple
		itemType		: JASP.Double // serves as the fallback type

		itemTypePerRow	: [JASP.String] // used for the first row

		// these two must be defined inside the TableView component
		JASPDoubleValidator			{ id: doubleValidator	}
		RegularExpressionValidator	{ id: stringValidator	}

		// return the id of the validator to use
		function getValidator(columnIndex, rowIndex) { return rowIndex === 0 ? stringValidator : doubleValidator; }
	}
```
</details>

### Grouping
In order to add more structure to the input panel you can group components together. There are 2 levels of grouping: Section and Group. A Section can hide a group of components under a button. A Group is a smaller logical unit.

#### Group
Properties ([reference](../../QMLComponents/doc/md_out/qml-jasp-controls-group.md)):
- `title`: text shown above the grouped input components
- `columns`: [default: `1`] integer specifying how many columns the grouped components should occupy

<details>
	<summary>Examples</summary>

  ```qml
  Group
  {
    title: qsTr("Output")
    CheckBox
    {
      name: "effects"; label: qsTr("Effects")
      RadioButtonGroup
      {
        name: "effectsType"
        RadioButton { value: "allModels"; label: qsTr("Across all models"); checked: true }
        RadioButton { value: "matchedModels"; label: qsTr("Across matched models") }
      }
    }
    CheckBox { name: "descriptives"; label: qsTr("Descriptives") }
  }
  ```
  ![Image example](img/qml-guide/Group_example_1.png)

</details>

#### Section
A Section sets components (or groups of components) under a button. By clicking the button, you can hide or display these components.
Properties ([reference](../../QMLComponents/doc/md_out/qml-jasp-controls-section.md)):
- `title`: text shown in the button that controls the collapse of an entire section
- `columns`: [default: `2`] integer specifying how many columns the grouped components should occupy
- `expanded`: [default: `false`] whether the section is open

<details>
	<summary>Examples</summary>

  ```qml
  CheckBox { id: cronbach; name: "cronbachsAlpha"; label: qsTr("Cronbach's α") }

  Section
  {
    title: qsTr("Advanced Options")

    RadioButtonGroup
    {
      title: qsTr("Missing values")
      name: "missingValues"
      RadioButton { value: "excludeCasesListwise"; label: qsTr("Exclude cases listwise"); checked: true }
      RadioButton { value: "excludeCasesPairwise"; label: qsTr("Exclude cases pairwise") }
    }

    Group
    {
      title: qsTr("Confidence Interval")
      enabled: cronbach.checked
      CheckBox
      {
        name: "confAlpha"
        label: qsTr("Cronbach's α analytical")
        PercentField { name: "confAlphaLevel"; label: qsTr("Confidence"); defaultValue: 95 }
      }
    }
  }
  ```
  ![Image example](img/qml-guide/ExpanderButton_example_1.png)

</details>

#### Divider
A horizontal line over the whole width of the form, with an optional `label` in its middle. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-divider.md).

```qml
Divider { label: qsTr("Plots") }
```

#### Label
Text that is only displayed, for instance as a header above a row of fields; it has the JASP font and colors. Set its `text`. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-label.md).

### Ready-made groups

#### SetSeed
A *Repeatability* group with a *Set seed* checkbox (option `setSeed`) and an integer field (option `seed`, default `1`). Add `SetSeed {}` to analyses that use random numbers. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-setseed.md).

#### BayesFactorType
A RadioButtonGroup (option `bayesFactorType`) to choose how a Bayes factor is reported: `BF10`, `BF01` or `LogBF10`. Bind its `correlated` property (`"twoSided"`, `"greater"` or `"less"`) to the hypothesis to get the right subscripts. [Reference](../../QMLComponents/doc/md_out/qml-jasp-controls-bayesfactortype.md).


## Layout of Components
By default JASP creates a two column grid that is filled row-wise (the `columns` property of the `Form` sets the number of columns). So each component you place in your QML file will be added to the input panel left to right, top to bottom. If the components do not fit in the width of the form, JASP reduces the number of columns. We will demonstrate what this means by the use of a table.

Imagine a simple table with two columns and two rows. We have three components (CheckBox A, B and C) and each must go in their own cell. When these components are added row-wise we get A in the top left cell, then next to it B and on its own row C:

|         | <column 1> | <column 2> |
|---------|------------|------------|
| <row 1> | CheckBox A | CheckBox B |
| <row 2> | CheckBox C |            |

The `Layout.` properties below come from Qt's [Layout](https://doc.qt.io/qt-6/qml-qtquick-layouts-layout.html) and need `import QtQuick.Layouts`.

#### Layout.rowSpan
The above works great, but it definitely helps that the checkboxes are the same size. We could also add a RadioButtonGroup that is much taller than a simple checkbox. If we again imagine three components (but this time CheckBox A and B and RadioButtonGroup A) that go in the table in the same way:

|         | <column 1> | <column 2>         |
|---------|------------|--------------------|
| <row 1> | CheckBox A | RadioButtonGroup A |
|         |            | RadioButtonGroup A |
| <row 2> | CheckBox B |                    |

We notice that there is a lot of space between CheckBox A and CheckBox B. The reason for this is that CheckBox B is placed in the next available row. Fortunately we can remedy this with the property `Layout.rowSpan`; all we need to do is set `Layout.rowSpan: 2` in RadioButtonGroup A. This tells the engine that the component spans two rows and therefore CheckBox B will fit snuggly under CheckBox A:

|         | <column 1> | <column 2>         |
|---------|------------|--------------------|
| <row 1> | CheckBox A | RadioButtonGroup A |
| <row 2> | CheckBox B | RadioButtonGroup A |


#### Layout.columnSpan
Now imagine we really wanted to put the RadioButtonGroup in the top left cell and the two checkboxes below it on the same height as one another:

|         | <column 1>         | <column 2> |
|---------|--------------------|------------|
| <row 1> | RadioButtonGroup A |            |
|         | RadioButtonGroup A |            |
| <row 2> | CheckBox A         | CheckBox B |

However, if we simply added the components we would end up with this situation:

|         | <column 1>         | <column 2> |
|---------|--------------------|------------|
| <row 1> | RadioButtonGroup A | CheckBox A |
|         | RadioButtonGroup A |            |
| <row 2> | CheckBox B         |            |

To accomplish this we can set `Layout.columnSpan: 2` on RadioButtonGroup A. This results in the following situation:

|         | <column 1>         | <column 2>         |
|---------|--------------------|--------------------|
| <row 1> | RadioButtonGroup A | RadioButtonGroup A |
|         | RadioButtonGroup A | RadioButtonGroup A |
| <row 2> | CheckBox A         | CheckBox B         |

#### Layouts
To place components next to or under each other inside a cell, use the `RowLayout`, `ColumnLayout` and `GridLayout` of `JASP.Controls`. They are Qt's layouts with JASP spacing; the JASP `GridLayout` has two columns by default. References: [RowLayout](../../QMLComponents/doc/md_out/qml-jasp-controls-rowlayout.md), [ColumnLayout](../../QMLComponents/doc/md_out/qml-jasp-controls-columnlayout.md), [GridLayout](../../QMLComponents/doc/md_out/qml-jasp-controls-gridlayout.md).

```qml
RowLayout
{
	Label		{ text: qsTr("Range") }
	DoubleField	{ name: "rangeLower";	label: qsTr("from");	negativeValues: true }
	DoubleField	{ name: "rangeUpper";	label: qsTr("to");		negativeValues: true; defaultValue: 1 }
}
```


## Connecting Multiple Components
In [Sources](#sources) we showed that through the `source` property, we can establish a link between two components. There are other ways of connecting components and they are not limited to a `VariablesList` (although they are a little different, a `source` can use the `name` property). QML allows us to do this is by adding an `id` to one component and then referencing this `id` in a different component. Note that the `id` can be any string starting with a lowercase, but it must be unique.

An example is enabling a checkbox if one of two different checkboxes is checked.
<p><details>
	<summary>Implementation</summary>

  ```qml
  CheckBox { name: "checkboxA"; label: qsTr("Some label"); id: checkA }
  CheckBox { name: "checkboxB"; label: qsTr("Some label"); id: checkB }

  CheckBox { name: "checkboxC";	label: qsTr("Some Label too"); enabled: checkA.checked || checkB.checked }
  ```

</details></p>

Here we make use of a JavaScript expression to evaluate if either CheckBox A or CheckBox B has been checked and if this is the case we enable CheckBox C. This JavaScript expression will be automatically updated each time that the checked values of checkA and checkB changes.

Another example would be setting the visibility of some textfield to invisible if a checkbox is not checked.

<details>
	<summary>Implementation</summary>

  ```qml
  CheckBox
  {
    name: "checkboxA"
    label: qsTr("Some label")
    id: checkA
    TextField { name: "textfieldA"; afterLabel: qsTr("x"); visible: checkA.checked }
  }
  ```

</details>

Any property can be set with an expression. A title of a Section for example:
<details>
	<summary>Implementation</summary>

  ```qml
  DropDown
  {
    id: estimator
    name: "estimator"
    label: qsTr("Estimator")
    values: ["EBICglasso", "cor", "pcor", "IsingFit", "IsingSampler", "huge", "adalasso", "mgm"]
  }

  Section
  {
    title: qsTr("Analysis Options - ") + estimator.currentText
    // ...
  }
  ```

</details>

## Configurable Constants
JASP offers a facility to query constants which may be configured by the user in a configuration file.
For example we can create a dropdown with two options, high and low.
Depending on the chosen option we set a PercentField to 100, 50 respectively.

A user or institution may want to change these respective values.
We can facilitate this using the `getConstant` function.
Using the `getConstant` function of the `Form` component we can query the configured values
for constants "high" and "low". 
The function takes in two arguments, the constant name and a default value returned when the constant is not configured by the user.

Example:
<details>
	<summary>Code</summary>

  ```qml
	DropDown
	{
		id:                 cr
		name:               "cr"
		startValue:         "high"
		values: [
			{ label: qsTr("High"),		value: "high"},
			{ label: qsTr("Low"), 		value: "low"},
		]
	}

	PercentField
	{
		name:           "crCustom"
		defaultValue:   form.getConstant(cr.value, cr.value == "high" ? 100 : 50)
	}
  ```

</details>


## An Example
We'll create a simple analysis input panel to show the workflow.
Read first the [tutorial on developing a JASP module](jasp-modules-tutorial.md). In this way, when you edit your QML file, the changes made will be automatically seen in JASP. You can play with the components and their properties, and see immediately the output in JASP.


### 1. Specifying Imports
We can begin actual work on the QML file, first we have to tell the engine where to find our resources. To do so, we add a number of imports to the top of our file.

<details>
	<summary>Code</summary>

  ```qml
  import QtQuick
  import QtQuick.Layouts
  import JASP
  import JASP.Controls
  ```

</details>

`JASP.Controls` contains the controls described in this guide. `JASP` contains the enumerations such as `JASP.MinMax`, `JASP.Interaction` or `JASP.TextTypeSource`; without this import these values are unknown. `QtQuick.Layouts` is needed for the `Layout.` properties. This is what the forms of the JASP modules import.

If you want to import QML components from another jasp module, you can! Have a look at [custom imports](#custom-imports).

### 2. Adding the Form
At this point we add a `Form` which will hold all our input components:

<details>
	<summary>Code</summary>

  ```qml
  import QtQuick
  import QtQuick.Layouts
  import JASP
  import JASP.Controls

  Form
  {

  }
  ```

</details>

### 3. Adding the Components
It's now a matter of mixing and matching the previously shown components to create a form to our liking. Of course, if something isn't quite possible, you can also use QML features that were not covered here.

<details>
	<summary>Code</summary>

  ```qml
  import QtQuick
  import QtQuick.Layouts
  import JASP
  import JASP.Controls

  Form
  {
    VariablesForm
    {
      AvailableVariablesList { name: "allVariables" }
      AssignedVariablesList { name: "variables"; allowedColumns: ["ordinal", "nominal"] }
    }

    RadioButtonGroup
    {
      Layout.rowSpan: 2
      name: "hypothesis"
      title: qsTr("Hypothesis")
      RadioButton { value: "notEqualToTestValue"; label: qsTr("≠ Test value"); checked: true }
      RadioButton { value: "greaterThanTestValue"; label: qsTr("> Test value") }
      RadioButton { value: "lessThanTestValue"; label: qsTr("< Test value") }
    }

    DoubleField { name: "testValue"; label: qsTr("Test value: "); defaultValue: 0.5 ; max: 1; decimals: 2}

    Group
    {
      title: qsTr("Plots")
      CheckBox
      {
        name: "descriptivesPlots"
        label: qsTr("Descriptive plots")
        PercentField { name: "descriptivesPlotsConfidenceInterval"; label: qsTr("Confidence Interval"); defaultValue: 95 }
      }
    }
  }
  ```
  ![Image example](img/qml-guide/general_example.png)

</details>

## Advanced Usage
QML is a very flexible format, besides giving you access to all of the built-in components and our JASP-components that are detailed under [components](#components) you can also add your own components! If you add a qml-file to the [qml directory](jasp-module-structure.md#qml), for instance `Example.qml`, then it will be treated as a component by all other files in the directory. Make sure to give the file an actual capital as first letter though, otherwise qml will not see it as a component. Then you can use it in another qml file simply by adding `Example { id: yourExampleComponent }` and set any of the properties the root-component of your component if desired.

This will give you the opportunity to create reusable parts, for instance, each of your analyses might share a common core. You could add this to a `Core.qml` and then this could be part of each analysis and be exactly the same everywhere. If you then also make sure to have a common function in R that uses the options specified in the `Core.qml`-component you can reuse that as well.

The possibilities here are rather extended and possibly even endless. See [the Qt QML tutorials](https://doc.qt.io/qt-6/qml-tutorial.html) or the [official documentation](https://doc.qt.io/qt-6/qtqml-index.html) for more information on this.


## Custom Imports
To allow other jasp modules to reuse your qml code you need to turn it into a "QML Module" and you do this by adding a textfile to you `inst` folder called `qmldir`.
This file specifies which qml-components your module makes available to other modules.

For instance, suppose you want to share the entire `Descriptives` analysisform with other modules you can create `jaspDescriptives/qmldir` and that should contain:
```
module <jaspDescriptives>
Descriptives 1.0 qml/Descriptives.qml
```

And then suppose you want to use it in any other module you can simply do `import jaspDescriptives 1.0` and use it directly as `Descriptives {}`.

There is only small thing to keep in mind, when your module is loaded in JASP it can only use qml modules from jasp modules that are installed in jasp.
This means that if your jasp module depends on another, like the above `jaspDescriptives`, you will get the r-code from the dependency-rpkg.
But the qml will come from the loaded `jaspDescriptives` in JASP. This is far from ideal because it can lead to conflicts between the r-code and qml.

There is sadly no way around this at the moment though. But this can be worked around once we have an online module library. Then we can just force the dependencies to be installed fully.
If it turns out it is too much of a problem we could also consider using multiple qml-engines or something, but for now that seems overkill.
