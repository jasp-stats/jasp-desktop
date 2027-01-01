#ifndef TESTEDITING_H
#define TESTEDITING_H

#include <QObject>
#include <QtTest>

class MainWindow;
class DataSetView;
class DataSet;

/// undo -> view: the editing regression suite the user asked for. It hosts ONE real MainWindow with
/// the full QML user interface loaded (but no R engines: data editing does not need them), loads
/// debug.csv the production way, and then performs data-editing actions through the exact commands
/// the UI pushes (the undo stack). After every action the *real* DataSetView of that MainWindow must
/// SHOW the new values - queried through DataSetViewBase::shownText, which reads a live item's actual
/// context when one is on screen and otherwise what a recreation would show - and after undoing, the
/// old values must be visible again. This is the end-to-end invariant: if undo -> view works here,
/// then undo -> model and model -> view work too; finer-grained signal-contract tests can drill into
/// those two separately later.
class TestEditing : public QObject
{
	Q_OBJECT

private slots:
	void initTestCase();
	void cleanupTestCase();

	//A single-cell edit (SetDataCommand, the in-cell editor's commit path) becomes visible, and
	//undoing it restores the old value in the view as well.
	void testCellEditBecomesVisible();

	//The in-cell editor round trip through REAL keys: F2 opens the editor on the current cell,
	//typing goes into it, Return commits-and-moves-down (an undoable edit like any other), and
	//Escape cancels without writing. The suites otherwise commit through setData directly - this
	//pins the editor's own key contract.
	void testCellEditorKeysCommitAndCancel();

	//THE reported bug: a paste whose rectangle fits entirely inside the existing data used to emit
	//no model signal at all, so the view kept showing the old values until some unrelated reset.
	void testSameSizePasteBecomesVisible();

	//Paste carries labels as well as values: with a label that differs from the value, every cell
	//sharing that value changes display (labels are keyed by value).
	void testPasteWithLabelsBecomesVisible();

	//A paste taller than the dataset grows it (into the virtual area) and the pasted cells that are
	//on screen show the pasted values.
	void testPasteGrowingRowsIntoVirtualAreaBecomesVisible();

	//A paste beyond the last column creates new (named) columns in the virtual area.
	void testPasteNewColumnsIntoVirtualAreaBecomesVisible();

	//The other editing actions that funnel through pasteSpreadsheet: cellsClear (Delete) and the
	//fill down / fill right menu actions.
	void testCellsClearAndFillsBecomeVisible();

	//Removing rows and undoing that removal (which is itself a pasteSpreadsheet of the old values).
	void testRemoveRowsAndUndoBecomeVisible();

	//Typing a string into a scale column turns the cell into a missing value: the view must show the
	//missing-value symbol, not the string.
	void testStringIntoScaleColumnShowsMissingSymbol();

	//Ctrl+click a few disconnected cells, copy, paste elsewhere: only the ctrl-selected cells carry
	//values, the gaps keep whatever was there; undo restores.
	void testDisjunctPasteBecomesVisible();

	//Cut = copy + clear: the source cells show the missing-value symbol, pasting elsewhere brings the
	//values back, and undo restores everything.
	void testCutBecomesVisible();

	//Editing a cell in the virtual area (navigated to the way users do, via go-to row) grows the
	//dataset through the undo stack and the value shows up on screen.
	void testEditIntoVirtualRowsBecomesVisible();

	//Editing while a row sort is active: the queued re-sort moves rows and the view must show the
	//sorted order with the edited value at its new position.
	void testEditWhileSortedBecomesVisible();

	//Editing/pasting with the column filter active (not all columns visible): shown coordinates must
	//land in the right raw columns.
	void testEditWithColumnFilterBecomesVisible();

	//Editing/pasting with rows filtered out (not all rows visible): shown coordinates must land in
	//the right raw rows.
	void testEditWithRowFilterBecomesVisible();

	//Pasting external clipboard content (not copied from JASP): the parsing path, including strings
	//landing in numeric columns (missing-value symbols).
	void testExternalClipboardPasteBecomesVisible();

	//removeColumns + undo, resizeData + undo, and columnReverseValues (a mass value change) must all
	//become visible.
	void testColumnOperationsBecomeVisible();

	//A sequence of edits with undo/redo interleaved: the view must match the data at every step.
	void testUndoRedoSequenceStaysConsistent();

	//A column inserted outside of the data ends up at its edge, undo has to remove it from there.
	void testUndoOfColumnInsertedOutsideTheData();

	//A new column goes behind the last one, also when the data view hides some of them
	void testNewColumnBehindHiddenColumns();

	//Naming a new column in the column window adds it where it was asked for and then shows it,
	//also when columns in between have to be added.
	void testColumnWindowFollowsNewColumn();

	//The column window closes when its column is removed.
	void testColumnWindowClosesWithItsColumn();
	//Selecting columns does not change the code of a computed column, and does not add anything to undo.
	void testSelectingColumnsKeepsComputedCode();

	//A computed column is computed again with the filter that is chosen for it, and follows that filter when it is renamed or removed.
	void testComputedColumnFollowsItsFilter();

	//Regression: Filter::provideInfo used to throw for SignalsBlocked, which SourceItem::_resetModel
	//asks on every model reset - a mode switch with a filter window open aborted the app.
	void testFilterProvideInfoAnswersSignalsBlocked();

	//Regression: a right-click on a data cell never showed the data menu (the handler tested
	//mouse.buttons, already Qt.NoButton in onClicked). The menu must open and, like Excel,
	//the right-click must select an unselected cell.
	void testRightClickCellSelectsAndShowsMenu();

	//Regression, analysis mode: right-clicking a data cell did nothing at all (the broken
	//mouse.buttons check AND the dataMode gate). The right-click itself must NOT switch to the
	//data (editing) mode anymore - the menu opens in whatever mode is showing, and only an entry
	//that writes data asks for the mode, per action, through DataSetViewBase::dataModeRequested
	//(MainWindow hooks it up to the ribbon; the switch runs synchronously inside the action, so
	//the action then simply runs). The old flip ran through onClicked, so this is also the
	//end-to-end proof that the right-click reaches the cell delegate's handler at all.
	void testRightClickCellInAnalysisModeShowsMenuWithoutSwitchingMode();

	//Regression: dragging a column header's resize handle grew the column only by the very first
	//move event (the mid-drag rebuild canceled the mouse grab) and the release never persisted the
	//width. Every move step must grow the width and the release must persist it on the Column.
	void testColumnResizeDragFollowsEveryMoveAndPersists();

	// Ctrl+F opens the data find bar: after clicking a cell (data and analysis mode), with the focus
	// outside the data view while there are no results to search, and with the physical Control key
	// on macOS. The results page's Ctrl+F used to cancel it out (two shortcuts on one key run neither).
	void testCtrlFOpensDataFindBar();

	// The cell a find lands on gets the find-match color in every mode (the selection is only drawn in
	// the data mode); the color follows the next match and goes away when the find bar closes or the
	// rows are re-sorted.
	void testFindMatchIsColoredOutsideEditMode();

	// Find is a bar directly under the grid, hidden by default: opening it takes the grid's bottom (the
	// grid gets shorter), the Replace row grows it, and its close button or Escape hides it again.
	void testFindBarSitsUnderTheGrid();

	// Reopening Find (a second Ctrl+F) keeps the previous search text without selecting it: the cursor
	// waits at its end.
	void testFindReopensWithoutSelectingTheText();

	// A find while a cell editor is open must commit & close it (navigation commits, like select()
	// does). A find that leaves the editor open on a cell that is no longer the current one wedges
	// the keyboard: keyPressEvent swallows every key while _editing is true, until a cell is
	// clicked. The editor's text was already committed when the focus moved away; the find just
	// has to close the zombie.
	void testFindClosesAnOpenEditorAndKeepsTheKeyboardAlive();

	// Opening the Replace row from the analysis mode switches to the data mode, where cells are editable.
	void testReplaceSwitchesToDataMode();

	//The Resize dialog now pre-fills the RAW counts and the shrink acts on the raw table: resizing
	//with the defaults while a column filter is active must not delete the hidden columns.
	void testResizeWithColumnFilterKeepsHiddenColumns();

	//A structural change (deleting a column) after an edit was undone must drop the redo stack:
	//a redo would replay the old edit into the shifted table.
	void testRedoAfterStructuralChangeIsDropped();

	//Fill down/paste/clear funnel through pasteSpreadsheet, which must skip computed columns (the
	//user cannot type into them either): their values stay exactly as the engine computed them.
	void testFillDownSkipsComputedColumns();

	//The in-cell editor's highlight rectangle must light up while the user is actually editing
	//(it used to bind to a property that does not exist, so it never showed).
	void testEditModeShowsEditorHighlight();

	//Performance annex, not a regression suite: a generated 100k x 10 dataset (the
	//testLargeLoadViewSignalCounts mix: numbers, currency, dates, datetimes, labels) loaded through
	//the real QML data view, then the editing lifecycle (mode switch, 100 cell edits, column
	//add+rename, undo/redo of the edits) and the find bar's searchNow, all measured with
	//QElapsedTimer and logged as "[timing] <phase> <ms>" lines (phases: load, edit_mode,
	//edits_total, edits_avg, column_add_rename, undo_total, redo_total, search_first,
	//search_repeat, total; search_match_count logs the number of matches, not ms). Loose bounds
	//only: the value is in the logged timings, so nothing here may fail on a slow CI box.
	void testEditingPerfSynthetic100k();

	//Deleting the only dataset must clear the rendered grid immediately and return to the
	//welcome page: the destroyed filter/sorted-data leaves the table proxy without a source,
	//and no cell edit may be needed to get rid of the old contents.
	void testDeletingOnlyDataSetClearsTheView();

	//Regression: rapid back-to-back .xlsx syncs while DataSetView/SortedData/DataSetTableModel
	//are live in data mode must not hit cross-thread sendEvent asserts, turn off dataFileSynch,
	//hang, or crash, and the view must end on the final workbook's values.
	void testRapidMultiSyncInDataModeNoCrash();

	//Removing a column takes it out of the code of filters and computed columns, and undo puts it back.
	void testUndoOfRemovedColumnRestoresCode();

private:
	///Fresh dataset per test, loaded exactly the way production does, with a clean undo stack.
	void	_loadDebugCsv();

	///_loadDebugCsv's body for any csv path: create the dataset, import, notify the UI and wait
	///until the view is built and settled. Also what the perf annex times as its load phase.
	void	_loadCsv(const QString & csvPath);

	///Whether the cell editor's highlight is currently showing; re-fetches the item every call
	///because the editor can be destroyed by a model reset at any moment.
	bool	_editorHighlightVisible();

	MainWindow	*	_mainWindow	= nullptr;
	DataSetView	*	_view		= nullptr;
	DataSet		*	_dataSet	= nullptr;
};

#endif // TESTEDITING_H
