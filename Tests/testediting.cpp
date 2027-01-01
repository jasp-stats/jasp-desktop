#include "testediting.h"

#include "testinfo.h"
#include "tempfiles.h"
#include "processinfo.h"
#include "dirs.h"
#include "qutils.h"
#include "data/datasetpackage.h"
#include "data/importers/csvimporter.h"
#include "data/importers/excelimporter.h"
#include "datasetsyncer.h"
#include <QFile>
#include <QFileInfo>
#include <QTemporaryDir>
#include "atomicreplace.h"
#include "data/expanddataproxymodel.h"
#include "data/columnmodel.h"
#include "qquick/datasetview.h"
#include "mainwindow.h"
#include "utilities/settings.h"
#include "utilities/desktopcommunicator.h"
#include "dataset.h"
#include "undostack.h"
#include "column.h"
#include "emptyvalues.h"
#include "filter.h"
#include "datasettablemodel.h"
#include "modules/ribbonmodel.h"
#include <QScopeGuard>
#include <QPointer>

#include <QtWebEngineQuick/qtwebenginequickglobal.h>
#include <QSignalSpy>
#include <QGuiApplication>
#include <QCoreApplication>
#include <QClipboard>
#include <QtTest>
#include <QQuickItem>
#include <QQuickWindow>
#include <QMouseEvent>
#include <QElapsedTimer>
#include <fstream>
#include <random>

QTEST_MAIN(TestEditing)

void TestEditing::initTestCase()
{
	//Keep the session dir out of the CWD, see TestAll::initTestCase / TestDebugData::initTestCase.
	Dirs::setLocalAppdataDir(QDir::tempPath().toStdString() + "/jasp-test-runs");
	TempFiles::init(ProcessInfo::currentPID());
	Settings::informSettingsThatThisIsATest(); //deterministic Settings behaviour

	QCoreApplication::setApplicationName("JASPTest"); //makes MainWindow::checkForUpdates() bail out

	//The full QML UI contains WebEngine views (ChatWindow, results page), so WebEngine must be
	//initialized before MainWindow creates its QQmlApplicationEngine (same order as main.cpp, and
	//the same thing TestAll::testMainWindowShowsFilterWindow does).
	QtWebEngineQuick::initialize();

	//The QML UI loads (the real DataSetView exists and is visible under xvfb) but the R engines
	//never start. Everything engine-driven (analysis/filter re-runs, computed columns) stays
	//inert, which data editing does not depend on.
	qputenv("JASP_TEST_NOENGINE", "1");

	//MainWindow constructs the one-and-only DataSetPackage singleton, so no other package may exist.
	QVERIFY(DataSetPackage::pkg() == nullptr);

	_mainWindow = new MainWindow(nullptr);

	QSignalSpy qmlLoadedSpy(_mainWindow, &MainWindow::qmlLoadedChanged);
	QTRY_VERIFY(!qmlLoadedSpy.isEmpty()); //loadQML() runs from a QTimer::singleShot in the ctor

	//The real data view of the loaded QML UI (loadQML throws when it did not load)
	_view = DataSetView::mainDataViewer();
	QVERIFY(_view != nullptr);

	//All editing actions run in data mode, the editing mode: fills guard on it, cells are editable
	//and the virtual blank area is active - exactly the state a user edits data in. This is the
	//same route the ribbon's "Edit Data" button takes.
	RibbonModel * ribbon = _mainWindow->findChild<RibbonModel*>();
	QVERIFY(ribbon != nullptr);
	ribbon->setDataMode(true);
}

void TestEditing::cleanupTestCase()
{
	_dataSet = nullptr;
	_view	= nullptr;

	delete _mainWindow;
	_mainWindow = nullptr;
}

void TestEditing::_loadDebugCsv()
{
	_loadCsv(_testLibrary().absoluteFilePath("csv/debug.csv"));
}

void TestEditing::_loadCsv(const QString & csvPath)
{
	//Load a dataset the way production does: into the package owned by MainWindow, mark it as the
	//shown dataset and then notify the UI (newDataLoaded -> MainWindow::populateUIfromDataSet).
	//The new dataset carries its own fresh (empty) undo stack, which setShownDataSet makes current,
	//so every test starts with clean undo history without touching any other stack.
	DataSet * dataSet = DataSetPackage::pkg()->createDataSet();
	QVERIFY(dataSet != nullptr);

	DataSetPackage::pkg()->workspace()->setShownDataSet(dataSet);
	DataSetPackage::pkg()->workspace()->refresh();

	//With MainWindow connected, askCsvDelimiterSignal would otherwise open a CSV delimiter dialog
	//and deadlock the synchronous import on the main thread.
	DesktopCommunicator::singleton()->setKnownCsvDelimiter(',');

	CSVImporter importer;
	importer.loadDataSet(fq(csvPath), dataSet, [](int){});
	DataSetPackage::pkg()->newDataLoaded();

	_dataSet = dataSet;

	//The viewport must be built and the view visible: the in-place update machinery (and with it
	//this whole suite) only runs on a visible view.
	QTRY_VERIFY(_view->isVisible());
	QTRY_VERIFY(_view->getColumnHeader(0) != nullptr);

	//Let the queued UI work that newDataLoaded triggered (MainWindow::populateUIfromDataSet and
	//friends) run to completion before the test body starts interacting. The import batch's
	//single end-of-load rebuild no longer provides the storm of rebuilds that used to give the
	//queued populate a natural settling window, and these two QTRYs short-circuit (headers are
	//already built by the batch-end reset) - so without this wait, a test body racing the
	//populate sees the layout churn mid-interaction (the right-click tests).
	QTest::qWait(100);

	//...and make sure the view owns the keyboard again: the queued populate (or the visibility
	//changes it drives) may have moved active focus, and the F2/typing tests drive the grid
	//through window-level key events.
	_view->forceActiveFocus();
}

//Convenience: the expanded model is the view's model, and going through it is exactly what the UI
//does (setData wraps into a SetDataCommand on the undo stack, pasteSpreadsheet into a
//PasteSpreadsheetCommand macro).
static ExpandDataProxyModel * expandedModelOf(DataSetView * view)
{
	return view->findChild<ExpandDataProxyModel*>();
}

//A real, currently visible cell to click, plus the click position: the column header sits exactly
//above its column and the row header exactly left of its row, so their centers give the cell's
//center. Takes the FIRST laid-out (i.e. visible) column - the right side of the window is covered
//by the closed-but-still-visible modules-menu drawer - and the SECOND laid-out row, because the
//top row can stick halfway out of the clipped area. False when nothing is laid out yet.
static bool findVisibleCell(DataSetView * view, int maxRow, int maxCol, int & row, int & col, QPointF & center)
{
	row = col = -1;

	int laidOutRows = 0;
	for(int r = 0; r <= maxRow && row < 0; r++)
		if(QQuickItem * header = view->getRowHeader(r))
			if(header->isVisible() && ++laidOutRows >= 2)
				row = r;

	for(int c = 0; c <= maxCol && col < 0; c++)
		if(QQuickItem * header = view->getColumnHeader(c))
			if(header->isVisible())
				col = c;

	if(row < 0 || col < 0)
		return false;

	QQuickItem * columnHeader = view->getColumnHeader(col);
	QQuickItem * rowHeader	  = view->getRowHeader(row);

	center = QPointF(columnHeader->mapToScene(QPointF(columnHeader->width() / 2, 0)).x(),
					 rowHeader->mapToScene(QPointF(0, rowHeader->height() / 2)).y());

	QQuickWindow * window = view->window();
	return	window &&
			center.x() >= 0 && center.y() >= 0 &&
			center.x() < window->width() && center.y() < window->height();
}

//A cell whose layout has SETTLED: after a dataset load or a mode switch, queued recalculations
//(row-number width, viewport changes) keep shifting the grid for a few event-loop rounds, and a
//synthesized click must hit what was found. Loops until two consecutive finds agree.
static bool findStableCell(DataSetView * view, int maxRow, int maxCol, int & row, int & col, QPointF & center)
{
	for(int attempt = 0; attempt < 40; attempt++)
	{
		int		r = -1, c = -1;
		QPointF	p;

		if(findVisibleCell(view, maxRow, maxCol, r, c, p) && r == row && c == col && p == center)
			return true;	//same cell and position as the previous find: stable

		row = r; col = c; center = p;
		QTest::qWait(50);
	}

	return false;
}

//The data menu (CustomMenu, declared in MainWindow.qml and resolved from the data view's QML
//context) is a FocusScope with a showMe property. True when one is shown.
static bool dataMenuShown(QQuickWindow * window)
{
	bool shown = false;

	std::function<void(QQuickItem *)> walk = [&](QQuickItem * item)
	{
		const QVariant showMe = item->property("showMe");
		if(showMe.isValid() && showMe.toBool())
			shown = true;

		for(QQuickItem * child : item->childItems())
			walk(child);
	};

	if(window)
		walk(window->contentItem());

	return shown;
}

//Synthesize a mouse event directly on the window. Unlike the QTest::mouse* helpers this can deliver
//button-held move events (QTest::mouseMove moves with no buttons pressed), which is what a drag
//test needs; QQuickWindow routes them through its delivery agent exactly like real input.
static void sendWindowMouseEvent(QQuickWindow * window, QEvent::Type type, const QPointF & local, Qt::MouseButtons buttons, Qt::MouseButton button)
{
	QMouseEvent event(type, local, window->mapToGlobal(local.toPoint()), button, buttons, Qt::NoModifier);
	QCoreApplication::sendEvent(window, &event);
}

void TestEditing::testCellEditBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal	= _dataSet->getColumnIndex("contNormal");
	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	QVERIFY(colContNormal >= 0 && colFacGender >= 0);

	//A scale cell edit: typed through the real commit path (role 0, like the in-cell editor's
	//commitEdit does), wrapped into a SetDataCommand by the expanded model.
	QVERIFY(expanded->setData(expanded->index(2, colContNormal), "42", 0));
	QCOMPARE(_view->shownText(2, colContNormal), QString("42"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colContNormal)).toString(), QString("42"));

	//A labeled (nominal text) cell edit that reuses an existing label
	QVERIFY(expanded->setData(expanded->index(0, colFacGender), "f", 0));
	QCOMPARE(_view->shownText(0, colFacGender), QString("f"));
	QCOMPARE(_dataSet->data(_dataSet->index(0, colFacGender)).toString(), QString("f"));

	//Unaffected cells are unaffected
	QCOMPARE(_view->shownText(0, colContNormal), QString("0.99122228"));
	QCOMPARE(_view->shownText(1, colFacGender), QString("f"));

	//Undoing must restore the old values in the view too
	expanded->undo();
	QCOMPARE(_view->shownText(0, colFacGender), QString("m"));
	expanded->undo();
	QCOMPARE(_view->shownText(2, colContNormal), QString("1.576301642"));
}

void TestEditing::testCellEditorKeysCommitAndCancel()
{
	_loadDebugCsv();

	const int maxCol = _dataSet->getColumnIndex("contNormal");
	QVERIFY(maxCol >= 0);

	//Click a real cell so the grid owns the keyboard, then open the in-cell editor with F2
	QQuickWindow * window = _view->window();
	int row = -1, col = -1;
	QPointF center;
	QVERIFY2(findStableCell(_view, _dataSet->rowCount() - 1, maxCol, row, col, center), "no stable cell found");

	sendWindowMouseEvent(window, QEvent::MouseButtonPress,	center, Qt::LeftButton, Qt::LeftButton);
	sendWindowMouseEvent(window, QEvent::MouseButtonRelease, center, Qt::NoButton,	Qt::LeftButton);
	QCOMPARE(_view->currentRow(), row);
	QCOMPARE(_view->currentCol(), col);

	const QString wasShown	= _view->shownText(row, col);
	const QString wasData	= _dataSet->data(_dataSet->index(row, col)).toString();

	//The results webview's delayed populate-JS (setScrollAtAll) can steal active focus between
	//the click and here (it lands whenever the webengine gets around to it), and window-level
	//key events go to the focused item: make sure the grid owns the keyboard before driving it.
	_view->forceActiveFocus();

	QTest::keyClick(window, Qt::Key_F2);
	QTRY_VERIFY(_view->editing());

	//Typing goes into the editor; F2 edits IN PLACE with the caret at the end of the existing
	//content (Excel semantics), so the typed digits land after what was there. Return commits
	//and moves down one cell.
	QTest::keyClick(window, Qt::Key_4);
	QTest::keyClick(window, Qt::Key_2);
	QTest::keyClick(window, Qt::Key_Return);
	QVERIFY2(!_view->editing(), "the editor did not close on Return");
	QCOMPARE(_view->currentRow(), row + 1);
	QCOMPARE(_dataSet->data(_dataSet->index(row, col)).toString(), wasData + "42");
	QCOMPARE(_view->shownText(row, col), wasData + "42");

	//...and it was an undoable edit, like every commit
	expandedModelOf(_view)->undo();
	QCOMPARE(_view->shownText(row, col), wasShown);
	QCOMPARE(_dataSet->data(_dataSet->index(row, col)).toString(), wasData);

	//Escape cancels: what was typed is gone, the cell keeps its value, the current cell stays
	QTest::keyClick(window, Qt::Key_F2);
	QTRY_VERIFY(_view->editing());
	const int cancelRow = _view->currentRow(), cancelCol = _view->currentCol();
	const QString beforeEscape = _dataSet->data(_dataSet->index(cancelRow, cancelCol)).toString();
	QTest::keyClick(window, Qt::Key_9);
	QTest::keyClick(window, Qt::Key_9);
	QTest::keyClick(window, Qt::Key_9);
	QTest::keyClick(window, Qt::Key_Escape);
	QVERIFY2(!_view->editing(), "the editor did not close on Escape");
	QCOMPARE(_view->currentRow(), cancelRow);
	QCOMPARE(_view->currentCol(), cancelCol);
	QCOMPARE(_dataSet->data(_dataSet->index(cancelRow, cancelCol)).toString(), beforeEscape);
	QCOMPARE(_view->shownText(cancelRow, cancelCol), beforeEscape);
}

void TestEditing::testSameSizePasteBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colFacGender		= _dataSet->getColumnIndex("facGender");
	const int colFacExperim		= _dataSet->getColumnIndex("facExperim");
	QVERIFY(colFacGender >= 0 && colFacExperim >= 0);

	//A 2x2 block pasted over existing cells, inside the visible viewport. Debug.csv has
	//facGender = m,f,m and facExperim = control,experimental,control on the first rows, so this
	//changes every pasted cell. The values are column-major ([col][row]), as pasteSpreadsheet takes them.
	const std::vector<std::vector<QString>> values = {
		{ "m",	"f"				},	//facGender		rows 1-2: f->m, m->f
		{ "control", "experimental"	}	//facExperim	rows 1-2: swapped
	};

	expanded->pasteSpreadsheet(1, colFacGender, values, {});

	QCOMPARE(_view->shownText(1, colFacGender),	QString("m"));
	QCOMPARE(_view->shownText(2, colFacGender),	QString("f"));
	QCOMPARE(_view->shownText(1, colFacExperim),	QString("control"));
	QCOMPARE(_view->shownText(2, colFacExperim),	QString("experimental"));

	//The dataset got the same values (undo -> model/DataSet)
	QCOMPARE(_dataSet->data(_dataSet->index(1, colFacGender)).toString(), QString("m"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colFacExperim)).toString(), QString("experimental"));

	//And undoing the paste restores the old values in the view
	expanded->undo();
	QCOMPARE(_view->shownText(1, colFacGender), QString("f"));
	QCOMPARE(_view->shownText(2, colFacExperim), QString("control"));
}

void TestEditing::testPasteWithLabelsBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colFacFive = _dataSet->getColumnIndex("facFive");
	QVERIFY(colFacFive >= 0);

	//facFive holds 1..5. Pasting value "1" with label "uno" gives the pasted cell a new label
	//variant for value 1 (a *new* label is created next to the existing "1", it does not rename it,
	//so other rows with value 1 keep their display). Whatever the model decides, the view must show
	//exactly what the model holds afterwards - that is the invariant under test here.
	const std::vector<std::vector<QString>> values = { { "1" } };
	const std::vector<std::vector<QString>> labels = { { "uno" } };

	expanded->pasteSpreadsheet(0, colFacFive, values, labels);

	QCOMPARE(_dataSet->data(_dataSet->index(0, colFacFive)).toString(), QString("uno")); //the paste landed in the model
	QCOMPARE(_view->shownText(0, colFacFive), _dataSet->data(_dataSet->index(0, colFacFive)).toString());
	QCOMPARE(_view->shownText(5, colFacFive), _dataSet->data(_dataSet->index(5, colFacFive)).toString());

	expanded->undo();
	QCOMPARE(_view->shownText(0, colFacFive), _dataSet->data(_dataSet->index(0, colFacFive)).toString());
	QCOMPARE(_dataSet->data(_dataSet->index(0, colFacFive)).toString(), QString("1"));
}

void TestEditing::testPasteGrowingRowsIntoVirtualAreaBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);

	const int rowsBefore = _dataSet->rowCount();

	//A single column of 130 values pasted at row 0: taller than the dataset (100 rows), so the
	//dataset grows to 130 rows - the pasted cells in the first screenful are live items and must
	//show the pasted values.
	std::vector<std::vector<QString>> values(1);
	for(int r = 0; r < 130; r++)
		values[0].push_back(QString::number(1000 + r));

	expanded->pasteSpreadsheet(0, colContNormal, values, {});

	QCOMPARE(_dataSet->rowCount(), rowsBefore + 30);
	QVERIFY(expanded->rowCount() >= rowsBefore + 30); //the expanded model adds its virtual rows on top in data mode

	for(int r = 0; r < 6; r++)
		QCOMPARE(_view->shownText(r, colContNormal), QString::number(1000 + r));

	//The rest of the pasted column landed in the dataset too (it is scrolled out of the viewport,
	//so shownText there reports what a recreation would show)
	QCOMPARE(_view->shownText(129, colContNormal), QString("1129"));
}

void TestEditing::testPasteNewColumnsIntoVirtualAreaBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colsBefore = _dataSet->columnCount();

	//Paste one named column just beyond the last column: the dataset grows a column named "pasted".
	const std::vector<std::vector<QString>> values = { { "11", "22", "33" } };
	const QStringList colNames = { "pasted" };

	expanded->pasteSpreadsheet(0, colsBefore, values, {}, colNames);

	QCOMPARE(_dataSet->columnCount(), colsBefore + 1);
	QCOMPARE(_dataSet->column(colsBefore)->name(), std::string("pasted"));

	QCOMPARE(_view->shownText(0, colsBefore), QString("11"));
	QCOMPARE(_view->shownText(2, colsBefore), QString("33"));
}

void TestEditing::testCellsClearAndFillsBecomeVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	const int colContBinom	= _dataSet->getColumnIndex("contBinom");
	const int colContGamma	= _dataSet->getColumnIndex("contGamma");
	QVERIFY(colFacGender >= 0 && colContBinom >= 0 && colContGamma >= 0);

	//cellsClear (the Delete action) empties the selected cells: a cleared labeled cell shows the
	//missing-value symbol.
	_view->select(1, colFacGender, false, false);
	_view->select(2, colFacGender, true, false);
	_view->cellsClear();

	QCOMPARE(_view->shownText(1, colFacGender), tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(2, colFacGender), tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(0, colFacGender), QString("m")); //outside the selection: untouched

	//fillDown (Ctrl+D): the top cell's value fills the rest of the selection. contBinom is 1,0,0,1
	//on the first rows, so rows 1-3 change to "1".
	_view->select(0, colContBinom, false, false);
	_view->select(3, colContBinom, true, false);
	_view->fillDown();

	for(int r = 0; r <= 3; r++)
		QCOMPARE(_view->shownText(r, colContBinom), QString("1"));

	//fillRight: the leftmost cell's value fills the rest of the selection row-wise. contBinom (col 3)
	//is left of contExpon (col 4), so selecting contBinom first and extending to contExpon fills
	//contBinom's "1" into contExpon (originally "1.7E-20" on row 0).
	_view->select(0, colContBinom, false, false);
	_view->select(0, _dataSet->getColumnIndex("contExpon"), true, false);
	_view->fillRight();

	QCOMPARE(_view->shownText(0, _dataSet->getColumnIndex("contExpon")), QString("1"));
}

void TestEditing::testRemoveRowsAndUndoBecomeVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colFacGender = _dataSet->getColumnIndex("facGender");
	QVERIFY(colFacGender >= 0);

	QCOMPARE(_dataSet->rowCount(), 100);

	//RemoveRowsCommand: the command the UI pushes for row deletion. facGender is m,f,m,f on the
	//first rows, so after removing row 2 the row that showed "m" there shows the old row 3's "f".
	UndoStack::singleton()->pushCommand(new RemoveRowsCommand(_dataSet, 2, 1));

	QCOMPARE(_dataSet->rowCount(), 99);
	QCOMPARE(_view->shownText(2, colFacGender), QString("f"));

	//The undo of a row removal is itself a pasteSpreadsheet of the old values: the view must show
	//the restored row again.
	expanded->undo();

	QCOMPARE(_dataSet->rowCount(), 100);
	QCOMPARE(_view->shownText(2, colFacGender), QString("m"));
}

void TestEditing::testStringIntoScaleColumnShowsMissingSymbol()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);

	//A string into a scale column: the cell becomes a missing value and the view shows the
	//missing-value symbol, not the string.
	QVERIFY(expanded->setData(expanded->index(3, colContNormal), "abc", 0));
	QCOMPARE(_view->shownText(3, colContNormal), tq(EmptyValues::displayString()));

	//Undo restores the number
	expanded->undo();
	QCOMPARE(_view->shownText(3, colContNormal), QString("0.947933415"));
}

void TestEditing::testDisjunctPasteBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colDebString = _dataSet->getColumnIndex("debString");
	QVERIFY(colDebString >= 0);

	//debString's first values are h,l,o,m,z,x
	const QString v0 = _dataSet->data(_dataSet->index(0, colDebString)).toString();
	const QString v2 = _dataSet->data(_dataSet->index(2, colDebString)).toString();
	const QString v5 = _dataSet->data(_dataSet->index(5, colDebString)).toString();

	//Remember the untouched originals of the paste target, to assert the gaps stay untouched
	QStringList originals;
	for(int r = 10; r <= 15; r++)
		originals << _dataSet->data(_dataSet->index(r, colDebString)).toString();

	//Ctrl+click three disconnected cells in one column
	_view->select(0, colDebString, false, true);
	_view->select(2, colDebString, false, true);
	_view->select(5, colDebString, false, true);

	_view->copy();
	_view->paste(QPoint(colDebString, 10));

	//Only the ctrl-selected cells carry values; the gaps keep their originals
	QCOMPARE(_view->shownText(10, colDebString), v0);
	QCOMPARE(_view->shownText(11, colDebString), originals[1]);
	QCOMPARE(_view->shownText(12, colDebString), v2);
	QCOMPARE(_view->shownText(13, colDebString), originals[3]);
	QCOMPARE(_view->shownText(14, colDebString), originals[4]);
	QCOMPARE(_view->shownText(15, colDebString), v5);

	//The data got the same values (undo -> model/DataSet)
	QCOMPARE(_dataSet->data(_dataSet->index(10, colDebString)).toString(), v0);
	QCOMPARE(_dataSet->data(_dataSet->index(12, colDebString)).toString(), v2);

	//Undo restores the originals in the view
	expanded->undo();
	for(int r = 10; r <= 15; r++)
		QCOMPARE(_view->shownText(r, colDebString), originals[r - 10]);
}

void TestEditing::testCutBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	const int colFacExperim	= _dataSet->getColumnIndex("facExperim");
	QVERIFY(colFacGender >= 0 && colFacExperim >= 0);

	//Remember the paste target's originals
	const QString targetFacGender	= _dataSet->data(_dataSet->index(10, colFacGender)).toString();
	const QString targetFacExperim	= _dataSet->data(_dataSet->index(11, colFacExperim)).toString();

	//Cut a 2x2 block (facGender rows 0-1 are m,f; facExperim rows 0-1 are control,experimental)
	_view->select(0, colFacGender, false, false);
	_view->select(1, colFacExperim, true, false);
	_view->cut();

	//The cut cells are cleared to the missing-value symbol...
	QCOMPARE(_view->shownText(0, colFacGender),	tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(1, colFacGender),	tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(0, colFacExperim), tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(1, colFacExperim), tq(EmptyValues::displayString()));

	//...and pasting elsewhere brings the values back
	_view->paste(QPoint(colFacGender, 10));

	QCOMPARE(_view->shownText(10, colFacGender),	QString("m"));
	QCOMPARE(_view->shownText(11, colFacGender),	QString("f"));
	QCOMPARE(_view->shownText(10, colFacExperim),	QString("control"));
	QCOMPARE(_view->shownText(11, colFacExperim),	QString("experimental"));

	//Undo the paste, then the cut: everything back to the originals
	expanded->undo();
	QCOMPARE(_view->shownText(10, colFacGender),	targetFacGender);
	QCOMPARE(_view->shownText(11, colFacExperim),	targetFacExperim);

	expanded->undo();
	QCOMPARE(_view->shownText(0, colFacGender),		QString("m"));
	QCOMPARE(_view->shownText(1, colFacExperim),	QString("experimental"));
}

void TestEditing::testEditIntoVirtualRowsBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);

	//Navigate into the virtual area the way the user does (go-to row, 1-based): the current cell
	//moves there, the blank area grows and the row is on screen.
	QVERIFY(_view->goToRow(105)); //0-based 104, beyond the 100 data rows
	QTRY_VERIFY(_view->getRowHeader(104) != nullptr); //the row is in the viewport

	//Editing that cell grows the dataset through the undo stack (resize -> InsertRowsCommand) and
	//the value lands, visibly.
	QVERIFY(expanded->setData(expanded->index(104, colContNormal), "77", 0));

	QCOMPARE(_dataSet->rowCount(), 105);
	QCOMPARE(_dataSet->data(_dataSet->index(104, colContNormal)).toString(), QString("77"));
	QCOMPARE(_view->shownText(104, colContNormal), QString("77"));

	//One undo removes the value and the added rows together
	expanded->undo();
	QCOMPARE(_dataSet->rowCount(), 100);
}

void TestEditing::testEditWhileSortedBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);

	const int colFacFive = _dataSet->getColumnIndex("facFive");
	QVERIFY(colFacFive >= 0);

	//facFive is 1,2,3,4,5,1,2,3,4,5 on the first rows. Sort it ascending through the UI's sort path:
	//the shown order becomes 1,1,2,2,3,3,4,4,5,5. (All assertions QTRY: the unsorted order also
	//starts with "1", so only the full sequence proves the rebuild landed.)
	table->sortColumn(colFacFive, true);

	//facFive is 1..5 repeated over all 100 rows, so ascending puts the twenty 1s first: shown rows
	//0-19 show "1" and row 20 starts the 2s. Rows 1 and 20 discriminate sorted from unsorted (the
	//unsorted view shows "2" at row 1 and "1" at row 20), and the view's rebuild arrives queued.
	QTRY_COMPARE(_view->shownText(1, colFacFive), QString("1"));
	QTRY_COMPARE(_view->shownText(20, colFacFive), QString("2"));

	//Now edit a cell in the SORT column (shown row 0 = raw row 0, value 1 -> 5): the queued re-sort
	//moves that row into the 5-block at the end, and the 2-block starts one row earlier.
	QVERIFY(expanded->setData(expanded->index(0, colFacFive), "5", 0));

	QCOMPARE(_dataSet->data(_dataSet->index(0, colFacFive)).toString(), QString("5"));

	QTRY_COMPARE(_view->shownText(18, colFacFive), QString("1"));
	QTRY_COMPARE(_view->shownText(19, colFacFive), QString("2")); //the boundary moved from row 20 to row 19
	QCOMPARE(_view->shownText(99, colFacFive), QString("5"));

	//The sort state is untouched by the edit
	QCOMPARE(table->rowSortColumnName(), QString("facFive"));

	table->clearRowSort();
}

void TestEditing::testEditWithColumnFilterBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);

	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	const int colFacExperim	= _dataSet->getColumnIndex("facExperim");
	QVERIFY(colFacGender >= 0 && colFacExperim >= 0);

	//Hide every column whose name does not contain "fac": shown column 0 becomes facGender (raw 10)
	table->setColumnFilter("fac");
	QCOMPARE(table->columnCount(), 5);

	//Edit shown cell (2, 0): it must land in RAW facGender
	QVERIFY(expanded->setData(expanded->index(2, 0), "f", 0));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colFacGender)).toString(), QString("f"));
	QCOMPARE(_view->shownText(2, 0), QString("f"));

	//Paste a 2x2 block at shown (1, 0): it lands at raw columns 10-11, rows 1-2
	const std::vector<std::vector<QString>> values = {
		{ "m", "f" },
		{ "control", "experimental" }
	};
	expanded->pasteSpreadsheet(1, 0, values, {});

	QCOMPARE(_dataSet->data(_dataSet->index(1, colFacGender)).toString(),		QString("m"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colFacGender)).toString(),		QString("f"));
	QCOMPARE(_dataSet->data(_dataSet->index(1, colFacExperim)).toString(),		QString("control"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colFacExperim)).toString(),		QString("experimental"));
	QCOMPARE(_view->shownText(1, 0), QString("m"));
	QCOMPARE(_view->shownText(2, 1), QString("experimental"));

	//Show everything again: the edits are visible at their raw positions
	table->setColumnFilter("");
	QCOMPARE(table->columnCount(), 31);
	QCOMPARE(_view->shownText(2, colFacGender), QString("f"));
	QCOMPARE(_view->shownText(1, colFacExperim), QString("control"));
}

void TestEditing::testEditWithRowFilterBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);

	//Hide raw rows 2 and 5 by writing the mask the engine would compute (headless: no re-run needed
	//for arranging this state), then refresh so the view picks it up. The data view defaults to
	//SHOWING filtered-out rows (greyed), so switch that off to actually hide them.
	Filter * shownFilter = _dataSet->shownFilter();
	QVERIFY(shownFilter != nullptr);
	std::vector<bool> mask(_dataSet->rowCount(), true);
	mask[2] = false;
	mask[5] = false;
	QVERIFY(shownFilter->setFilterVector(mask));
	table->setShowInactive(false);
	DataSetPackage::pkg()->refresh();

	//Shown rows are the raw rows minus the hidden ones: shown row 2 is raw row 3
	QCOMPARE(table->rowCount(), 98);

	//Edit shown cell (2, contNormal): it must land in RAW row 3, and raw row 2 (hidden) is untouched
	QVERIFY(expanded->setData(expanded->index(2, colContNormal), "77", 0));
	QCOMPARE(_dataSet->data(_dataSet->index(3, colContNormal)).toString(), QString("77"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colContNormal)).toString(), QString("1.576301642"));
	QCOMPARE(_view->shownText(2, colContNormal), QString("77"));

	//Paste below the viewport: shown rows 10-11 are raw rows 12-13
	const QString raw10Original = _dataSet->data(_dataSet->index(10, colContNormal)).toString();
	const std::vector<std::vector<QString>> values = { { "10", "11" } };
	expanded->pasteSpreadsheet(10, colContNormal, values, {});

	QCOMPARE(_dataSet->data(_dataSet->index(12, colContNormal)).toString(), QString("10"));
	QCOMPARE(_dataSet->data(_dataSet->index(13, colContNormal)).toString(), QString("11"));
	QCOMPARE(_dataSet->data(_dataSet->index(10, colContNormal)).toString(), raw10Original); //shown row 8, untouched by the paste

	//Show everything again (all-true mask): the edits visible at their raw positions
	mask.assign(_dataSet->rowCount(), true);
	QVERIFY(shownFilter->setFilterVector(mask));
	DataSetPackage::pkg()->refresh();
	table->setShowInactive(true); //restore the data view's default for the next tests
	QCOMPARE(_view->shownText(3, colContNormal), QString("77"));
	QCOMPARE(_view->shownText(12, colContNormal), QString("10"));
}

void TestEditing::testExternalClipboardPasteBecomesVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal	= _dataSet->getColumnIndex("contNormal");
	const int colContGamma	= _dataSet->getColumnIndex("contGamma");
	const int colDebString	= _dataSet->getColumnIndex("debString");
	QVERIFY(colContNormal >= 0 && colContGamma >= 0 && colDebString >= 0);

	//Clipboard content that was NOT copied from JASP: the parsing path runs (lines = rows, tabs =
	//columns). Pasting text into scale columns turns those cells into missing values.
	QGuiApplication::clipboard()->setText("a\tb\nc\td");
	_view->paste(QPoint(colContNormal, 0));

	QCOMPARE(_view->shownText(0, colContNormal), tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(1, colContNormal), tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(0, colContGamma),	tq(EmptyValues::displayString()));
	QCOMPARE(_view->shownText(1, colContGamma),	tq(EmptyValues::displayString()));

	//The second clipboard column landed in contGamma: same missing-value treatment in the data
	QCOMPARE(_dataSet->data(_dataSet->index(0, colContGamma)).toString(), tq(EmptyValues::displayString()));

	expanded->undo();
	QCOMPARE(_view->shownText(0, colContNormal), QString("0.99122228"));

	//And into a text column the strings land as text
	QGuiApplication::clipboard()->setText("a\tb\nc\td");
	_view->paste(QPoint(colDebString, 0));

	QCOMPARE(_view->shownText(0, colDebString), QString("a"));
	QCOMPARE(_view->shownText(1, colDebString), QString("c"));
	//The adjacent column (debMiss1, numeric) got the second clipboard column: whatever the model
	//decided, the view shows exactly that
	QCOMPARE(_view->shownText(0, colDebString + 1), _dataSet->data(_dataSet->index(0, colDebString + 1)).toString());
}

void TestEditing::testColumnOperationsBecomeVisible()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	QVERIFY(colContNormal >= 0 && colFacGender >= 0);

	//removeColumns through the command the UI pushes: the column disappears and the next one takes
	//its shown place (the view rebuild arrives queued, hence the QTRY).
	UndoStack::singleton()->pushCommand(new RemoveColumnsCommand(_dataSet, colContNormal, 1));
	QCOMPARE(_dataSet->columnCount(), 30);
	QTRY_COMPARE(_view->shownText(0, colContNormal), _dataSet->data(_dataSet->index(0, _dataSet->getColumnIndex("contGamma"))).toString());

	expanded->undo();
	QCOMPARE(_dataSet->columnCount(), 31);
	QTRY_COMPARE(_view->shownText(0, colContNormal), QString("0.99122228"));

	//resizeData (the Resize dialog): shrink to 50 rows x 10 columns, then undo back to the original
	_view->resizeData(50, 10);
	QCOMPARE(_dataSet->rowCount(), 50);
	QCOMPARE(_dataSet->columnCount(), 10);
	QTRY_COMPARE(_view->shownText(49, 9), _dataSet->data(_dataSet->index(49, 9)).toString());

	expanded->undo();
	QCOMPARE(_dataSet->rowCount(), 100);
	QCOMPARE(_dataSet->columnCount(), 31);

	//columnReverseValues (no selection: just this column) flips the underlying 0<->1 values in
	//contBinom (a mass value change that must become visible). Displays follow only where they are
	//automatic, so the view-side assertion is the invariant: the view shows what the model displays.
	const int colContBinom = _dataSet->getColumnIndex("contBinom");
	QVERIFY(colContBinom >= 0);

	const QVariant valueRole = _dataSet->data(_dataSet->index(0, colContBinom), int(dataPkgRoles::value));
	QVERIFY(valueRole.toString() == "1" || valueRole.toString() == "0"); //sanity: a 0/1 column

	_view->columnReverseValues(colContBinom);

	QCOMPARE(_dataSet->data(_dataSet->index(0, colContBinom), int(dataPkgRoles::value)).toString(), valueRole.toString() == "1" ? QString("0") : QString("1"));
	QTRY_COMPARE(_view->shownText(0, colContBinom), _dataSet->data(_dataSet->index(0, colContBinom)).toString());
	QCOMPARE(_view->shownText(1, colContBinom), _dataSet->data(_dataSet->index(1, colContBinom)).toString());

	expanded->undo();
	QCOMPARE(_dataSet->data(_dataSet->index(0, colContBinom), int(dataPkgRoles::value)).toString(), valueRole.toString());
	QTRY_COMPARE(_view->shownText(0, colContBinom), _dataSet->data(_dataSet->index(0, colContBinom)).toString());
}

void TestEditing::testUndoRedoSequenceStaysConsistent()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal	= _dataSet->getColumnIndex("contNormal");
	const int colFacGender	= _dataSet->getColumnIndex("facGender");
	QVERIFY(colContNormal >= 0 && colFacGender >= 0);

	auto assertConsistent = [&]()
	{
		//The view must show exactly what the model holds, at every step of the sequence
		QCOMPARE(_view->shownText(0, colContNormal),	_dataSet->data(_dataSet->index(0, colContNormal)).toString());
		QCOMPARE(_view->shownText(1, colContNormal),	_dataSet->data(_dataSet->index(1, colContNormal)).toString());
		QCOMPARE(_view->shownText(0, colFacGender),		_dataSet->data(_dataSet->index(0, colFacGender)).toString());
	};

	//edit, paste, edit: three steps forward
	QVERIFY(expanded->setData(expanded->index(0, colContNormal), "111", 0));
	assertConsistent();

	const std::vector<std::vector<QString>> values = { { "222" } };
	expanded->pasteSpreadsheet(1, colContNormal, values, {});
	assertConsistent();

	QVERIFY(expanded->setData(expanded->index(0, colFacGender), "f", 0));
	assertConsistent();

	QCOMPARE(_view->shownText(0, colContNormal), QString("111"));
	QCOMPARE(_view->shownText(1, colContNormal), QString("222"));

	//undo, undo, undo: back to the start, visibly
	expanded->undo();
	assertConsistent();
	QCOMPARE(_view->shownText(0, colFacGender), QString("m"));

	expanded->undo();
	assertConsistent();

	expanded->undo();
	assertConsistent();
	QCOMPARE(_view->shownText(0, colContNormal), QString("0.99122228"));
	QCOMPARE(_view->shownText(1, colContNormal), QString("-1.953344972"));

	//redo, redo, redo: forward again, visibly
	expanded->redo();
	assertConsistent();
	expanded->redo();
	assertConsistent();
	expanded->redo();
	assertConsistent();

	QCOMPARE(_view->shownText(0, colContNormal), QString("111"));
	QCOMPARE(_view->shownText(1, colContNormal), QString("222"));
	QCOMPARE(_view->shownText(0, colFacGender), QString("f"));
}

void TestEditing::testFilterProvideInfoAnswersSignalsBlocked()
{
	//Regression: Filter::provideInfo used to throw for varInfoType::SignalsBlocked, and
	//SourceItem::_resetModel asks exactly that on every model reset - so switching to the data
	//mode with a filter window's variable list connected aborted the app (the exception escapes
	//endResetModel uncaught). Every provider must ANSWER it; the filter never blocks signals,
	//so the answer is false, exactly what DataSetProvider says.
	_loadDebugCsv();

	Filter * filter = _dataSet->defaultFilter();
	QVERIFY(filter != nullptr);

	const QVariant blocked = filter->provideInfo(varInfoType::SignalsBlocked);
	QVERIFY2(blocked.isValid() && !blocked.toBool(), "Filter::provideInfo must answer SignalsBlocked with false, not throw");
}

void TestEditing::testRightClickCellSelectsAndShowsMenu()
{
	//Regression: a right-click on a data cell never showed the data menu (the handler tested
	//mouse.buttons, which is already Qt.NoButton inside onClicked), only the headers and the
	//in-cell editor had menus. The menu must open on the clicked cell, and like Excel the
	//right-click must move the selection to an unselected cell so the menu's cut/copy/fill act
	//on the clicked cell instead of a stale selection.
	_loadDebugCsv();

	RibbonModel * ribbon = _mainWindow->findChild<RibbonModel*>();
	QVERIFY(ribbon != nullptr);
	ribbon->setDataMode(true);

	int			row	= -1,
				col	= -1;
	QPointF		center;
	QVERIFY2(findStableCell(_view, _dataSet->rowCount() - 1, _dataSet->columnCount() - 1, row, col, center),
			 "The data view layout never settled on a clickable cell");
	QVERIFY2(!_view->isSelected(row, col), "The freshly loaded dataset should have no selection");

	//Right-click the cell: like Excel, the right-click selects the clicked cell and opens the data
	//menu for it. A fresh dataset has no selection, so "exactly one cell selected afterwards"
	//means the right-click created it. (The exact row/col is not asserted here: in the full suite
	//the pooled delegate items still settle their layout around the click, and pinning exact
	//coordinates makes the test fight that churn instead of the regression.)
	QTest::mouseClick(_view->window(), Qt::RightButton, Qt::NoModifier, center.toPoint());

	QVERIFY2(_view->selectionMin() == _view->selectionMax(),	"The right-click must select exactly the clicked cell");
	QVERIFY2(dataMenuShown(_view->window()),					"Right-clicking a cell must open the data menu");
}

void TestEditing::testRightClickCellInAnalysisModeShowsMenuWithoutSwitchingMode()
{
	_loadDebugCsv();

	RibbonModel * ribbon = _mainWindow->findChild<RibbonModel*>();
	QVERIFY(ribbon != nullptr);
	ribbon->setDataMode(false);
	QVERIFY2(!DataSetPackage::pkg()->dataMode(), "Could not switch to analysis mode");

	//testRightClickCellSelectsAndShowsMenu runs right before this one and leaves its context menu
	//open - and an open menu swallows the click below. Close it and wait for it to be gone.
	QTest::keyClick(_view->window(), Qt::Key_Escape);
	QTRY_VERIFY(!dataMenuShown(_view->window()));

	int			row	= -1,
				col	= -1;
	QPointF		center;
	QVERIFY2(findStableCell(_view, _dataSet->rowCount() - 1, _dataSet->columnCount() - 1, row, col, center),
			 "The data view layout never settled on a clickable cell");

	QTest::mouseClick(_view->window(), Qt::RightButton, Qt::NoModifier, center.toPoint());

	QVERIFY2(dataMenuShown(_view->window()),		"Right-clicking a cell in analysis mode must open the data menu");
	QVERIFY2(!DataSetPackage::pkg()->dataMode(),	"The right-click itself must not switch to the data mode");

	//The missing-value display is user-configurable, so do not hardcode it: take it from a cell
	//debug.csv ships with missing (debMiss1 has exactly one) and compare the cleared cell to that.
	const int colDebMiss1 = _dataSet->getColumnIndex("debMiss1");
	QVERIFY(colDebMiss1 >= 0);

	QString missingDisplay;
	for(int r = 0; r < _dataSet->rowCount() && missingDisplay.isEmpty(); r++)
		if(_dataSet->data(_dataSet->index(r, colDebMiss1), int(dataPkgRoles::value)).toString().isEmpty())
			missingDisplay = _view->shownText(r, colDebMiss1);

	QVERIFY2(!missingDisplay.isEmpty(), "debMiss1 should have a missing cell to calibrate the display from");

	//The action runs on the clicked cell, passed explicitly - exactly what the menu's
	//"Clear cells" entry hands over. (It must be explicit: the mode switch the action requests
	//refreshes the model, which wipes any selection, so a selection-driven clear could never act
	//on the right-clicked cell.)
	_view->cellsClear(QPoint(col, row));

	QVERIFY2(DataSetPackage::pkg()->dataMode(),							"An action that writes data must request the data mode");
	QVERIFY2(_view->shownText(row, col) == missingDisplay,				"The cleared cell must show the missing-value display");
}

void TestEditing::testColumnResizeDragFollowsEveryMoveAndPersists()
{
	_loadDebugCsv();

	QQuickItem * header = _view->getColumnHeader(1);
	QVERIFY(header != nullptr);
	QTRY_VERIFY(header->isVisible());

	const double widthBefore = header->width();
	QVERIFY2(widthBefore > 32, "Column 1 should have an auto-fit width to drag from");

	//The resize handle is the 6px rectangle on the header's right edge: press its middle. The press
	//must land on the handle, not on the header's own (underlying) click area.
	const QPointF handlePos = header->mapToScene(QPointF(header->width() - 3, header->height() / 2.0));

	sendWindowMouseEvent(_view->window(), QEvent::MouseButtonPress, handlePos, Qt::LeftButton, Qt::LeftButton);

	//THE regression: the mid-drag rebuild used to cancel the handle's mouse grab, so only the very
	//first move took effect and dragging "resized a tiny bit". Every step must now grow the width.
	for(int step = 1; step <= 4; step++)
	{
		sendWindowMouseEvent(_view->window(), QEvent::MouseMove, handlePos + QPointF(24 * step, 0), Qt::LeftButton, Qt::NoButton);
		//the handle follows the header's right edge, so mapToGlobal rounds sub-pixel start positions,
		//and the dragged width itself snaps to whole pixels: allow 2px slack
		QVERIFY2(header->width() > widthBefore + 24 * step - 2,
				 qPrintable(QString("Move step %1: width %2 must follow the drag (from %3)").arg(step).arg(header->width()).arg(widthBefore)));
	}

	sendWindowMouseEvent(_view->window(), QEvent::MouseButtonRelease, handlePos + QPointF(96, 0), Qt::NoButton, Qt::LeftButton);

	//The release persists the dragged width on the raw Column behind the shown column.
	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);
	Column * column = expanded->columnShownAt(1);
	QVERIFY(column != nullptr);

	//The release-triggered recalculation rebuilt the items; the shown width must match what was
	//persisted exactly: a fractional shown width would change when the file is loaded again.
	QTRY_VERIFY(_view->getColumnHeader(1) != nullptr);
	QCOMPARE(_view->getColumnHeader(1)->width(), double(column->displayWidth()));
	QCOMPARE_GT(column->displayWidth(), int(widthBefore + 90));

	//And an auto-fit (the handle's doubleclick path) drops the override again, also visibly.
	QMetaObject::invokeMethod(_view, "autoFitColumn", Q_ARG(int, 1));

	QTRY_COMPARE(column->displayWidth(), -1);
	QTRY_VERIFY(_view->getColumnHeader(1) != nullptr && _view->getColumnHeader(1)->width() < widthBefore + 90);
}



//The data view's Find bar (DataTableView.qml): the strip under the grid with objectName
//"dataFindBar". Null when the QML does not have one.
static QQuickItem * findDataFindBar(QQuickWindow * window)
{
	QQuickItem * found = nullptr;

	std::function<void(QQuickItem *)> walk = [&](QQuickItem * item)
	{
		if(!found && item->objectName() == "dataFindBar")
			found = item;

		for(QQuickItem * child : item->childItems())
			walk(child);
	};

	if(window)
		walk(window->contentItem());

	return found;
}

void TestEditing::testCtrlFOpensDataFindBar()
{
	_loadDebugCsv();

	//The results page has a Ctrl+F too ("Search in results"). Two enabled shortcuts on one key cancel
	//each other out, so a single shortcut in MainPage.qml decides: the results search only when there
	//are results to search and the focus is outside the data panel, the data find bar otherwise. No
	//analyses exist here, so Ctrl+F must open the data find bar wherever the focus is.
	QQuickWindow	* window	= _view->window();
	QQuickItem		* findBar	= findDataFindBar(window);
	RibbonModel		* ribbon	= _mainWindow->findChild<RibbonModel*>();
	QVERIFY(window && findBar && ribbon);

	auto restore = qScopeGuard([&]() { findBar->setVisible(false); ribbon->setDataMode(true); });

	auto pressCtrlF = [&](Qt::KeyboardModifier modifier) -> bool
	{
		//A window's shortcuts only run while it has the focus. Clicking the main window gives it the
		//focus on a real desktop, a synthesized click does not, so make sure of it here.
		findBar->setVisible(false);
		window->requestActivate();
		if(!QTest::qWaitFor([&]() { return QGuiApplication::focusWindow() == window; }, 1000))
			return false;

		QTest::keyClick(window, Qt::Key_F, modifier);
		return QTest::qWaitFor([&]() { return findBar->isVisible(); }, 1000);
	};

	//The Ctrl+F shortcut lives in MainPage.qml with the default Qt.WindowShortcut context: it only
	//fires while the window is *active*. Under xvfb no window manager activates anything, so the
	//window must be activated explicitly (on a real desktop the user's window always is).
	window->requestActivate();
	QVERIFY2(QTest::qWaitFor([&]() { return window->isActive(); }, 1000), "The window did not become active");

	auto clickACell = [&]() -> bool
	{
		int		row = -1, col = -1;
		QPointF	center;

		if(!findStableCell(_view, _dataSet->rowCount() - 1, _dataSet->columnCount() - 1, row, col, center))
			return false;

		sendWindowMouseEvent(window, QEvent::MouseButtonPress,		center, Qt::LeftButton, Qt::LeftButton);
		sendWindowMouseEvent(window, QEvent::MouseButtonRelease,	center, Qt::NoButton,	Qt::LeftButton);
		return true;
	};

	//1) After clicking a cell, in the data (editing) mode and in the analysis mode
	for(bool dataMode : { true, false })
	{
		ribbon->setDataMode(dataMode);
		QVERIFY(clickACell());
		QVERIFY2(pressCtrlF(Qt::ControlModifier), qPrintable(QString("Ctrl+F after clicking a cell did not open the find bar (data mode %1)").arg(dataMode)));
	}

	//2) With the focus outside the data view: right after loading data or clicking the ribbon
	QQuickItem * dataTableView = nullptr, * outside = nullptr;

	std::function<void(QQuickItem *)> findDataTableView = [&](QQuickItem * item)
	{
		if(item->objectName() == "dataSetTableView")
			dataTableView = item;

		for(QQuickItem * child : item->childItems())
			if(!dataTableView)
				findDataTableView(child);
	};

	std::function<void(QQuickItem *)> findOutside = [&](QQuickItem * item)
	{
		if(item == dataTableView)
			return;

		if(!outside && item->isVisible() && !(item->flags() & QQuickItem::ItemIsFocusScope) && item->activeFocusOnTab())
			outside = item;

		for(QQuickItem * child : item->childItems())
			findOutside(child);
	};

	findDataTableView(window->contentItem());
	QVERIFY(dataTableView);
	findOutside(window->contentItem());
	QVERIFY2(outside, "No focusable item outside the data view found");

	findBar->setVisible(false);	//the Find window from the presses above may still have the focus
	window->requestActivate();
	QTRY_VERIFY(QGuiApplication::focusWindow() == window);
	outside->forceActiveFocus();
	QTRY_VERIFY(window->activeFocusItem() == outside);
	QVERIFY2(pressCtrlF(Qt::ControlModifier), "Ctrl+F with the focus outside the data view (and no results) did not open the find bar");

	//3) With analyses (results to search) in the analysis mode: clicking a cell must still make Ctrl+F
	//   the data's Find, the click says where the user is working. Before, a click in the analysis mode
	//   did not move the focus into the grid, so Ctrl+F went to the results search.
	{
		_mainWindow->setAnalysesAvailable(true);
		auto noAnalyses = qScopeGuard([&]() { _mainWindow->setAnalysesAvailable(false); });

		ribbon->setDataMode(false);

		//Start with the focus outside the data view (closing the Find window would put it in the
		//grid, so do that first), then click a cell and press Ctrl+F right away
		findBar->setVisible(false);
		window->requestActivate();
		QTRY_VERIFY(QGuiApplication::focusWindow() == window);
		outside->forceActiveFocus();
		QTRY_VERIFY(window->activeFocusItem() == outside);

		QVERIFY(clickACell());
		QTest::keyClick(window, Qt::Key_F, Qt::ControlModifier);
		QVERIFY2(QTest::qWaitFor([&]() { return findBar->isVisible(); }, 1000), "Ctrl+F after clicking a cell in the analysis mode, with analyses present, did not open the Find window");
	}

#ifdef Q_OS_MACOS
	//4) On macOS "Ctrl" is Cmd; the physical Control key (Qt::MetaModifier there) opens it as well
	QVERIFY(clickACell());
	QVERIFY2(pressCtrlF(Qt::MetaModifier), "The physical Control+F on macOS did not open the find bar");
#endif
}


//The live cell delegates that currently show the find-match color (DataTableViewItem.qml)
static int visibleFindMatchHighlights(QQuickWindow * window)
{
	int count = 0;

	std::function<void(QQuickItem *)> walk = [&](QQuickItem * item)
	{
		if(item->objectName() == "findMatchHighlight" && item->isVisible())
			count++;

		for(QQuickItem * child : item->childItems())
			walk(child);
	};

	if(window)
		walk(window->contentItem());

	return count;
}

void TestEditing::testFindMatchIsColoredOutsideEditMode()
{
	_loadDebugCsv();

	//The selection is only drawn in the data (edit) mode, so outside it a find used to move the
	//current cell without anything visible. The found cell gets its own color in every mode.
	QQuickWindow		* window	= _view->window();
	QQuickItem			* findBar	= findDataFindBar(window);
	RibbonModel			* ribbon	= _mainWindow->findChild<RibbonModel*>();
	DataSetTableModel	* table		= qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(window && findBar && ribbon && table);

	auto restore = qScopeGuard([&]() { _view->clearFindMatch(); table->clearRowSort(); ribbon->setDataMode(true); });

	ribbon->setDataMode(false);	//viewing analyses: no selection drawn
	QTest::qWait(100);

	QCOMPARE(_view->findMatchRow(), -1);
	QCOMPARE(visibleFindMatchHighlights(window), 0);

	//facFive holds 1..5, so a "3" is found; the match becomes the current cell and gets the color
	QVERIFY(_view->findNext("3", false));

	QCOMPARE(_view->findMatchRow(), _view->currentRow());
	QCOMPARE(_view->findMatchCol(), _view->currentCol());
	QVERIFY(_view->findMatchRow() >= 0);
	QTRY_COMPARE(visibleFindMatchHighlights(window), 1);	//exactly the found cell, scrolled into view

	//The next match moves the color along
	const int firstRow = _view->findMatchRow(), firstCol = _view->findMatchCol();
	QVERIFY(_view->findNext("3", false));
	QVERIFY(_view->findMatchRow() != firstRow || _view->findMatchCol() != firstCol);
	QTRY_COMPARE(visibleFindMatchHighlights(window), 1);

	//Closing the find bar drops the color
	findBar->setVisible(true);
	QVERIFY(QMetaObject::invokeMethod(findBar, "closeFind"));
	QCOMPARE(_view->findMatchRow(), -1);
	QTRY_COMPARE(visibleFindMatchHighlights(window), 0);

	//A re-sort moves rows, so a match's index would point at another cell: it is dropped as well
	QVERIFY(_view->findNext("3", false));
	QTRY_COMPARE(visibleFindMatchHighlights(window), 1);
	table->sortColumn(_dataSet->getColumnIndex("facFive"), false);
	QTRY_COMPARE(_view->findMatchRow(), -1);
	QTRY_COMPARE(visibleFindMatchHighlights(window), 0);
}


void TestEditing::testFindBarSitsUnderTheGrid()
{
	_loadDebugCsv();

	//Find is a bar directly under the grid, hidden by default. Opening it makes the grid shorter by
	//exactly its height (the bar takes the grid's bottom), the Replace row makes both adjust again,
	//and its close button or Escape hides it: the grid gets its full height back and the find-match
	//color goes.
	QQuickWindow	* window	= _view->window();
	QQuickItem		* findBar	= findDataFindBar(window);
	QVERIFY(window && findBar);
	QCOMPARE(findBar->window(), window);	//part of the main window, no window of its own

	auto restore = qScopeGuard([&]() { findBar->setProperty("showReplace", false); findBar->setVisible(false); });

	QQuickItem * grid = _view;	//the JASPDataView around the DataSetView is what is anchored to the bar
	while(grid && !QString(grid->metaObject()->className()).startsWith("JASPDataView"))
		grid = grid->parentItem();
	QVERIFY2(grid, "No JASPDataView around the data view");

	auto top		= [](QQuickItem * item) { return item->mapToScene(QPointF(0, 0)).y(); };
	auto bottom		= [](QQuickItem * item) { return item->mapToScene(QPointF(0, item->height())).y(); };
	auto barFits	= [&]() { return qAbs(bottom(grid) - top(findBar)) < 0.5 && qAbs(findBar->width() - grid->width()) < 0.5; };

	QVERIFY(!findBar->isVisible());	//hidden by default
	const double gridBottomAlone = bottom(grid);

	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());
	QTRY_VERIFY(barFits());
	QVERIFY(qAbs(bottom(findBar) - gridBottomAlone) < 0.5);	//it took exactly the grid's bottom

	const double findOnlyHeight = findBar->height();
	QVERIFY(findOnlyHeight > 0);

	//The replace controls sit to the RIGHT of the find controls on the same line: showing them
	//makes no extra line, so the bar keeps exactly its height (and the grid keeps its bottom).
	QQuickItem * replaceInput = nullptr;
	std::function<void(QQuickItem *)> findReplaceInput = [&](QQuickItem * item)
	{
		if(!replaceInput && item->property("placeholderText").toString() == "Replace with")
			replaceInput = item;

		for(QQuickItem * child : item->childItems())
			findReplaceInput(child);
	};
	findReplaceInput(findBar);
	QVERIFY(replaceInput);

	QVERIFY(findBar->setProperty("showReplace", true));
	QTRY_VERIFY(replaceInput->isVisible());
	QTRY_VERIFY(barFits());
	QCOMPARE(findBar->height(), findOnlyHeight);	//no extra line: the bar did not grow
	QVERIFY(findBar->setProperty("showReplace", false));
	QTRY_VERIFY(!replaceInput->isVisible());
	QCOMPARE(findBar->height(), findOnlyHeight);

	//The close button hides it and drops the find-match color
	QVERIFY(_view->findNext("3", false));
	QVERIFY(_view->findMatchRow() >= 0);

	QQuickItem * closeButton	= findBar->findChild<QQuickItem*>("dataFindClose"),
			   * replaceToggle	= findBar->findChild<QQuickItem*>("dataFindReplaceToggle");
	QVERIFY2(closeButton && replaceToggle, "The Find bar has no close or replace button");

	//The close button is the variables window's collapse chevron, flipped over because the bar
	//hangs under the grid, pinned to the right of the replace toggle and as tall as it
	QVERIFY(closeButton->property("iconSource").toString().endsWith("collapse.png"));
	QCOMPARE(closeButton->rotation(), 180.0);
	QVERIFY(replaceToggle->property("iconSource").toString().endsWith("replace.png"));
	QCOMPARE(closeButton->parentItem(), replaceToggle->parentItem());
	QVERIFY(closeButton->x() > replaceToggle->x());
	QCOMPARE(closeButton->height(), replaceToggle->height());
	QVERIFY(closeButton->height() >= 20);
	QVERIFY(QMetaObject::invokeMethod(closeButton, "clicked"));
	QTRY_VERIFY(!findBar->isVisible());
	QCOMPARE(_view->findMatchRow(), -1);
	QTRY_VERIFY(qAbs(bottom(grid) - gridBottomAlone) < 0.5);	//full height back

	//Escape (the focus is in the Find field after opening) hides it too
	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());
	window->requestActivate();
	QTRY_VERIFY(QGuiApplication::focusWindow() == window);
	QTest::keyClick(window, Qt::Key_Escape);
	QTRY_VERIFY(!findBar->isVisible());
}


void TestEditing::testFindReopensWithoutSelectingTheText()
{
	_loadDebugCsv();

	//Opening Find again (a second Ctrl+F) keeps the previous search text, but does not select it:
	//the cursor waits at its end.
	QQuickItem * findBar = findDataFindBar(_view->window());
	QVERIFY(findBar);

	QQuickItem * findInput = nullptr;
	auto restore = qScopeGuard([&]() { if(findInput) findInput->setProperty("text", ""); findBar->setVisible(false); });
	std::function<void(QQuickItem *)> walk = [&](QQuickItem * item)
	{
		if(!findInput && item->property("placeholderText").toString() == "Find")
			findInput = item;

		for(QQuickItem * child : item->childItems())
			walk(child);
	};
	walk(findBar);
	QVERIFY2(findInput, "The Find bar has no Find text field");

	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());
	QVERIFY(findInput->setProperty("text", "contNormal"));

	for(int open = 0; open < 2; open++)	//reopening while open and after closing
	{
		if(open == 1)
		{
			findBar->setVisible(false);
			QTRY_VERIFY(!findBar->isVisible());
		}

		QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
		QTRY_VERIFY(findBar->isVisible());

		QCOMPARE(findInput->property("text").toString(),		QString("contNormal"));
		QCOMPARE(findInput->property("selectedText").toString(),	QString());
		QCOMPARE(findInput->property("cursorPosition").toInt(),		QString("contNormal").length());
	}
}


void TestEditing::testFindClosesAnOpenEditorAndKeepsTheKeyboardAlive()
{
	_loadDebugCsv();

	//Open the editor on a cell (the F2 path), then find. The editor's text was committed when
	//the focus moved away, but the editor itself used to stay open on the old cell - and the
	//grid then swallowed every key while _editing was true, until a cell was clicked.
	_view->setCurrentCell(1, 1);
	_view->startEditingCurrent();
	QVERIFY(_view->editing());

	QQuickItem * findBar = findDataFindBar(_view->window());
	QVERIFY(findBar);
	auto closeFindBar = qScopeGuard([&]() { findBar->setVisible(false); });

	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());

	//The find (what Enter in the find field does): navigation commits & closes the editor
	QVERIFY(_view->findNext("1"));
	QVERIFY2(!_view->editing(), "a find must close an open cell editor (navigation commits)");

	//The keyboard is alive again: with the grid focused (a click on the grid background does
	//this), Down must reach the navigation instead of being swallowed by the zombie edit
	_view->forceActiveFocus();
	const int rowBefore = _view->currentRow();
	QTest::keyClick(_view->window(), Qt::Key_Down);
	QCOMPARE(_view->currentRow(), rowBefore + 1);
}

void TestEditing::testReplaceSwitchesToDataMode()
{
	_loadDebugCsv();

	//Replacing writes cells, which are only editable in the data (editing) mode: opening the Replace
	//row from the analysis mode switches to the data mode.
	QQuickWindow	* window	= _view->window();
	QQuickItem		* findBar	= findDataFindBar(window);
	RibbonModel		* ribbon	= _mainWindow->findChild<RibbonModel*>();
	QVERIFY(window && findBar && ribbon);

	QQuickItem * replaceToggle = findBar->findChild<QQuickItem*>("dataFindReplaceToggle");
	QVERIFY(replaceToggle);

	auto restore = qScopeGuard([&]() { findBar->setProperty("showReplace", false); findBar->setVisible(false); ribbon->setDataMode(true); });

	ribbon->setDataMode(false);
	QTRY_VERIFY(!DataSetPackage::pkg()->dataMode());
	QVERIFY(!(_view->model()->flags(_view->model()->index(0, 0)) & Qt::ItemIsEditable));

	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());
	QVERIFY(!DataSetPackage::pkg()->dataMode());	//finding alone does not switch

	QVERIFY(QMetaObject::invokeMethod(replaceToggle, "clicked"));
	QTRY_VERIFY(findBar->property("showReplace").toBool());
	QTRY_VERIFY(DataSetPackage::pkg()->dataMode());
	QTRY_VERIFY(_view->model()->flags(_view->model()->index(0, 0)) & Qt::ItemIsEditable);

	//Hiding the Replace row again leaves the mode alone
	QVERIFY(QMetaObject::invokeMethod(replaceToggle, "clicked"));
	QTRY_VERIFY(!findBar->property("showReplace").toBool());
	QVERIFY(DataSetPackage::pkg()->dataMode());
}

void TestEditing::testResizeWithColumnFilterKeepsHiddenColumns()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);
	const QString contNormalRow0 = _dataSet->data(_dataSet->index(0, colContNormal)).toString();

	//Hide all but the "fac" columns (the column filter): 5 of the 31 columns shown. The Resize
	//dialog pre-fills the RAW counts and its resize acts on the raw table, so "Resize" with the
	//defaults asks for exactly the current raw shape: nothing may be removed, the 26 hidden
	//columns survive. (The dialog showed the SHOWN counts before, so the defaults shrank the
	//table to the filtered view and deleted every hidden column.)
	table->setColumnFilter("fac");
	QCOMPARE(table->columnCount(), 5);

	_view->resizeData(_dataSet->rowCount(), _dataSet->columnCount());
	QCOMPARE(_dataSet->rowCount(), 100);
	QCOMPARE(_dataSet->columnCount(), 31);
	QCOMPARE(_dataSet->data(_dataSet->index(0, colContNormal)).toString(), contNormalRow0);

	//An explicitly requested smaller size still shrinks the raw table (the dialog confirms that
	//with the user), and undo brings everything back
	table->setColumnFilter("");
	_view->resizeData(50, 10);
	QCOMPARE(_dataSet->rowCount(), 50);
	QCOMPARE(_dataSet->columnCount(), 10);

	expanded->undo();
	QCOMPARE(_dataSet->rowCount(), 100);
	QCOMPARE(_dataSet->columnCount(), 31);
}

void TestEditing::testRedoAfterStructuralChangeIsDropped()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);

	//Edit a cell and undo it: the edit is now redoable
	QVERIFY(expanded->setData(expanded->index(0, colContNormal), "111", 0));
	expanded->undo();
	QCOMPARE(_dataSet->data(_dataSet->index(0, colContNormal)).toString(), QString("0.99122228"));
	QVERIFY(UndoStack::singleton()->canRedo());

	//A structural change lands on the stack (delete a column the way the UI does): everything
	//redoable must be dropped, because a redo would replay the old edit into shifted indices
	//(after the deletion, colContNormal is the position of the NEXT column). Undo stays intact.
	_view->columnsDelete(colContNormal);
	QCOMPARE(_dataSet->columnCount(), 30);
	QVERIFY2(!UndoStack::singleton()->canRedo(), "a structural change must drop the redo stack");

	//Redoing is a no-op: the dropped edit must not write into the cell that shifted into place
	expanded->redo();
	QCOMPARE(_dataSet->columnCount(), 30);
	QVERIFY2(_dataSet->data(_dataSet->index(0, colContNormal)).toString() != QString("111"),
			 "the dropped redo must not write into the shifted cell");

	//Undo still works: the deletion is undone and the cell keeps its original value (the dropped
	//redo never fired)
	expanded->undo();
	QCOMPARE(_dataSet->columnCount(), 31);
	QCOMPARE(_dataSet->data(_dataSet->index(0, colContNormal)).toString(), QString("0.99122228"));
}

void TestEditing::testFillDownSkipsComputedColumns()
{
	_loadDebugCsv();

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	//A computed column with values, the way the tests make one (no engine needed): the engine
	//would normally write them after a compute run.
	Column * computed = _dataSet->createComputedColumn("computedGuard", columnType::scale, computedColumnType::rCode);
	QVERIFY(computed != nullptr);
	QVERIFY(computed->isComputed());
	QVERIFY(computed->overwriteDataAndType({"11", "22", "33"}, columnType::scale, true));

	const int colComputed = _dataSet->getColumnIndex("computedGuard");
	QVERIFY(colComputed >= 0);
	QCOMPARE(_dataSet->data(_dataSet->index(0, colComputed)).toString(), QString("11"));
	QCOMPARE(_dataSet->data(_dataSet->index(1, colComputed)).toString(), QString("22"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colComputed)).toString(), QString("33"));

	//The paste goes into SHOWN coordinates, so the shown model must know the new column first
	//(createComputedColumn refreshes, the model rebuild arrives through the event loop)
	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);
	QTRY_COMPARE(table->columnCount(), _dataSet->columnCount());

	//Fill down the first value over the first three cells (exactly what the fill action funnels
	//through pasteSpreadsheet with, values column-major): the computed column is not user-editable,
	//so the fill must skip it silently instead of overwriting the computed values.
	const std::vector<std::vector<QString>> values = { { "11", "11", "11" } };
	expanded->pasteSpreadsheet(0, colComputed, values, {});

	QCOMPARE(_dataSet->data(_dataSet->index(0, colComputed)).toString(), QString("11"));
	QCOMPARE(_dataSet->data(_dataSet->index(1, colComputed)).toString(), QString("22"));
	QCOMPARE(_dataSet->data(_dataSet->index(2, colComputed)).toString(), QString("33"));
}

bool TestEditing::_editorHighlightVisible()
{
	//The editor can be destroyed at any moment by a model reset (the data sync settling after
	//_loadDebugCsv). A destroyed editor simply counts as "not showing a highlight" — but if the
	//reset killed the freshly opened editor before the typed key registered, reopen it and type
	//again so the QTRY can still observe the highlight lighting up.
	if (!_view->editing())
	{
		_view->setCurrentCell(1, 1);
		_view->startEditingCurrent();
		if (!_view->editing())
			return false;
		QTest::keyClick(_view->window(), Qt::Key_9);
	}

	QQuickItem * highlighter = _view->findChild<QQuickItem*>("editHighlighter");
	return highlighter && highlighter->isVisible();
}

void TestEditing::testEditModeShowsEditorHighlight()
{
	_loadDebugCsv();

	//Open the editor on a cell (the F2 path). The editor's highlight rectangle must light up once
	//the user actually typed something: isEditing deliberately waits for a key, because the text
	//is also (re)set when the editor is created without any typing. The highlight used to bind to
	//editItem.isEditing - a property that does not exist on the TextInput - so it never showed and
	//the in-editor context menu with it.
	_view->setCurrentCell(1, 1);
	_view->startEditingCurrent();
	QVERIFY(_view->editing());

	//NB: a late model reset (the data sync settling after _loadDebugCsv) destroys the editor
	//while this test runs, so never cache the item across QTRY iterations: re-fetch it. A cached
	//QPointer would dangle through the destruction of the editor's QML context and crash.
	QQuickItem * highlighter = _view->findChild<QQuickItem*>("editHighlighter");
	QVERIFY2(highlighter, "the cell editor's highlighter must exist while editing");
	QCOMPARE(highlighter->isVisible(), false); //nothing typed yet

	//Typing (a real key into the focused editor) lights the highlight up
	QTest::keyClick(_view->window(), Qt::Key_9);
	QTRY_VERIFY(_editorHighlightVisible());

	//Committing closes the editor, which takes the highlight with it (the editor items are
	//destroyed with it; deleteLater needs an event loop turn, hence the QTRY)
	QTest::keyClick(_view->window(), Qt::Key_Return);
	QVERIFY(!_view->editing());
	QTRY_VERIFY(!_view->findChild<QQuickItem*>("editHighlighter"));
}

//The perf annex: editing + find on a large loaded dataset, measured end to end. Not a regression
//suite - the only hard assertion is a very loose total-runtime bound (a slow box must not fail
//here); the value is in the "[timing] <phase> <ms>" qWarning lines, which a before/after run
//compares phase by phase. The dataset is generated with a seeded RNG, so every run of this test
//loads a byte-identical file and the phases are comparable.
void TestEditing::testEditingPerfSynthetic100k()
{
	constexpr int rows		= 100000;
	constexpr int nEdits	= 100;

	QElapsedTimer totalTimer;
	totalTimer.start();

	//10 columns x 100k rows following the testLargeLoadViewSignalCounts mix: numbers, currency
	//amounts, dates, datetimes and labels, so every load-path parser is represented.
	QTemporaryDir tempDir;
	QVERIFY(tempDir.isValid());

	const QString csvPath = tempDir.filePath("editingperf100k.csv");
	{
		std::ofstream out(csvPath.toStdString(), std::ios::binary);
		QVERIFY(out.is_open());

		std::mt19937						rng(6469);
		std::uniform_real_distribution<double> uniform(-1e6, 1e6);

		out << "num1,num2,num3,amount,amount2,when,stamp,when2,stamp2,label\n";
		std::string line;
		for(int row = 0; row < rows; row++)
		{
			const std::string day		= (1 + row % 28) < 10 ? "0" : "";	//zero-padded: the date parser requires it
			const std::string dayNum	= std::to_string(1 + row % 28);

			line.clear();
			for(int col = 0; col < 3; col++)
				line += std::to_string(uniform(rng)) + ",";
			line += "\xE2\x82\xAC" + std::to_string(uniform(rng)) + ",\xC2\xA3" + std::to_string(uniform(rng)) + ",";
			line += "2024-01-" + day + dayNum + (row % 2 ? "T10:30:00" : "") + ",";
			line += "2024-02-" + day + dayNum + "T0" + std::to_string(row % 10) + ":00:00,";
			line += "2024-03-" + day + dayNum + (row % 3 ? "T11:15:00" : "") + ",";
			line += "label" + std::to_string(row % 7) + "\n";
			out.write(line.data(), std::streamsize(line.size()));
		}
	}

	//a) dataset load + ready for display (import, newDataLoaded, viewport built, populate settled)
	QElapsedTimer timer;
	timer.start();
	_loadCsv(csvPath);
	const qint64 loadMs = timer.elapsed();
	qWarning() << "[timing]" << "load" << loadMs;

	QCOMPARE(_dataSet->rowCount(), rows);
	QCOMPARE(_dataSet->columnCount(), 10);

	ExpandDataProxyModel * expanded = expandedModelOf(_view);
	QVERIFY(expanded != nullptr);

	//b) activate the editing mode: a real off -> on transition (initTestCase already put us in
	//data mode, so toggle off first and let its rebuild drain before timing the switch back).
	//The measured phase is the switch plus the settle wait: "mode is active and rebuilt for use".
	RibbonModel * ribbon = _mainWindow->findChild<RibbonModel*>();
	QVERIFY(ribbon != nullptr);
	ribbon->setDataMode(false);
	QTest::qWait(200);
	timer.restart();
	ribbon->setDataMode(true);
	QTest::qWait(200);
	const qint64 editModeMs = timer.elapsed();
	qWarning() << "[timing]" << "edit_mode" << editModeMs;

	//c) 100 cell edits spread over all 10 columns (10 per column, rows spread over the first
	//120): the exact commit path the in-cell editor uses (setData -> SetDataCommand on the undo
	//stack). Column-appropriate values: numbers into the scale/currency columns, ISO dates into
	//the date columns, a datetime into the datetime columns, fresh labels into the label column.
	const int	probeRow = 1, probeCol = 0;
	const QString probeOrig = _dataSet->data(_dataSet->index(probeRow, probeCol)).toString();	//what the undo below must restore

	QElapsedTimer editsTimer;
	editsTimer.start();

	for(int i = 0; i < nEdits; i++)
	{
		const int col = i % 10;
		const int row = 1 + (i / 10) * 13;

		QString value;
		if(col <= 4)			value = QString::number(1000 + i);			//num1..num3, amount, amount2
		else if(col == 5 || col == 7)	value = "2024-05-12";				//when, when2
		else if(col == 6 || col == 8)	value = "2024-05-13 14:15:16";		//stamp, stamp2
		else					value = "edit" + QString::number(i);		//label

		QVERIFY2(expanded->setData(expanded->index(row, col), value, 0),
				 qPrintable(QString("edit %1 at (%2,%3) was rejected").arg(value).arg(row).arg(col)));
	}
	const qint64 editsMs = editsTimer.elapsed();
	qWarning() << "[timing]" << "edits_total" << editsMs;
	qWarning() << "[timing]" << "edits_avg" << double(editsMs) / double(nEdits);

	//the edits really landed
	QCOMPARE(_dataSet->data(_dataSet->index(probeRow, probeCol)).toString(), QString("1000"));
	QCOMPARE(_dataSet->data(_dataSet->index(1, 9)).toString(), QString("edit9"));

	//d) add a column (the data view's "+" path) and rename it (the column editor's path)
	timer.restart();
	expanded->insertColumn(_dataSet->columnCount(), false, false);
	const int addedCol = _dataSet->columnCount() - 1;
	QCOMPARE(addedCol, 10);
	Column * added = _dataSet->column(addedCol);
	QVERIFY(added != nullptr);
	_dataSet->undoStack()->push(new SetColumnPropertyCommand(added, "perfAdded", SetColumnPropertyCommand::ColumnProperty::Name));
	QCOMPARE(_dataSet->column(addedCol)->nameQ(), QString("perfAdded"));
	const qint64 columnMs = timer.elapsed();
	qWarning() << "[timing]" << "column_add_rename" << columnMs;

	//e) undo/redo of the 100 edits. First unwind the two structural commands (untimed) so the
	//timed batch is exactly the edits, then time 100 undos and 100 redos of the single-cell
	//commands the edits pushed.
	expanded->undo();	//the rename
	expanded->undo();	//the inserted column
	QCOMPARE(_dataSet->columnCount(), 10);

	timer.restart();
	for(int i = 0; i < nEdits; i++)
		expanded->undo();
	const qint64 undoMs = timer.elapsed();
	QCOMPARE(_dataSet->data(_dataSet->index(probeRow, probeCol)).toString(), probeOrig);	//the undos really undid
	qWarning() << "[timing]" << "undo_total" << undoMs;

	timer.restart();
	for(int i = 0; i < nEdits; i++)
		expanded->redo();
	const qint64 redoMs = timer.elapsed();
	QCOMPARE(_dataSet->data(_dataSet->index(probeRow, probeCol)).toString(), QString("1000"));	//...and the redos redid
	qWarning() << "[timing]" << "redo_total" << redoMs;

	//f) find through the QML funnel (DataTableViewFind.searchNow, what typing/F3 use): the label
	//column holds label0..label6, so "label3" matches every 7th row (M > 0, a known count).
	QQuickWindow	* window	= _view->window();
	QQuickItem		* findBar	= findDataFindBar(window);
	QVERIFY(window && findBar);

	auto restoreFind = qScopeGuard([&]()
	{
		QMetaObject::invokeMethod(findBar, "closeFind");
		_view->clearFindMatch();
	});

	QVERIFY(QMetaObject::invokeMethod(findBar, "openFind"));
	QTRY_VERIFY(findBar->isVisible());

	//The search text lives in the find input (searchNow reads it); find the input by its
	//placeholder, the way the replace-input test finds its field.
	QQuickItem * findInput = nullptr;
	std::function<void(QQuickItem *)> walkForInput = [&](QQuickItem * item)
	{
		if(!findInput && item->property("placeholderText").toString() == "Find")
			findInput = item;
		for(QQuickItem * child : item->childItems())
			walkForInput(child);
	};
	walkForInput(findBar);
	QVERIFY2(findInput != nullptr, "the find bar's input field not found");

	//The one search funnel lives on the DataTableViewFind content item hosted by the bar.
	QQuickItem * findContent = nullptr;
	std::function<void(QQuickItem *)> walkForContent = [&](QQuickItem * item)
	{
		if(!findContent && QString(item->metaObject()->className()).startsWith("DataTableViewFind"))
			findContent = item;
		for(QQuickItem * child : item->childItems())
			walkForContent(child);
	};
	walkForContent(findBar);
	QVERIFY2(findContent != nullptr, "the DataTableViewFind content item not found");

	const QString searchTerm = "label3";
	QVERIFY(findInput->setProperty("text", searchTerm));
	_view->setCurrentCell(0, 0);	//deterministic scan start

	timer.restart();
	QVERIFY(QMetaObject::invokeMethod(findContent, "searchNow", Q_ARG(QVariant, true)));
	const qint64 searchFirstMs = timer.elapsed();
	qWarning() << "[timing]" << "search_first" << searchFirstMs;

	//The match count the search produced (a count, not ms): it must be identical between before/
	//after runs for the search timings to be comparable.
	const QVariantMap info = _view->matchInfo(searchTerm, false, false);
	QVERIFY2(info.value("total").toInt() > 0, qPrintable(QString("searching '%1' found nothing").arg(searchTerm)));
	qWarning() << "[timing]" << "search_match_count" << info.value("total").toInt();

	timer.restart();
	QVERIFY(QMetaObject::invokeMethod(findContent, "searchNow", Q_ARG(QVariant, true)));
	const qint64 searchRepeatMs = timer.elapsed();
	qWarning() << "[timing]" << "search_repeat" << searchRepeatMs;

	//The one loose bound: this whole annex must not run away (a wedge or an accidental O(n^2)
	//shows up here long before any per-phase threshold could). No per-phase CI-sensitive limits:
	//the logged timings are the deliverable.
	const qint64 totalMs = totalTimer.elapsed();
	qWarning() << "[timing]" << "total" << totalMs;
	QVERIFY2(totalMs < 120000, qPrintable(QString("the annex ran away: %1 ms total").arg(totalMs)));
}

void TestEditing::testDeletingOnlyDataSetClearsTheView()
{
	//Start from an empty workspace so debug.csv is the only dataset: earlier tests leave their
	//datasets behind, and deleting one dataset among several would simply switch to another.
	if(Workspace * oldWorkspace = DataSetPackage::pkg()->workspace())
		while(oldWorkspace->shownDataSet())
			oldWorkspace->deleteShownDataSet();

	_loadDebugCsv();

	Workspace * workspace = DataSetPackage::pkg()->workspace();
	QVERIFY(workspace != nullptr);
	QCOMPARE(workspace->dataSets().size(), size_t(1));
	QCOMPARE(workspace->shownDataSet(), _dataSet);
	QVERIFY(_view->isVisible());
	QVERIFY(_mainWindow->dataAvailable());
	QVERIFY(!_mainWindow->welcomePageVisible());

	const int colContNormal = _dataSet->getColumnIndex("contNormal");
	QVERIFY(colContNormal >= 0);
	QCOMPARE(_view->shownText(0, colContNormal), QString("0.99122228"));
	QVERIFY(_view->getColumnHeader(colContNormal) != nullptr);

	DataSetTableModel * table = qobject_cast<DataSetTableModel*>(_view->model());
	QVERIFY(table != nullptr);
	QSignalSpy modelResetSpy(table, &QAbstractItemModel::modelReset);

	//Exactly what the delete button in DataPanel.qml calls after its confirmation dialog.
	workspace->deleteShownDataSet();
	_dataSet = nullptr; //owned by the workspace, deleted with it

	//The workspace is empty, the proxy lost its source dataset (its filter and sorted data are
	//gone), and must still announce a reset: otherwise the view keeps its stale text items.
	QCOMPARE(workspace->dataSets().size(), size_t(0));
	QVERIFY(workspace->shownDataSet() == nullptr);
	QVERIFY(table->sourceModel() == nullptr);
	QCOMPARE(table->rowCount(), 0);
	QCOMPARE(table->columnCount(), 0);
	QVERIFY2(modelResetSpy.count() >= 1, "deleting the dataset must reset the table model");
	QCOMPARE(_view->shownText(0, colContNormal), QString(""));

	//No dataset and no analyses: the data panel goes away and the welcome page returns.
	QVERIFY(!_mainWindow->dataAvailable());
	QVERIFY(_mainWindow->welcomePageVisible());
	QTRY_VERIFY(!_view->isVisible());

	//Opening a new dataset afterwards restores the data state and the grid.
	_loadDebugCsv();
	QVERIFY(_mainWindow->dataAvailable());
	QVERIFY(!_mainWindow->welcomePageVisible());
	QCOMPARE(_view->shownText(0, _dataSet->getColumnIndex("contNormal")), QString("0.99122228"));
}

void TestEditing::testRapidMultiSyncInDataModeNoCrash()
{
	QTemporaryDir tempDir;
	QVERIFY(tempDir.isValid());

	const QString book5  = _testLibrary().absoluteFilePath("excel/Book5.xlsx");
	const QString curDt  = _testLibrary().absoluteFilePath("excel/CurrencyDateTime.xlsx");
	const QString dirty  = _testLibrary().absoluteFilePath("excel/DogToysDIRTY.xlsx");
	const QString target = tempDir.filePath("live_sync_burst.xlsx");
	QVERIFY(QFile::copy(book5, target));

	DataSet * ds = DataSetPackage::pkg()->createDataSet();
	QVERIFY(ds != nullptr);
	DataSetPackage::pkg()->workspace()->setShownDataSet(ds);
	DataSetPackage::pkg()->workspace()->refresh();

	{
		ExcelImporter importer;
		importer.loadDataSet(fq(target), ds, [](int){});
	}
	const int book5Cols = ds->columnCount();
	QVERIFY(book5Cols > 0);
	DataSetPackage::pkg()->newDataLoaded();
	_dataSet = ds;

	QTRY_VERIFY(_view->isVisible());
	QTRY_VERIFY(_view->getColumnHeader(0) != nullptr);
	QTest::qWait(100);

	ds->setDataFileAndTimeStamp(fq(target), QFileInfo(target).lastModified().toSecsSinceEpoch());
	ds->syncer().setDebounceMs(60);
	ds->syncer().startFileSyncing(target);
	auto stopSyncer = qScopeGuard([ds]() { ds->syncer().stopFileSyncing(); });
	QVERIFY(ds->dataFileSynch());
	QVERIFY(ds->syncer().isFileSyncing());

	QSignalSpy finishedSpy(&ds->syncer(), &DataSetSyncer::syncingFinished);

	//Drive 10 back-to-back watcher-triggered atomic .xlsx swaps through MainWindow's real
	//AsyncLoaderThread while the QML DataSetView is live in data mode, cycling schemas with
	//different column counts, row counts, labels, dates, and currency columns.
	const QStringList sequence = { curDt, book5, curDt, dirty, book5, curDt, book5, curDt, dirty, book5 };
	for (int i = 0; i < sequence.size(); ++i)
	{
		const QString tmp = tempDir.filePath(QString("swap_%1.tmp").arg(i));
		QFile::remove(tmp);
		QVERIFY(QFile::copy(sequence[i], tmp));

		const int prevFinished = finishedSpy.count();
		const QString replaceError = atomicReplace(tmp, target);
		QVERIFY2(replaceError.isEmpty(), qPrintable(replaceError));

		QTRY_COMPARE_WITH_TIMEOUT(finishedSpy.count(), prevFinished + 1, 30000);
		QVERIFY2(finishedSpy.last().at(1).toBool(), qPrintable(QString("Sync #%1 failed").arg(i + 1)));
		//Adding/removing columns during sync must never flip dataFileSynch off.
		QVERIFY2(ds->dataFileSynch(), qPrintable(QString("dataFileSynch unexpectedly turned off after sync #%1").arg(i + 1)));
		QVERIFY(ds->syncer().isFileSyncing());
	}

	//Let any trailing watcher debounce settle so AsyncLoaderThread is idle before teardown.
	QTest::qWait(200);
	QCOMPARE(finishedSpy.count(), sequence.size());

	//Final workbook is Book5.xlsx: verify the DataSet and live DataSetView both reflect it.
	QCOMPARE(ds->columnCount(), book5Cols);
	QTRY_VERIFY(_view->getColumnHeader(0) != nullptr);
	const QString expected00 = ds->data(ds->index(0, 0), Qt::DisplayRole).toString();
	QVERIFY(!expected00.isEmpty());
	QTRY_COMPARE_WITH_TIMEOUT(_view->shownText(0, 0), expected00, 5000);
}

//Visible items of the UI that satisfy the condition
static QList<QQuickItem*> visibleItems(QQuickWindow * window, std::function<bool(QQuickItem*)> condition)
{
	QList<QQuickItem*> found, todo = { window->contentItem() };

	while(!todo.isEmpty())
	{
		QQuickItem * item = todo.takeLast();
		todo += item->childItems();

		if(item->isVisible() && condition(item))
			found << item;
	}

	return found;
}

//The input of a label (or value) in the Label editor
static QQuickItem * labelEditorInput(QQuickWindow * window, const QString & text, const QString & name = "labelInput")
{
	return visibleItems(window, [&](QQuickItem * item) { return item->inherits("QQuickTextInput") && item->property("text") == text && QQmlEngine::contextForObject(item)->nameForObject(item) == name; }).value(0);
}

//The column window may (re)open on another tab, such as the column definition when there is little room
static void showLabelEditorTab(QQuickWindow * window, ColumnModel * columnModel)
{
	for(QQuickItem * tabBar : visibleItems(window, [](QQuickItem * item) { return item->inherits("QQuickTabBar"); }))
		for(int i = 0; i < columnModel->tabs().size(); i++)
			if(columnModel->tabs()[i].toMap()["name"] == "label")
				tabBar->setProperty("currentIndex", i);
}

void TestEditing::testTabInLabelEditorCommitsTheLabel()
{
	_loadDebugCsv();

	ColumnModel * columnModel = qobject_cast<ColumnModel*>(qmlContext(_view)->contextProperty("columnModel").value<QObject*>());
	QVERIFY(columnModel != nullptr);

	const int genderCol = _dataSet->getColumnIndex("facGender");
	QVERIFY(genderCol > 0);

	emit DataSetPackage::pkg()->chooseColumn(genderCol);
	columnModel->setVisible(true);
	auto closeLabelEditor = qScopeGuard([&]{ columnModel->setVisible(false); });
	QTRY_COMPARE(columnModel->chosenColumn(), genderCol);

	auto visibleItems		= [&](std::function<bool(QQuickItem*)> condition) { return ::visibleItems(_view->window(), condition); };
	auto labelInput			= [&](const QString & text = "f", const QString & name = "labelInput") { return labelEditorInput(_view->window(), text, name); };
	auto labelEditorShown	= [&] { showLabelEditorTab(_view->window(), columnModel); return labelInput() != nullptr; };

	QTRY_VERIFY(labelEditorShown());
	QTest::qWait(200); //the table rebuilds once more after the window opened

	QPointer<QQuickItem> input = labelInput();
	QVERIFY(input != nullptr);
	input->forceActiveFocus();
	input->setProperty("cursorPosition", 1);
	QVERIFY(input->hasActiveFocus());

	QTest::keyClick(_view->window(), Qt::Key_X);
	QTest::keyClick(_view->window(), Qt::Key_Tab);

	auto labels = [&]
	{
		QStringList found;
		for(int row = 0; row < columnModel->rowCount(); row++)
			found << columnModel->data(columnModel->index(row, 0), int(dataPkgRoles::label)).toString();
		return found;
	};

	QTRY_COMPARE(labels(), QStringList({"fx", "m"}));
	QCOMPARE(columnModel->chosenColumn(), genderCol);

	//Tab goes to the next label and shift+tab to the previous one, also once the rows are rebuilt
	auto focusedText = [&] { QQuickItem * item = _view->window()->activeFocusItem(); return item ? item->property("selectedText").toString() : QString(); };

	QTRY_COMPARE(focusedText(), "m");
	QVERIFY(!columnModel->data(columnModel->index(0, 0), int(dataPkgRoles::selected)).toBool());
	QVERIFY( columnModel->data(columnModel->index(1, 0), int(dataPkgRoles::selected)).toBool());
	QTest::qWait(300);
	QCOMPARE(focusedText(), "m");

	//Undo right after tab is about the label that was saved
	QTest::keySequence(_view->window(), QKeySequence(QKeySequence::Undo));
	QTRY_COMPARE(labels(), QStringList({"f", "m"}));
	columnModel->redo();
	QTRY_COMPARE(labels(), QStringList({"fx", "m"}));
	QTRY_VERIFY(labelInput("m") != nullptr);
	labelInput("m")->forceActiveFocus();
	labelInput("m")->setProperty("cursorPosition", 0);

	//Ctrl+tab is not tab
	QTest::keyClick(_view->window(), Qt::Key_Tab, Qt::ControlModifier);
	QCOMPARE(_view->window()->activeFocusItem(), labelInput("m"));
	QTest::keyClick(_view->window(), Qt::Key_Delete);

	QTest::keyClick(_view->window(), Qt::Key_Y);
	QTest::keyClick(_view->window(), Qt::Key_Backtab, Qt::ShiftModifier);
	QTRY_COMPARE(labels(), QStringList({"fx", "y"}));
	QTRY_COMPARE(focusedText(), "fx");
	QCOMPARE(columnModel->chosenColumn(), genderCol);

	//An emptied label loses its row, which does not make tab skip the next one
	QTest::keyClick(_view->window(), Qt::Key_Delete);
	QTest::keyClick(_view->window(), Qt::Key_Tab);
	QTRY_COMPARE(labels(), QStringList({"y"}));
	QTRY_COMPARE(focusedText(), "y");

	//A single label is its own next one, also when it was edited
	QTest::keyClick(_view->window(), Qt::Key_Z);
	QTest::keyClick(_view->window(), Qt::Key_Tab);
	QTRY_COMPARE(labels(), QStringList({"z"}));
	QTRY_COMPARE(focusedText(), "z");

	//With the focus on the table itself the same holds for the other grid keys
	DataSetView * labelTable = qobject_cast<DataSetView*>(visibleItems([&](QQuickItem * item) { return item != _view && qobject_cast<DataSetView*>(item); }).value(0));
	QVERIFY(labelTable != nullptr);
	labelTable->forceActiveFocus();
	QVERIFY(labelTable->hasActiveFocus());

	QTest::keyClick(_view->window(), Qt::Key_Down);
	QCOMPARE(columnModel->chosenColumn(), genderCol);

	//Undo belongs to the application there, only the data grid claims it
	auto claims = [](DataSetView * view, int key)
	{
		QKeyEvent event(QEvent::ShortcutOverride, key, Qt::ControlModifier);
		event.ignore();
		QCoreApplication::sendEvent(view, &event);
		return event.isAccepted();
	};

	QVERIFY( claims(_view,		Qt::Key_Z));
	QVERIFY(!claims(labelTable,	Qt::Key_Z));

	//Select all and copy do work there, also when a row has the focus (a click next to the inputs)
	QQuickItem * row = visibleItems([&](QQuickItem * item) { return item->parentItem() == labelTable && item->isFocusScope(); }).value(0);
	QVERIFY(row != nullptr);

	for(QQuickItem * focused : { static_cast<QQuickItem*>(labelTable), row })
	{
		focused->forceActiveFocus();
		QVERIFY(focused->hasActiveFocus());

		QGuiApplication::clipboard()->setText("before");
		QTest::keyClick(_view->window(), Qt::Key_A, Qt::ControlModifier);
		QTest::keyClick(_view->window(), Qt::Key_C, Qt::ControlModifier);
		QTRY_COMPARE(QGuiApplication::clipboard()->text(), labels().join("\n"));
	}

	//Tab walks through all labels of a long list, which scrolls along
	const int fiftyCol = _dataSet->getColumnIndex("facFifty");
	emit DataSetPackage::pkg()->chooseColumn(fiftyCol);
	QTRY_COMPARE(columnModel->chosenColumn(), fiftyCol);

	columnModel->setProperty("currentColumnType", "nominal");
	columnModel->setHasLabelsQ(true);
	QTRY_COMPARE(columnModel->rowCount(), 50);

	columnModel->setLabel(1, "same"); //the same label for two values
	columnModel->setLabel(2, "same");

	const QStringList fifty = labels();
	QTRY_VERIFY(labelInput(fifty[0]) != nullptr);
	QTest::qWait(200);
	labelInput(fifty[0])->forceActiveFocus();

	for(int row = 1; row < fifty.size(); row++)
	{
		QTest::keyClick(_view->window(), Qt::Key_Tab);
		QTest::qWait(1);
		QTRY_COMPARE(focusedText(), fifty[row]);
	}

	//After the last one comes the first again, and the other way around
	QTest::keyClick(_view->window(), Qt::Key_Tab);
	QTRY_COMPARE(focusedText(), fifty.first());
	QTest::keyClick(_view->window(), Qt::Key_Backtab, Qt::ShiftModifier);
	QTRY_COMPARE(focusedText(), fifty.last());
	QCOMPARE(labels(), fifty);
	QCOMPARE(columnModel->chosenColumn(), fiftyCol);

	//In the values tab goes to the next value, also when the edited one is sorted to the end
	const int experimCol = _dataSet->getColumnIndex("facExperim");
	emit DataSetPackage::pkg()->chooseColumn(experimCol);
	QTRY_COMPARE(columnModel->chosenColumn(), experimCol);
	QTRY_VERIFY(labelInput("control", "valueInput") != nullptr);
	QTest::qWait(200);
	labelInput("control", "valueInput")->forceActiveFocus();

	QTest::keyClick(_view->window(), Qt::Key_Home);
	QTest::keyClick(_view->window(), Qt::Key_Z);
	QTest::keyClick(_view->window(), Qt::Key_Tab);
	QTRY_COMPARE(columnModel->labelRowKey(1).first(), "zcontrol");
	QTRY_COMPARE(focusedText(), "experimental");
	QCOMPARE(_view->window()->activeFocusItem(), labelInput("experimental", "valueInput"));

	//Shift+tab there goes back, and from the first row to the last
	auto focusedValueRow = [&]
	{
		QQuickItem	* item		= _view->window()->activeFocusItem();
		QQmlContext	* context	= item ? QQmlEngine::contextForObject(item) : nullptr;
		return context && context->nameForObject(item) == "valueInput" ? context->contextProperty("rowIndex").toInt() : -1;
	};

	labelInput("zcontrol", "valueInput")->forceActiveFocus();
	QTest::keyClick(_view->window(), Qt::Key_Backtab, Qt::ShiftModifier);
	QTRY_COMPARE(focusedValueRow(), 0);
	QVERIFY(columnModel->data(columnModel->index(0, 0), int(dataPkgRoles::selected)).toBool());
	QTest::keyClick(_view->window(), Qt::Key_Backtab, Qt::ShiftModifier);
	QTRY_COMPARE(focusedValueRow(), 1);

	//Two rows with the same value: tab does not get stuck on the first one
	columnModel->addLabel("experimental", "other");
	QTRY_COMPARE(columnModel->rowCount(), 3);
	QTest::qWait(200);
	const QStringList experim = labels();
	QVERIFY(labelInput(experim[0]) != nullptr);
	labelInput(experim[0])->forceActiveFocus();

	for(int row = 1; row < experim.size(); row++)
	{
		QTest::keyClick(_view->window(), Qt::Key_Tab);
		QTRY_COMPARE(focusedText(), experim[row]);
	}
}

void TestEditing::testReturnInLabelEditor()
{
	//Return commits a label or value. The rows are rebuilt then, and the edited one may be gone or sorted to another place
	_loadDebugCsv();

	ColumnModel * columnModel = qobject_cast<ColumnModel*>(qmlContext(_view)->contextProperty("columnModel").value<QObject*>());
	QVERIFY(columnModel != nullptr);

	emit DataSetPackage::pkg()->chooseColumn(_dataSet->getColumnIndex("facGender"));
	columnModel->setVisible(true);
	auto closeLabelEditor = qScopeGuard([&]{ columnModel->setVisible(false); });

	auto rows = [&]
	{
		QStringList found;
		for(int row = 0; row < columnModel->rowCount(); row++)
			found << columnModel->labelRowKey(row).join("=");
		return found;
	};

	auto edit = [&](const QString & text, const QString & name, Qt::Key key)
	{
		QQuickItem * input = labelEditorInput(_view->window(), text, name);
		input->forceActiveFocus();
		QMetaObject::invokeMethod(input, "selectAll");
		QTest::keyClick(_view->window(), key);
	};

	QTRY_VERIFY((showLabelEditorTab(_view->window(), columnModel), labelEditorInput(_view->window(), "f") != nullptr));
	QTest::qWait(200); //the table rebuilds once more after the window opened

	const int undoSteps = UndoStack::singleton()->index();

	for(Qt::Key returnKey : { Qt::Key_Return, Qt::Key_Enter })
	{
		//An emptied label loses its row
		edit("f", "labelInput", Qt::Key_Delete);
		QTest::keyClick(_view->window(), returnKey);
		QTRY_COMPARE(rows(), QStringList({"m=m"}));
		QCOMPARE(UndoStack::singleton()->index(), undoSteps + 1);
		UndoStack::singleton()->undo();
		QTRY_COMPARE(rows(), QStringList({"f=f", "m=m"}));
		QTest::qWait(200);

		//A changed value is sorted to the end
		edit("f", "valueInput", Qt::Key_Z);
		QTest::keyClick(_view->window(), returnKey);
		QTRY_COMPARE(rows().first(), "m=m");
		QVERIFY(rows().last().startsWith("z="));
		QCOMPARE(UndoStack::singleton()->index(), undoSteps + 1);
		UndoStack::singleton()->undo();
		QTRY_COMPARE(rows(), QStringList({"f=f", "m=m"}));
		QTest::qWait(200);
	}

	//The cells are also rebuilt when the window gets another size during an edit
	edit("f", "labelInput", Qt::Key_X);
	const int width = _view->window()->width();
	_view->window()->setWidth(width - 50);
	QTRY_COMPARE(rows(), QStringList({"f=x", "m=m"}));
	QCOMPARE(UndoStack::singleton()->index(), undoSteps + 1);
	_view->window()->setWidth(width);
	QTest::qWait(200);

	//Ctrl+click on another label selects it and gives the focus to the table, so that Ctrl+A and Ctrl+C work there
	labelEditorInput(_view->window(), "x")->forceActiveFocus();
	QQuickItem * other = labelEditorInput(_view->window(), "m");
	QTest::mouseClick(_view->window(), Qt::LeftButton, Qt::ControlModifier, other->mapToScene(QPointF(5, other->height() / 2)).toPoint());
	QTRY_VERIFY(columnModel->data(columnModel->index(1, 0), int(dataPkgRoles::selected)).toBool());
	QVERIFY(qobject_cast<DataSetView*>(_view->window()->activeFocusItem()) != nullptr);
	QVERIFY(_view->window()->activeFocusItem() != _view);

	//Also when the click ends an edit that sorts the rows differently
	columnModel->unselectAll();
	QTest::qWait(200);
	edit("f", "valueInput", Qt::Key_Z);
	other = labelEditorInput(_view->window(), "m");
	QTest::mouseClick(_view->window(), Qt::LeftButton, Qt::ControlModifier, other->mapToScene(QPointF(5, other->height() / 2)).toPoint());
	QTRY_COMPARE(rows().first(), "m=m");
	QVERIFY( columnModel->data(columnModel->index(0, 0), int(dataPkgRoles::selected)).toBool());
	QVERIFY(!columnModel->data(columnModel->index(1, 0), int(dataPkgRoles::selected)).toBool());
}

void TestEditing::testRemoveLabelDuringAnEdit()
{
	_loadDebugCsv();

	ColumnModel * columnModel = qobject_cast<ColumnModel*>(qmlContext(_view)->contextProperty("columnModel").value<QObject*>());
	QVERIFY(columnModel != nullptr);

	emit DataSetPackage::pkg()->chooseColumn(_dataSet->getColumnIndex("facGender"));
	columnModel->setVisible(true);
	auto closeLabelEditor = qScopeGuard([&]{ columnModel->setVisible(false); });

	QTRY_VERIFY((showLabelEditorTab(_view->window(), columnModel), labelEditorInput(_view->window(), "f") != nullptr));
	QTest::qWait(200); //the table rebuilds once more after the window opened

	auto rows = [&]
	{
		QStringList found;
		for(int row = 0; row < columnModel->rowCount(); row++)
			found << columnModel->labelRowKey(row).join("=") + (columnModel->data(columnModel->index(row, 0), int(dataPkgRoles::filter)).toBool() ? "" : " off");
		return found;
	};

	QQuickWindow	* window	= _view->window();
	const int		undoSteps	= UndoStack::singleton()->index();

	auto edit = [&](const QString & text, const QString & name, Qt::Key key)
	{
		QQuickItem * input = labelEditorInput(window, text, name);
		input->forceActiveFocus();

		if(key != Qt::Key_unknown)
		{
			QMetaObject::invokeMethod(input, "selectAll");
			QTest::keyClick(window, key);
		}
	};

	//In the row of a label: the filter mark is left of its value, and the button to remove it right of its text
	auto clickFilterMark	= [&](const QString & value) { QQuickItem * input = labelEditorInput(window, value, "valueInput"); QTest::mouseClick(window, Qt::LeftButton, Qt::NoModifier, input->mapToScene(QPointF(-15,					input->height() / 2)).toPoint()); };
	auto clickRemove		= [&](const QString & label) { QQuickItem * input = labelEditorInput(window, label, "labelInput"); QTest::mouseClick(window, Qt::LeftButton, Qt::NoModifier, input->mapToScene(QPointF(input->width() + 15,	input->height() / 2)).toPoint()); };
	auto undoAll			= [&]
	{
		while(UndoStack::singleton()->index() > undoSteps)
			UndoStack::singleton()->undo();
		QTest::qWait(200);
	};

	QCOMPARE(rows(), QStringList({"f=f", "m=m"}));

	//Only the focus, without a change
	edit("f", "labelInput", Qt::Key_unknown);
	clickRemove("f");
	QTRY_COMPARE(rows(), QStringList({"m=m"}));
	undoAll();
	QCOMPARE(rows(), QStringList({"f=f", "m=m"}));

	//A change in the other label
	edit("m", "labelInput", Qt::Key_X);
	clickRemove("f");
	QTRY_COMPARE(rows(), QStringList({"m=x"}));
	undoAll();
	QCOMPARE(rows(), QStringList({"f=f", "m=m"}));

	//A change that sorts the row differently
	edit("f", "valueInput", Qt::Key_Z);
	clickRemove("f");
	QTRY_COMPARE(rows(), QStringList({"m=m"}));
	undoAll();
	QCOMPARE(rows(), QStringList({"f=f", "m=m"}));

	edit("f", "valueInput", Qt::Key_Z);
	clickFilterMark("m");
	QTRY_COMPARE(rows().first(), "m=m off");
	QVERIFY(rows().last().startsWith("z="));
	undoAll();
	QCOMPARE(rows(), QStringList({"f=f", "m=m"}));
}

void TestEditing::testSelectedLabelsKeepTheirRow()
{
	_loadDebugCsv();

	ColumnModel * columnModel = qobject_cast<ColumnModel*>(qmlContext(_view)->contextProperty("columnModel").value<QObject*>());
	QVERIFY(columnModel != nullptr);

	emit DataSetPackage::pkg()->chooseColumn(_dataSet->getColumnIndex("facExperim"));

	auto rows = [&]
	{
		QStringList found;
		for(int row = 0; row < columnModel->rowCount(); row++)
			found << columnModel->labelRowKey(row).join("=");
		return found;
	};

	auto selected = [&]
	{
		QStringList found;
		for(int row = 0; row < columnModel->rowCount(); row++)
			if(columnModel->data(columnModel->index(row, 0), int(dataPkgRoles::selected)).toBool())
				found << columnModel->labelRowKey(row).join("=");
		return found;
	};

	QCOMPARE(rows(), QStringList({"control=control", "experimental=experimental"}));

	//The button in the editor follows the setting
	QSignalSpy autoSortChanged(columnModel, &ColumnModel::autoSortChanged);
	QVERIFY(columnModel->autoSort());
	columnModel->toggleAutoSortByValues();
	QVERIFY(!columnModel->autoSort());
	QCOMPARE(autoSortChanged.count(), 1);

	//Of two rows with the same value only the selected one moves
	columnModel->addLabel("control", "other");
	QCOMPARE(rows(), QStringList({"control=control", "experimental=experimental", "control=other"}));
	columnModel->setSelected(2, Qt::NoModifier);
	QCOMPARE(selected(), QStringList({"control=other"}));
	columnModel->moveSelectionUp();
	QCOMPARE(rows(), QStringList({"control=control", "control=other", "experimental=experimental"}));
	QCOMPARE(selected(), QStringList({"control=other"}));
	UndoStack::singleton()->undo();
	QCOMPARE(rows(), QStringList({"control=control", "experimental=experimental", "control=other"}));
	UndoStack::singleton()->redo();
	QCOMPARE(rows(), QStringList({"control=control", "control=other", "experimental=experimental"}));

	//A row stays selected when its value is changed, so that one moves
	columnModel->unselectAll();
	columnModel->setSelected(1, Qt::NoModifier);
	columnModel->setValue(1, "third");
	QCOMPARE(selected().size(), 1);
	columnModel->moveSelectionDown();
	QVERIFY2(rows().last().startsWith("third="), qPrintable(rows().join(", ")));

	//A new label is not selected, also when it gets the id of a removed one
	columnModel->unselectAll();
	columnModel->addLabel("removed", "removed");
	const int added = rows().indexOf("removed=removed");
	QVERIFY(added >= 0);
	columnModel->setSelected(added, Qt::NoModifier);
	QCOMPARE(selected(), QStringList({"removed=removed"}));
	columnModel->deleteLabel(added);
	QCOMPARE(selected(), QStringList());
	columnModel->addLabel("new", "new");
	QVERIFY(rows().contains("new=new"));
	QCOMPARE(selected(), QStringList());

	//The selection is about this column only
	emit DataSetPackage::pkg()->chooseColumn(_dataSet->getColumnIndex("facGender"));
	QCOMPARE(selected(), QStringList());
}
