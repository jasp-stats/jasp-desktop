//
// Copyright (C) 2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#include "testcsvpreviewmodel.h"
#include "numbersinlocales.h"
#include "utilities/csvpreviewmodel.h"
#include "utilities/desktopcommunicator.h"
#include "utilities/languagemodel.h"
#include "utilities/settings.h"
#include "qutils.h"
#include "columnutils.h"
#include "columntype.h"
#include <QLocale>
#include <QScopeGuard>
#include <QRegularExpression>
#include <QQmlComponent>
#include <QQmlContext>
#include <QQmlEngine>
#include <QQuickItem>
#include <memory>

void TestCsvPreviewModel::initTestCase()
{
	//CsvPreviewModel offers the languages and territories that LanguageModel knows about, so there has to be one
	Settings::informSettingsThatThisIsATest();
	_languageModel = new LanguageModel(nullptr, nullptr, this);
}


void TestCsvPreviewModel::testCsvParsing()
{
    CsvPreviewModel model;
    
 	QString rawData = "Col1,Col2,Col3\nVal1,Val2,Val3\n1.2,1.20,1.344";
    model.preparePreview(rawData, ',');

    QCOMPARE(model.rowCount(), 3);
    QCOMPARE(model.columnCount(), 3);

    // Check first row (header)
    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1"));
    QCOMPARE(model.data(model.index(0, 1), Qt::DisplayRole).toString(), QString("Col2"));
    QCOMPARE(model.data(model.index(0, 2), Qt::DisplayRole).toString(), QString("Col3"));

    // Check second row
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"Val1\""));
	QCOMPARE(model.data(model.index(1, 1), Qt::DisplayRole).toString(), QString("\"Val2\""));
	QCOMPARE(model.data(model.index(1, 2), Qt::DisplayRole).toString(), QString("\"Val3\""));

    // Check third row
	QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("1.2"));
	QCOMPARE(model.data(model.index(2, 1), Qt::DisplayRole).toString(), QString("1.2"));
	QCOMPARE(model.data(model.index(2, 2), Qt::DisplayRole).toString(), QString("1.344"));

    // Test delimiter change to wrong delimiter
    model.preparePreview(rawData, ';');
    QCOMPARE(model.rowCount(), 3);
    QCOMPARE(model.columnCount(), 1);
    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1,Col2,Col3"));

    // Test delimiter change back to correct one
    model.preparePreview(rawData, ',');
    QCOMPARE(model.columnCount(), 3);
    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1"));
}

void TestCsvPreviewModel::testDifferentDelimiters()
{
    CsvPreviewModel model;

    // Semicolon delimiter
 	QString semicolonData = "Col1;Col2;Col3\n1,2;1,234;1.2";
    model.preparePreview(semicolonData, ';');
    QCOMPARE(model.columnCount(), 3);
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"1,2\""));
	//A comma with three digits behind it groups thousands in English, the language of the interface these tests run with, so this is a number and not a label
	QCOMPARE(model.data(model.index(1, 1), Qt::DisplayRole).toString(), QString("1234"));
	QCOMPARE(model.data(model.index(1, 2), Qt::DisplayRole).toString(), QString("1.2"));

    // Tab delimiter
    QString tabData = "Col1\tCol2\tCol3\nVal1\tVal2\tVal3";
    model.preparePreview(tabData, '\t');
    QCOMPARE(model.columnCount(), 3);
    QCOMPARE(model.data(model.index(0, 2), Qt::DisplayRole).toString(), QString("Col3"));
}

void TestCsvPreviewModel::testComplexCsvParsing()
{
    CsvPreviewModel model;
    
    QString rawData = 
        "ID,Names,Gender,Age,Add.,Tel.,Text\n"
        "1,One,M,32,ABBA,1234567891,\"test\"\"Quote\"\"\"\n"
        "2,Two,M,21,,1234567890,\"test：\nnewlines\"\n"
        "3,Three,F,18,,,\"this,is,text\"";

    model.preparePreview(rawData, ',');

    QCOMPARE(model.rowCount(), 4);    // header + 3 data rows
    QCOMPARE(model.columnCount(), 7);

    // Header row
    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("ID"));
    QCOMPARE(model.data(model.index(0, 1), Qt::DisplayRole).toString(), QString("Names"));
    QCOMPARE(model.data(model.index(0, 2), Qt::DisplayRole).toString(), QString("Gender"));
    QCOMPARE(model.data(model.index(0, 3), Qt::DisplayRole).toString(), QString("Age"));
    QCOMPARE(model.data(model.index(0, 4), Qt::DisplayRole).toString(), QString("Add."));
    QCOMPARE(model.data(model.index(0, 5), Qt::DisplayRole).toString(), QString("Tel."));
    QCOMPARE(model.data(model.index(0, 6), Qt::DisplayRole).toString(), QString("Text"));

    QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("1"));
    QCOMPARE(model.data(model.index(1, 1), Qt::DisplayRole).toString(), QString("\"One\""));
    QCOMPARE(model.data(model.index(1, 2), Qt::DisplayRole).toString(), QString("\"M\""));
    QCOMPARE(model.data(model.index(1, 3), Qt::DisplayRole).toString(), QString("32"));
    QCOMPARE(model.data(model.index(1, 4), Qt::DisplayRole).toString(), QString("\"ABBA\""));
    QCOMPARE(model.data(model.index(1, 5), Qt::DisplayRole).toString(), QString("1234567891"));
    // Expected: test"Quote" (inner double quote from escaped "")
    // The preview adds outer quotes for non-numeric strings, so final display: "test"Quote""
    // In QString literal: "\"test\"Quote\"\""
    QCOMPARE(model.data(model.index(1, 6), Qt::DisplayRole).toString(), QString("\"test\"Quote\"\""));

    QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("2"));
    QCOMPARE(model.data(model.index(2, 1), Qt::DisplayRole).toString(), QString("\"Two\""));
    QCOMPARE(model.data(model.index(2, 2), Qt::DisplayRole).toString(), QString("\"M\""));
    QCOMPARE(model.data(model.index(2, 3), Qt::DisplayRole).toString(), QString("21"));
    QCOMPARE(model.data(model.index(2, 4), Qt::DisplayRole).toString(), QString(""));   // empty field
    QCOMPARE(model.data(model.index(2, 5), Qt::DisplayRole).toString(), QString("1234567890"));
    // Newline replaced with space: "test： newlines", plus outer quotes: "\"test： newlines\""
    QCOMPARE(model.data(model.index(2, 6), Qt::DisplayRole).toString(), QString("\"test： newlines\""));

    QCOMPARE(model.data(model.index(3, 0), Qt::DisplayRole).toString(), QString("3"));
    QCOMPARE(model.data(model.index(3, 1), Qt::DisplayRole).toString(), QString("\"Three\""));
    QCOMPARE(model.data(model.index(3, 2), Qt::DisplayRole).toString(), QString("\"F\""));
    QCOMPARE(model.data(model.index(3, 3), Qt::DisplayRole).toString(), QString("18"));
    QCOMPARE(model.data(model.index(3, 4), Qt::DisplayRole).toString(), QString(""));
    QCOMPARE(model.data(model.index(3, 5), Qt::DisplayRole).toString(), QString(""));
    // Field contains commas but is quoted as a whole, preview adds outer quotes
    QCOMPARE(model.data(model.index(3, 6), Qt::DisplayRole).toString(), QString("\"this,is,text\""));
}

void TestCsvPreviewModel::testNoTrailingNewline()
{
    CsvPreviewModel model;

    QString rawData = "Col1,Col2,Col3\nVal1,Val2,Val3\n1.2,1.20,1.344";
    model.preparePreview(rawData, ',');

    QCOMPARE(model.rowCount(), 3);
    QCOMPARE(model.columnCount(), 3);

    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1"));
    QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"Val1\""));
    QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("1.2"));
}

void TestCsvPreviewModel::testCRLFLineEndings()
{
    CsvPreviewModel model;

    QString rawData = "Col1,Col2\r\nVal1,Val2\r\n1.2,1.20";
    model.preparePreview(rawData, ',');

    QCOMPARE(model.rowCount(), 3);
    QCOMPARE(model.columnCount(), 2);

    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1"));
    QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"Val1\""));
    QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("1.2"));

    // Fields should NOT have trailing spaces from \r replacement
    QCOMPARE(model.data(model.index(2, 1), Qt::DisplayRole).toString(), QString("1.2"));
}

void TestCsvPreviewModel::testCRLineEndings()
{
    CsvPreviewModel model;

    QString rawData = "Col1,Col2\rVal1,Val2\r1.2,1.20";
    model.preparePreview(rawData, ',');

    QCOMPARE(model.rowCount(), 3);
    QCOMPARE(model.columnCount(), 2);

    QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("Col1"));
    QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"Val1\""));
    QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("1.2"));
}

///The preview reads numbers with the locale chosen in the dialog, not with the one of the interface.
///A dot means something very different in German than it does in English.
void TestCsvPreviewModel::testImportLocale()
{
	CsvPreviewModel model;

	LanguageModel * languages = LanguageModel::lang();

	const QString	german	= languages->entryNameForLocale(QLocale(QLocale::German)),
					english	= languages->entryNameForLocale(QLocale(QLocale::English));

	//The short list is the very same one the preferences offer, so entries carry the language code: "de - Deutsch"
	QVERIFY(!german.isEmpty());
	QVERIFY( german.startsWith("de - "));
	QCOMPARE(model.languages(), languages->languageEntryNames());
	QVERIFY( model.languages().contains(german));
	QVERIFY( model.languages().contains(english));

	model.preparePreview("Col1,Col2\n86.298,1.2", ',');

	//The dropdown opens on language(), so languages() has to offer it
	QVERIFY2(model.languages().contains(model.language()), qPrintable("languages() does not offer " + model.language()));

	//In English a dot is a decimal point, so this column holds eighty-six point something
	model.setLanguage(english);
	QCOMPARE(model.language(),		english);
	QCOMPARE(model.importLocale().language(), QLocale::English);
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("86.298"));

	//In German that same dot is a thousands separator, so this column is eighty-six thousand, without reloading the file
	model.setLanguage(german);
	QCOMPARE(model.language(),		german);
	QCOMPARE(model.importLocale().language(), QLocale::German);
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("86298"));

	//The example tells the user exactly that, before they press Load
	QVERIFY(model.parseExample().contains("86298"));

	model.setLanguage(english);
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("86.298"));
}

///Closing the dialog has to hand the locale to the importer, which is waiting on another thread
void TestCsvPreviewModel::testImportLocaleIsHandedToTheImporter()
{
	CsvPreviewModel model;

	DesktopCommunicator::singleton()->setKnownImportLocale(std::nullopt);
	QVERIFY(!DesktopCommunicator::singleton()->knownImportLocale());

	model.preparePreview("Col1,Col2\n86.298,1.2", ',');
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::German)));

	model.setVisible(false); //What pressing Load or Cancel comes down to

	QVERIFY(DesktopCommunicator::singleton()->knownImportLocale());
	QCOMPARE(DesktopCommunicator::singleton()->knownImportLocale()->language(), QLocale::German);

	DesktopCommunicator::singleton()->setKnownImportLocale(std::nullopt);
}

///The dialog opens on whatever language the preferences are set to, also when they were changed since the previous import
void TestCsvPreviewModel::testLocaleFallsBackOnTheInterface()
{
	CsvPreviewModel model;

	LanguageModel * languages = LanguageModel::lang();

	const QString german = languages->entryNameForLocale(QLocale(QLocale::German));

	model.preparePreview("Col1,Col2\n86.298,1.2", ',');

	//Straight out of the dialog, before anyone touched anything
	QCOMPARE(model.language(),		languages->currentLanguage());
	QCOMPARE(model.importLocale(),	languages->localeForEntryName(languages->currentLanguage()));

	model.setLanguage(german);
	QCOMPARE(model.importLocale().language(), QLocale::German);

	//Which is where every import starts, see preparePreview below
	model.resetLocaleToInterface();

	QCOMPARE(model.language(),		languages->currentLanguage());
	QCOMPARE(model.importLocale(),	languages->localeForEntryName(languages->currentLanguage()));

	//And opening the dialog again re-reads the preferences rather than keeping what the previous import used,
	//which is what makes a language changed in Preferences/Interface show up here as the new default
	model.setLanguage(german);
	QCOMPARE(model.importLocale().language(), QLocale::German);

	model.preparePreview("Col1,Col2\n86.298,1.2", ',');

	QCOMPARE(model.language(),		languages->currentLanguage());
	QCOMPARE(model.importLocale(),	languages->localeForEntryName(languages->currentLanguage()));
}

///Hundreds of languages are hard to pick from, so only the ones JASP itself speaks are offered until More languages is ticked
void TestCsvPreviewModel::testMoreLanguagesWidensTheLanguageList()
{
	CsvPreviewModel model;

	LanguageModel * languages = LanguageModel::lang();

	model.preparePreview("Col1,Col2\n86.298,1.2", ',');

	QVERIFY(!model.moreLanguages());

	const QStringList shortList = model.languages();

	QCOMPARE(shortList, languages->languageEntryNames());

	model.setMoreLanguages(true);

	const QStringList wholeRange = model.languages();

	QCOMPARE(wholeRange, languages->altLanguages());
	QVERIFY (wholeRange.size() > shortList.size());

	//The whole range names its languages natively, so the same locale is shown under another name and has to stay selectable
	QVERIFY2(wholeRange.contains(model.language()), qPrintable("the whole range does not offer " + model.language()));

	//A language JASP is not translated into can only be picked while More languages is on, so folding it away has to let go of it again
	QString notTranslatedInto;

	for(const QString & language : wholeRange)
		if(languages->entryNameForLocale(languages->localeForNames(language, "")).isEmpty())
		{
			notTranslatedInto = language;
			break;
		}

	QVERIFY(!notTranslatedInto.isEmpty());

	model.setLanguage(notTranslatedInto);
	QCOMPARE(model.language(), notTranslatedInto);

	model.setMoreLanguages(false);

	QVERIFY (model.languages().contains(model.language()));
	QCOMPARE(model.language(),		languages->currentLanguage());
	QCOMPARE(model.importLocale(),	languages->localeForEntryName(languages->currentLanguage()));

	//A language JASP does speak survives the switch both ways, only its name changes with the list
	model.setMoreLanguages(true);
	model.setLanguage(QLocale(QLocale::German).nativeLanguageName());
	QCOMPARE(model.importLocale().language(), QLocale::German);

	model.setMoreLanguages(false);
	QCOMPARE(model.language(),					languages->entryNameForLocale(QLocale(QLocale::German)));
	QCOMPARE(model.importLocale().language(),	QLocale::German);
}

///Text the chosen locale does not take for a number stays text, also when the locale of the interface would read it,
///and the preview shows exactly that: it reads numbers the way the import will (CSVImportColumn::valueLookup)
void TestCsvPreviewModel::testChosenLocaleIsNotOverruledByTheInterface()
{
	ColumnUtils::setExtraStringToNumber(QColumnUtils::stringToDoubleFor(QLocale(QLocale::English, QLocale::UnitedStates)), nullptr); //An interface reading "1,234.56" just fine
	auto backToTheInterface = qScopeGuard([]{ LanguageModel::lang()->setDefaultLocaleFromCurrent(); });

	CsvPreviewModel model;

	model.preparePreview("Col1\n1,234.56\n1.234,56", ';');
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::German)));

	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"1,234.56\""));
	QCOMPARE(model.data(model.index(2, 0), Qt::DisplayRole).toString(), QString("1234.56"));
	QVERIFY (model.parseExample().contains("1,234.56  \u2192  text"));
}

///Some names in the complete list stand for a single territory: "español de México" is es_MX, where a comma groups thousands,
///not es_ES where it is the decimal point. Picking another territory afterwards gives that territory, under whatever name it goes by there.
void TestCsvPreviewModel::testRegionalLanguageNames()
{
	CsvPreviewModel model;

	model.preparePreview("Col1\n1,234", ';');
	model.setMoreLanguages(true);

	const QLocale mexico(QLocale::Spanish, QLocale::Mexico),
				  spain( QLocale::Spanish, QLocale::Spain);

	model.setLanguage(mexico.nativeLanguageName());

	QCOMPARE(model.importLocale(),	mexico);
	QCOMPARE(model.language(),		mexico.nativeLanguageName());
	QCOMPARE(model.territory(),		mexico.nativeTerritoryName());
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("1234"));

	model.setTerritory(spain.nativeTerritoryName());

	QCOMPARE(model.importLocale(),	spain);
	QCOMPARE(model.language(),		spain.nativeLanguageName());
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("1.234"));
}

///The example tells what the picked locale makes of a few numbers, written the way the interface writes numbers like the table above it,
///but without thousand separators: a German reader can take "86,298" and "86298" one way only, not so "86.298" or "86.298,0".
void TestCsvPreviewModel::testParseExampleIsWrittenLikeTheInterface()
{
	QColumnUtils::setCallbacksAndDefaultLocale(QLocale(QLocale::German, QLocale::Germany), true);
	auto backToTheInterface = qScopeGuard([]{ LanguageModel::lang()->setDefaultLocaleFromCurrent(); });

	CsvPreviewModel model;

	model.preparePreview("Col1\n86.298", ';');

	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::English)));
	QVERIFY2(model.parseExample().contains("86.298  \u2192  86,298"),		qPrintable(model.parseExample()));
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(),	QString("86,298")); //What the table shows

	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::German)));
	QVERIFY2(model.parseExample().contains("86.298  \u2192  86298"),		qPrintable(model.parseExample()));
	QVERIFY2(model.parseExample().contains("1.234,56  \u2192  1234,56"),	qPrintable(model.parseExample()));
}

///Every combination of an interface in English, German or French, with and without thousand separators, and a file picked to be written in English, German or French
void TestCsvPreviewModel::testNumbersInEveryLanguage_data()
{
	QTest::addColumn<QLocale>(	"interface");
	QTest::addColumn<bool>(		"thousandSeparators");
	QTest::addColumn<QLocale>(	"file");

	for(const QLocale & interface : NumbersInLocales::locales())
		for(bool thousandSeparators : { false, true })
			for(const QLocale & file : NumbersInLocales::locales())
				QTest::addRow("%s interface%s, %s file", qPrintable(QLocale::languageToString(interface.language())), thousandSeparators ? " with thousand separators" : "", qPrintable(QLocale::languageToString(file.language())))
					<< interface << thousandSeparators << file;
}

///The preview reads every number in the language picked for the file, exactly like the import will (see TestAll::testCsvImportNumbers),
///and shows it the way the interface does, whichever combination of the two it is. What is no number is shown between quotes, as text.
void TestCsvPreviewModel::testNumbersInEveryLanguage()
{
	QFETCH(QLocale,	interface);
	QFETCH(bool,	thousandSeparators);
	QFETCH(QLocale,	file);

	QColumnUtils::setCallbacksAndDefaultLocale(interface, thousandSeparators);
	auto backToTheInterface = qScopeGuard([]{ LanguageModel::lang()->setDefaultLocaleFromCurrent(); });

	const std::vector<NumbersInLocales::Sample> & samples = NumbersInLocales::samples();

	QString csv = "sample";
	for(const NumbersInLocales::Sample & sample : samples)
		csv += "\n" + QString::fromUtf8(sample.written);

	CsvPreviewModel model;

	model.preparePreview(csv, ';');

	const QString language = LanguageModel::lang()->entryNameForLocale(file);
	QVERIFY2(!language.isEmpty(), qPrintable("JASP speaks no " + QLocale::languageToString(file.language())));

	model.setLanguage(language);
	QCOMPARE(model.importLocale().language(), file.language());

	QStringList misread;

	for(size_t i=0; i<samples.size(); i++)
	{
		const QString	written		= QString::fromUtf8(samples[i].written);
		const double	number		= samples[i].readIn(file);
		const QString	shouldShow	= std::isnan(number) ? "\"" + written + "\"" : NumbersInLocales::shownIn(interface, number, thousandSeparators),
						shows		= model.data(model.index(int(i) + 1, 0), Qt::DisplayRole).toString();

		if(shows != shouldShow)
			misread.push_back(QString("\"%1\" should show as %2, but shows as %3").arg(written, shouldShow, shows));
	}

	QVERIFY2(misread.isEmpty(), qPrintable("\n" + misread.join("\n")));
}

///The preview detects what every column is, with the same functions the import will read it with (ColumnUtils::getDateValue /
///getCurrencyValue, numbers in the locale picked for the file): every value an ISO date makes the column a date, a time part in
///any of them a datetime, every value an amount with a currency sign makes it currency with the code of the most common sign.
///Anything else stays unknown, for the import to sniff like it always did.
void TestCsvPreviewModel::testColumnTypesAreDetected()
{
	CsvPreviewModel model;

	model.preparePreview(	"When;Stamp;Amount;Plain;Text\n"
							"2024-01-15;2024-01-15T10:30:00;€ 1234.56;42;hello\n"
							"2023-12-31;2023-12-31T23:59:59;€1,234.56;3.5;world\n"
							"2020-02-29;2020-02-29T00:00:00;€9.99;1000;jasp\n", ';');

	//The amounts are written the English way, so detection has to read them in the locale picked for the file
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::English)));

	QCOMPARE(model.columnCount(), 5);

	QCOMPARE(model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::date));
	QCOMPARE(model.data(model.index(0, 1), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::datetime));
	QCOMPARE(model.data(model.index(0, 2), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::currency));
	QCOMPARE(model.data(model.index(0, 2), CsvPreviewModel::ColumnTypeFriendlyRole).toString(),	QString("Currency"));
	QVERIFY(model.data(model.index(0, 2), CsvPreviewModel::ColumnTypeIconRole).toString().endsWith("variable-currency.svg"));
	QVERIFY(!model.data(model.index(0, 2), CsvPreviewModel::ColumnTypeOverriddenRole).toBool());

	//Plain numbers and text are sniffed by the import, nothing is decided for them
	QCOMPARE(model.data(model.index(0, 3), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::unknown));
	QCOMPARE(model.data(model.index(0, 4), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::unknown));
	QCOMPARE(model.data(model.index(0, 3), CsvPreviewModel::ColumnTypeFriendlyRole).toString(),	QString());

	//A data cell has no type of its own
	QCOMPARE(model.data(model.index(1, 0), CsvPreviewModel::ColumnTypeRole), QVariant());

	//A value that is no date and no amount keeps the column undecided: mixed columns are sniffed
	CsvPreviewModel mixed;
	mixed.preparePreview("Maybe\n2024-01-15\n€5\n", ';');
	QCOMPARE(mixed.data(mixed.index(0, 0), CsvPreviewModel::ColumnTypeRole).toInt(),	int(columnType::unknown));

	//Closing the dialog hands the decisions to the importer, indexed by column position
	model.setVisible(false);

	const QVariantList handedOver = DesktopCommunicator::singleton()->knownCsvColumnTypes().toList();
	QCOMPARE(handedOver.size(), 5);
	QCOMPARE(handedOver[0].toMap()["type"].toInt(),		int(columnType::date));
	QCOMPARE(handedOver[1].toMap()["type"].toInt(),		int(columnType::datetime));
	QCOMPARE(handedOver[2].toMap()["type"].toInt(),		int(columnType::currency));
	QCOMPARE(handedOver[2].toMap()["code"].toString(),	QString("EUR"));
	QVERIFY (handedOver[3].toMap().isEmpty());
	QVERIFY (handedOver[4].toMap().isEmpty());

	DesktopCommunicator::singleton()->setKnownCsvColumnTypes(QVariant());
}

///Clicking the type of a column cycles through currency, date, datetime, scale, nominal and back to automatic (what the
///data looks like), the pick survives a re-parse of the file (another locale does not change the columns) and a new file
///drops it again.
void TestCsvPreviewModel::testColumnTypeClickCyclesThroughTheTypes()
{
	CsvPreviewModel model;

	model.preparePreview("Money;Day\n€5;2024-01-15\n€6;2024-01-16\n", ';');
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::English)));

	//Fresh index every time: the model resets underneath (preparePreview, setLanguage) and would leave one stale
	auto moneyType = [&model]{ return model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeRole).toInt(); };
	auto moneyIsOverridden = [&model]{ return model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeOverriddenRole).toBool(); };

	//Detected from the data first, so not overridden
	QCOMPARE(moneyType(), int(columnType::currency));
	QVERIFY(!moneyIsOverridden());

	//Clicking cycles: currency -> date -> datetime -> scale -> nominal -> automatic (= the detected currency again)
	model.cycleColumnType(0);
	QCOMPARE(moneyType(), int(columnType::date));
	QVERIFY(moneyIsOverridden());

	model.cycleColumnType(0);
	QCOMPARE(moneyType(), int(columnType::datetime));

	model.cycleColumnType(0);
	QCOMPARE(moneyType(), int(columnType::scale));

	model.cycleColumnType(0);
	QCOMPARE(moneyType(), int(columnType::nominal));

	model.cycleColumnType(0);
	QCOMPARE(moneyType(), int(columnType::currency));	//automatic: what the data looks like
	QVERIFY(!moneyIsOverridden());

	//A pick survives the locale changing (which re-reads and re-detects the file), a new file starts without it
	model.cycleColumnType(0);	//date
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::German)));
	QCOMPARE(moneyType(), int(columnType::date));

	model.preparePreview("A;B\n1;2\n", ',');
	QCOMPARE(moneyType(), int(columnType::unknown));
}

///The model side of the reported "cells render empty" regression: data() must serve the cell text
///through Qt::DisplayRole for every cell exactly like before the type-detection rework, and the
///per-column type roles for the header row. This pins the model contract the QML delegate binds to.
void TestCsvPreviewModel::testDisplayRoleAndTypeRolesStillServeTheDelegate()
{
	CsvPreviewModel model;

	model.preparePreview("When;Amount\n2024-01-15;€5\n", ';');
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::English)));

	QCOMPARE(model.rowCount(), 2);
	QCOMPARE(model.columnCount(), 2);

	//Every cell, through the role the delegates' text binding uses indirectly (modelData used to
	//be an alias for it while the model had one role)
	QCOMPARE(model.data(model.index(0, 0), Qt::DisplayRole).toString(), QString("When"));
	QCOMPARE(model.data(model.index(0, 1), Qt::DisplayRole).toString(), QString("Amount"));
	QCOMPARE(model.data(model.index(1, 0), Qt::DisplayRole).toString(), QString("\"2024-01-15\""));	//not a number: shown between quotes
	QCOMPARE(model.data(model.index(1, 1), Qt::DisplayRole).toString(), QString("\"€5\""));

	//The roleNames the delegate context needs, including the four new per-column ones
	const QHash<int, QByteArray> roles = model.roleNames();
	QCOMPARE(roles[Qt::DisplayRole],								QByteArray("display"));
	QCOMPARE(roles[CsvPreviewModel::ColumnTypeRole],				QByteArray("columnType"));
	QCOMPARE(roles[CsvPreviewModel::ColumnTypeFriendlyRole],		QByteArray("columnTypeName"));
	QCOMPARE(roles[CsvPreviewModel::ColumnTypeIconRole],			QByteArray("columnTypeIcon"));
	QCOMPARE(roles[CsvPreviewModel::ColumnTypeOverriddenRole],		QByteArray("columnTypeOverridden"));

	//And the type roles for the header cells (row 0), as the type chip reads them
	QCOMPARE(model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeRole).toInt(),			int(columnType::date));
	QCOMPARE(model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeFriendlyRole).toString(),	QString("Date"));
	QVERIFY(model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeIconRole).toString().endsWith("variable-date.svg"));
	QCOMPARE(model.data(model.index(0, 0), CsvPreviewModel::ColumnTypeOverriddenRole).toBool(), false);
	QCOMPARE(model.data(model.index(0, 1), CsvPreviewModel::ColumnTypeFriendlyRole).toString(),	QString("Currency"));

	//Data cells have no type of their own, but the ones the chip reads stay defined (empty string)
	QCOMPARE(model.data(model.index(1, 0), CsvPreviewModel::ColumnTypeFriendlyRole).toString(),	QString());
	QCOMPARE(model.data(model.index(1, 0), CsvPreviewModel::ColumnTypeOverriddenRole),			QVariant());
}

///Loads a tiny QML tree whose delegates are created through the same QQmlDelegateModel machinery
///a TableView delegate of CsvPreview.qml goes through, without needing a window: the delegates
///exist immediately, so their text property can be read straight away.
struct QmlCellTree
{
	std::unique_ptr<QQmlEngine> engine;	//declared first: the tree's contexts must not outlive it
	std::unique_ptr<QObject>	root;
};

static QmlCellTree loadQmlCellDelegates(const CsvPreviewModel & model, const QString & qml, QString & errors)
{
	QmlCellTree tree;
	tree.engine = std::make_unique<QQmlEngine>();
	tree.engine->rootContext()->setContextProperty("csvPreviewModel", const_cast<CsvPreviewModel *>(&model));

	QQmlComponent component(tree.engine.get());
	component.setData(qml.toUtf8(), QUrl("qrc:/tst_csvpreviewdelegate.qml"));

	tree.root.reset(component.create());

	if(!tree.root)
	{
		for(const QQmlError & error : component.errors())
			errors += error.toString() + "\n";
		if(errors.isEmpty())
			errors = QString("status %1, isNull %2, isLoading %3, isReady %4, isError %5, no errors reported but create() returned null")
					.arg(int(component.status())).arg(component.isNull()).arg(component.isLoading()).arg(component.isReady()).arg(component.isError());
	}

	return tree;
}

///REGRESSION (fixed here): CsvPreview.qml bound the cell text with `text: modelData`, which held
///the cell's text while CsvPreviewModel exposed exactly one role ("display"). The type-detection
///rework added four roles, and Qt 6 then no longer aliases modelData to the display value
///(QQmlDMAbstractItemModelData::modelData(): with several roles it returns the item itself when
///structured model data is used - which old-style delegates explicitly disable - and undefined
///otherwise, warning "Unable to assign [undefined] to QString"). Every cell therefore rendered
///empty. The fix binds the display role (`model.display`) in CsvPreview.qml; this test pins that
///delegates bound exactly like the fixed delegate get the cell text through the same
///QQmlDelegateModel machinery, and the second Instantiator is the bare-role (`display`) witness
///that the model data itself is fine (see testDisplayRoleAndTypeRolesStillServeTheDelegate).
///Note: the repro originally bound `text: modelData` here too, which pins the trap instead of the
///fix - with several roles that binding cannot serve the text in any Qt 6 version.
void TestCsvPreviewModel::testQmlDelegateCellTextViaModelData()
{
	CsvPreviewModel model;

	model.preparePreview("Col1,Col2\n1,2\n3,4\n", ',');

	QString errors;
	QmlCellTree tree = loadQmlCellDelegates(model,
		"import QtQuick\n"
		"import QtQml.Models\n"
		"Column {\n"
		"	width: 400; height: 300\n"
		"	Instantiator {\n"
		"		model: csvPreviewModel\n"
		"		delegate: Text { objectName: \"cell\" + index; text: model.display }\n"
		"	}\n"
		"	Instantiator {\n"
		"		model: csvPreviewModel\n"
		"		delegate: Text { objectName: \"roleText\" + index; text: display }\n"
		"	}\n"
		"}\n", errors);
	QVERIFY2(tree.root, qPrintable("QML did not load: " + errors));

	//The Instantiator walks the model row by row (column 0): one delegate per row.
	QStringList expected = { "Col1", "1", "3" };

	const QList<QQuickItem *> modelDataCells = tree.root->findChildren<QQuickItem *>(QRegularExpression("^cell\\d+$"));

	if(modelDataCells.size() != expected.size())
	{
		QStringList found;
		for(QObject * item : tree.root->findChildren<QObject *>())
			found.push_back(item->objectName() + " (" + item->metaObject()->className() + ", text=" + item->property("text").toString() + ")");
		qWarning() << "delegates found:" << found;
	}

	QCOMPARE(modelDataCells.size(), expected.size());

	QStringList misbound;

	for(int i = 0; i < modelDataCells.size(); i++)
	{
		const QString shown = modelDataCells[i]->property("text").toString();

		if(shown != expected[i])
			misbound.push_back(QString("delegate %1 (objectName \"%2\") shows \"%3\" instead of \"%4\"")
										.arg(i).arg(modelDataCells[i]->objectName(), shown, expected[i]));
	}

	//The very same cell text through the display role, as a witness that the model data is fine
	const QList<QQuickItem *> roleTextCells = tree.root->findChildren<QQuickItem *>(QRegularExpression("^roleText\\d+$"));
	QCOMPARE(roleTextCells.size(), expected.size());

	for(int i = 0; i < roleTextCells.size(); i++)
		QCOMPARE(roleTextCells[i]->property("text").toString(), expected[i]);

	QVERIFY2(misbound.isEmpty(), qPrintable("the model.display binding (as CsvPreview.qml now binds it) serves the wrong text:\n" + misbound.join("\n")));
}

///The type chip under a header cell reads model.columnTypeName / columnTypeIcon /
///columnTypeOverridden: those roles must resolve in a delegate context (they do, per the model
///tests above - this pins it through the same machinery the real delegate uses).
void TestCsvPreviewModel::testQmlDelegateTypeChipRolesResolve()
{
	CsvPreviewModel model;

	model.preparePreview("When;Amount\n2024-01-15;€5\n", ';');
	model.setLanguage(LanguageModel::lang()->entryNameForLocale(QLocale(QLocale::English)));

	QString errors;
	QmlCellTree tree = loadQmlCellDelegates(model,
		"import QtQuick\n"
		"import QtQml.Models\n"
		"Column {\n"
		"	width: 400; height: 300\n"
		"	Instantiator {\n"
		"		model: csvPreviewModel\n"
		"		delegate: Text {\n"
		"			objectName: \"chip\" + index\n"
		"			property string friendly:		model.columnTypeName\n"
		"			property string icon:			model.columnTypeIcon\n"
		"			property var overriddenRaw:	model.columnTypeOverridden\n"
		"		}\n"
		"	}\n"
		"}\n", errors);
	QVERIFY2(tree.root, qPrintable("QML did not load: " + errors));

	const QList<QQuickItem *> chips = tree.root->findChildren<QQuickItem *>(QRegularExpression("^chip\\d+$"));
	QCOMPARE(chips.size(), 2); //one per row: the header cell and one data cell

	//The header cell carries the detected type; the data cell gets "" for the string-reading roles
	//so the chip's `!== ""` check does not turn undefined
	QCOMPARE(chips[0]->property("friendly").toString(),	QString("Date"));
	QVERIFY (chips[0]->property("icon").toString().endsWith("variable-date.svg"));
	QCOMPARE(chips[0]->property("overriddenRaw"),		QVariant(false));

	QCOMPARE(chips[1]->property("friendly").toString(),	QString());
}

QTEST_MAIN(TestCsvPreviewModel)
