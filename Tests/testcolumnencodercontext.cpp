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

#include "testcolumnencodercontext.h"

#include "columnencodercontext.h"

#include <QtTest>

#include <functional>
#include <initializer_list>
#include <stdexcept>

namespace
{
constexpr const char * ExtraOptionsPrefix = "JaspExtraOptions_";

ColumnEncoder::colTypeMap emptyNames()
{
	return ColumnEncoder::colTypeMap();
}

ColumnEncoder::colTypeMap names(std::initializer_list<std::pair<std::string, columnType>> values)
{
	ColumnEncoder::colTypeMap result;
	for(const auto & value : values)
		result[value.first] = value.second;
	return result;
}

ColumnEncoderContext context(ColumnEncoder::colTypeMap columns, ColumnEncoder::colTypeMap extra)
{
	return ColumnEncoderContext(columns, extra);
}

std::string contextJson(const ColumnEncoderContext & encoderContext)
{
	return encoderContext.toJson().toStyledString();
}

void activateContext(const ColumnEncoderContext & encoderContext, ColumnEncoder & extraEncoder)
{
	ColumnEncoder::columnEncoder()->setCurrentNames(encoderContext.columns());
	extraEncoder.setCurrentNames(encoderContext.extra());
}

// v2 replay is decode-only (the captured namespace lands in the global table for the scope's
// duration), so payload tokens are minted as pure strings - exactly the token shape the replay
// block writes - instead of the v1 "swap the live encoder, then encode" dance.
std::string encodeColumn(const ColumnEncoderContext & encoderContext, ColumnEncoder & /*extraEncoder*/, const std::string & column)
{
	const std::string prefix = encoderContext.prefix().empty() ? ColumnEncoder::columnEncoder()->encodePrefix() : encoderContext.prefix();
	const std::string token	 = ColumnEncoder::tokenForNameInNames(encoderContext.columns(), column, prefix);

	Q_ASSERT_X(!token.empty(), "encodeColumn", "test context must contain the column it encodes");
	return token;
}

std::string encodeExtra(const ColumnEncoderContext & encoderContext, ColumnEncoder & extraEncoder, const std::string & value)
{
	const std::string token = ColumnEncoder::tokenForNameInNames(encoderContext.extra(), value, extraEncoder.encodePrefix());

	Q_ASSERT_X(!token.empty(), "encodeExtra", "test context must contain the extra value it encodes");
	return token;
}

std::string payloadJson(const ColumnEncoderContext & encoderContext, ColumnEncoder & extraEncoder,
						const std::string & firstColumn,
						const std::string & secondColumn,
						const std::string & extraValue)
{
	const std::string encodedFirstColumn = encodeColumn(encoderContext, extraEncoder, firstColumn);
	const std::string encodedSecondColumn = encodeColumn(encoderContext, extraEncoder, secondColumn);
	const std::string encodedExtraValue = encodeExtra(encoderContext, extraEncoder, extraValue);

	Json::Value payload(Json::objectValue);
	payload[encodedFirstColumn] = encodedExtraValue;
	payload[encodedExtraValue] = encodedFirstColumn;
	payload["nested"][0] = encodedSecondColumn;
	payload["nested"][1]["label"] = std::string("label:") + encodedExtraValue;
	payload["nested"][1]["formula"] = encodedFirstColumn + " + " + encodedSecondColumn;
	return payload.toStyledString();
}

Json::Value decodePayload(const std::string & payload, const std::string & encoderContextJson, ColumnEncoder & extraEncoder)
{
	return decodeColumnJson(payload.c_str(), encoderContextJson.c_str(), extraEncoder);
}

void verifyDecodedPayload(const Json::Value & decoded,
						  const std::string & firstColumn,
						  const std::string & secondColumn,
						  const std::string & extraValue)
{
	QVERIFY2(decoded.isObject(), "Decoded payload should be a JSON object.");
	QVERIFY2(decoded.isMember(firstColumn), "Encoded object member name was not decoded with the expected dataset column context.");
	QVERIFY2(decoded.isMember(extraValue), "Encoded extra-option member name was not decoded with the expected extra-option context.");
	QCOMPARE(QString::fromStdString(decoded[firstColumn].asString()), QString::fromStdString(extraValue));
	QCOMPARE(QString::fromStdString(decoded[extraValue].asString()), QString::fromStdString(firstColumn));
	QCOMPARE(QString::fromStdString(decoded["nested"][0].asString()), QString::fromStdString(secondColumn));
	QCOMPARE(QString::fromStdString(decoded["nested"][1]["label"].asString()), QString::fromStdString("label:" + extraValue));
	QCOMPARE(QString::fromStdString(decoded["nested"][1]["formula"].asString()), QString::fromStdString(firstColumn + " + " + secondColumn));
}

std::string captureError(const std::function<void()> & function)
{
	try
	{
		function();
	}
	catch(const std::exception & exception)
	{
		return exception.what();
	}

	return "";
}

// The two datasets carry the same raw column name ("Score"); the per-dataset encoder prefixes
// (dataset id embedded, as the real per-filter views mint them) make their encoded names differ.
void makeTwoDataSets(ColumnEncoder & one, ColumnEncoder & two)
{
	one.setCurrentNames(names({{"Score", columnType::scale}, {"Group", columnType::nominal}}));
	two.setCurrentNames(names({{"Score", columnType::scale}, {"Response", columnType::nominal}}));
}

Json::Value parseJsonOrFail(const std::string & text)
{
	Json::Value			value;
	Json::Reader		reader;
	if(!reader.parse(text, value))
		throw std::runtime_error("Test fixture is not valid JSON: " + reader.getFormattedErrorMessages());
	return value;
}

//The saved (analyses.json) shape of options: term options as {value, types}, also nested in rows.
Json::Value savedOptionsWithTerms()
{
	return parseJsonOrFail(R"({
		".meta":		{ "variables": { "shouldEncode": true }, "modelTerms": { "shouldEncode": true } },
		"variables":	{ "types": ["scale", "nominal"], "value": ["x", "y"] },
		"split":		{ "types": [], "value": "" },
		"modelTerms":	{ "optionKey": "components", "types": ["scale", "nominal"], "value": [ { "components": ["x"] }, { "components": ["y"] } ] },
		"syntax":		{ "optionKey": "value", "types": ["scale"], "value": ["x"], "model": "x ~ 1", "columns": ["x"] },
		"rows":			[ { "name": "first", "coefficientAlpha": { "types": [], "value": "" } }, { "name": "second", "coefficientAlpha": { "types": ["scale"], "value": "x" } } ],
		"nested":		{ "splitBy": { "types": ["nominal"], "value": "group" } },
		"checked":		true
	})");
}

Json::Value twoDataSetOptions()
{
	Json::Value options(Json::objectValue);

	options["dependent"]	= Json::Value(Json::objectValue);
	options["dependent"]["value"]	= Json::Value(Json::arrayValue);
	options["dependent"]["value"].append("Score");
	options["dependent"]["types"]	= Json::Value(Json::arrayValue);
	options["dependent"]["types"].append("scale");

	options["covariate"]	= Json::Value(Json::objectValue);
	options["covariate"]["value"]	= Json::Value(Json::arrayValue);
	options["covariate"]["value"].append("Score");
	options["covariate"]["types"]	= Json::Value(Json::arrayValue);
	options["covariate"]["types"].append("scale");

	options[".meta"]				= Json::Value(Json::objectValue);
	options[".meta"]["dependent"]	= Json::Value(Json::objectValue);
	options[".meta"]["dependent"]["shouldEncode"]	= true;
	options[".meta"]["dependent"]["dataSetId"]		= 1;
	options[".meta"]["dependent"]["filterId"]		= 11;
	options[".meta"]["covariate"]	= Json::Value(Json::objectValue);
	options[".meta"]["covariate"]["shouldEncode"]	= true;
	options[".meta"]["covariate"]["dataSetId"]		= 2;
	options[".meta"]["covariate"]["filterId"]		= 22;

	return options;
}
}

void TestColumnEncoderContext::init()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(emptyNames());
}

void TestColumnEncoderContext::cleanup()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(emptyNames());
	ColumnEncoder::resetForTests();		//forget every block left behind by the Phase-1 view tests
}

void TestColumnEncoderContext::scopedContextsDecodeInterleavedAndRestoreLiveState()
{
	ColumnEncoder extraEncoder(ExtraOptionsPrefix);

	const ColumnEncoderContext liveContext = context(
		names({{"live group", columnType::nominal}, {"live score", columnType::scale}}),
		names({{"live factor A", columnType::unknown}, {"live factor B", columnType::unknown}})
	);

	activateContext(liveContext, extraEncoder);

	const std::string livePayload = payloadJson(liveContext, extraEncoder, "live group", "live score", "live factor A");

	const ColumnEncoderContext firstArchiveContext = context(
		names({{"archive A group", columnType::nominal}, {"archive A score", columnType::scale}}),
		names({{"archive A level", columnType::unknown}})
	);
	const ColumnEncoderContext secondArchiveContext = context(
		names({{"archive B group", columnType::ordinal}, {"archive B score", columnType::scale}}),
		names({{"archive B level", columnType::unknown}})
	);
	const ColumnEncoderContext thirdArchiveContext = context(
		names({{"archive C group", columnType::nominal}, {"archive C score", columnType::scale}}),
		names({{"archive C level", columnType::unknown}})
	);

	const std::string firstArchivePayload = payloadJson(firstArchiveContext, extraEncoder, "archive A group", "archive A score", "archive A level");
	const std::string secondArchivePayload = payloadJson(secondArchiveContext, extraEncoder, "archive B group", "archive B score", "archive B level");
	const std::string thirdArchivePayload = payloadJson(thirdArchiveContext, extraEncoder, "archive C group", "archive C score", "archive C level");

	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor A");

	verifyDecodedPayload(decodePayload(firstArchivePayload, contextJson(firstArchiveContext), extraEncoder), "archive A group", "archive A score", "archive A level");
	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor A");

	verifyDecodedPayload(decodePayload(secondArchivePayload, contextJson(secondArchiveContext), extraEncoder), "archive B group", "archive B score", "archive B level");
	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor A");

	verifyDecodedPayload(decodePayload(thirdArchivePayload, contextJson(thirdArchiveContext), extraEncoder), "archive C group", "archive C score", "archive C level");
	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor A");

	verifyDecodedPayload(decodePayload(firstArchivePayload, contextJson(firstArchiveContext), extraEncoder), "archive A group", "archive A score", "archive A level");
	verifyDecodedPayload(decodePayload(thirdArchivePayload, contextJson(thirdArchiveContext), extraEncoder), "archive C group", "archive C score", "archive C level");
	verifyDecodedPayload(decodePayload(secondArchivePayload, contextJson(secondArchiveContext), extraEncoder), "archive B group", "archive B score", "archive B level");

	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor A");
	QVERIFY2(ColumnEncoder::columnEncoder()->currentNames() == liveContext.columns(), "Dataset column context was not restored after scoped decodes.");
	QVERIFY2(extraEncoder.currentNames() == liveContext.extra(), "Extra-option context was not restored after scoped decodes.");
}

void TestColumnEncoderContext::malformedContextDoesNotMutateLiveState()
{
	ColumnEncoder extraEncoder(ExtraOptionsPrefix);

	const ColumnEncoderContext liveContext = context(
		names({{"live group", columnType::nominal}, {"live score", columnType::scale}}),
		names({{"live factor", columnType::unknown}})
	);

	activateContext(liveContext, extraEncoder);

	const std::string livePayload = payloadJson(liveContext, extraEncoder, "live group", "live score", "live factor");

	const std::string parseError = captureError([&]()
	{
		decodePayload(livePayload, "{not-json", extraEncoder);
	});
	const std::string parseErrorMessage = "Unexpected parse error: " + parseError;
	QVERIFY2(parseError.find("Could not parse column encoder context JSON.") != std::string::npos,
			 parseErrorMessage.c_str());
	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor");

	const std::string schemaError = captureError([&]()
	{
		decodePayload(livePayload, "{\"version\":1,\"columns\":{},\"extra\":[]}", extraEncoder);
	});
	const std::string schemaErrorMessage = "Unexpected schema error: " + schemaError;
	QVERIFY2(schemaError.find("Column encoder context field 'columns' must be an array.") != std::string::npos,
			 schemaErrorMessage.c_str());
	verifyDecodedPayload(decodePayload(livePayload, "", extraEncoder), "live group", "live score", "live factor");

	// v2: an unsupported version is rejected ... before anything touches the table.
	const std::string versionError = captureError([&]()
	{
		decodePayload(livePayload, "{\"version\":3,\"columns\":[],\"extra\":[]}", extraEncoder);
	});
	const std::string versionErrorMessage = "Unexpected version error: " + versionError;
	QVERIFY2(versionError.find("Unsupported column encoder context version.") != std::string::npos,
			 versionErrorMessage.c_str());

	// ... and a syntactically fine context with malformed entries likewise (nothing half-written).
	const std::string entryError = captureError([&]()
	{
		decodePayload(livePayload, "{\"version\":2,\"columns\":[{\"name\":42,\"type\":\"scale\"}],\"extra\":[]}", extraEncoder);
	});
	const std::string entryErrorMessage = "Unexpected entry error: " + entryError;
	QVERIFY2(entryError.find("must contain objects with string 'name' and 'type' fields.") != std::string::npos,
			 entryErrorMessage.c_str());

	QVERIFY2(ColumnEncoder::columnEncoder()->currentNames() == liveContext.columns(), "Dataset column context changed after malformed context errors.");
	QVERIFY2(extraEncoder.currentNames() == liveContext.extra(), "Extra-option context changed after malformed context errors.");

	// v2 pin: the live TABLE entries survived every malformed replay untouched (v1 corrupted
	// nothing either, but only because it restored by reminting - v2 never writes on a throw).
	QCOMPARE(ColumnEncoder::decode(encodeColumn(liveContext, extraEncoder, "live score")), std::string("live score"));
	QCOMPARE(ColumnEncoder::decode(encodeExtra(liveContext, extraEncoder, "live factor")), std::string("live factor"));
}

void TestColumnEncoderContext::replayNeverMutatesLiveEncodersAndNestsExactly()
{
	//The v2 contract: replaying a captured context registers a scoped block of
	//the global decode table and undoes it on exit - the live canonical mint, its filter views
	//and the extras encoder are NEVER mutated (v1 swapped the current encoder's names, which
	//after Phase 1 funnels straight into a live dataset's mint). Nesting restores exactly, and
	//replays that collide with a live namespace (extras, or the same archive slot twice) put the
	//displaced entries back rather than erasing them.
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	const ColumnEncoder::colTypeMap liveColumns = names({{"Group", columnType::nominal}, {"Score", columnType::scale}});
	canonical->setCurrentNames(liveColumns);

	ColumnEncoder * liveView = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");
	const std::string liveToken = liveView->encode("Score");

	ColumnEncoder extras(ExtraOptionsPrefix);
	extras.setCurrentNames(names({{"live level", columnType::unknown}}));
	const std::string liveExtraToken = extras.encode("live level");			//JaspExtraOptions_0_Encoded

	//An archived namespace: its own host-filter prefix, different columns, and an extras snapshot
	//that deliberately collides with the live extras block on index 0.
	const ColumnEncoderContext archived(
		names({{"Old Score", columnType::scale}}),
		names({{"archived level", columnType::unknown}}),
		"JASPColumn_D2_F21_");

	const std::string archivedToken		= ColumnEncoder::tokenForNameInNames(archived.columns(),	"Old Score",		archived.prefix());
	const std::string archivedExtra		= ColumnEncoder::tokenForNameInNames(archived.extra(),		"archived level",	ExtraOptionsPrefix);

	QCOMPARE(liveExtraToken, archivedExtra);	//same token string, one shared extras namespace)
	QCOMPARE(ColumnEncoder::decode(liveToken), std::string("Score"));
	QCOMPARE(ColumnEncoder::decode(archivedToken), archivedToken);				//archive not live: raw
	QCOMPARE(ColumnEncoder::decode(archivedExtra), std::string("live level"));	//before the replay, live extras answers

	{
		ScopedColumnEncoderContext scope(archived, extras);

		QCOMPARE(ColumnEncoder::decode(archivedToken), std::string("Old Score"));
		QCOMPARE(ColumnEncoder::decode(archivedExtra), std::string("archived level"));	//replay displaces the colliding entry
		QCOMPARE(ColumnEncoder::decode(liveToken), std::string("Score"));				//other live namespaces keep decoding (superset)

		//The whole point vs v1: entering the scope mutated nothing live:
		QVERIFY2(canonical->currentNames() == liveColumns,	"replay must not touch the live canonical mint");
		QCOMPARE(liveView->encode("Score"), liveToken);		//the live view still mints the very same token
		QCOMPARE(extras.currentNames().size(), size_t(1));	//live extras untouched

		//Nesting over the same namespace: another archive of the same slot (colliding prefix AND
		//colliding index 0) must layer over the outer replay and undo back to it, not to nothing:
		{
			const ColumnEncoderContext archived2(names({{"Newer Score", columnType::scale}}), ColumnEncoder::colTypeMap(), "JASPColumn_D2_F21_");
			const std::string archived2Token = ColumnEncoder::tokenForNameInNames(archived2.columns(), "Newer Score", archived2.prefix());

			QCOMPARE(archived2Token, archivedToken);	//same slot, same index: a pure overwrite test

			ScopedColumnEncoderContext inner(archived2, extras);

			QCOMPARE(ColumnEncoder::decode(archivedToken), std::string("Newer Score"));	//inner wins
			QCOMPARE(ColumnEncoder::decode(liveExtraToken), std::string("archived level"));	//inner extra is empty: outer still in effect
		}

		QCOMPARE(ColumnEncoder::decode(archivedToken), std::string("Old Score"));	//outer restored by the undo log
		QCOMPARE(ColumnEncoder::decode(archivedExtra), std::string("archived level"));
	}

	//Exit: the archive namespaces go raw again, every live encoder and table entry is exactly
	//what it was before the replay:
	QCOMPARE(ColumnEncoder::decode(archivedToken), archivedToken);
	QCOMPARE(ColumnEncoder::decode(liveExtraToken), std::string("live level"));
	QCOMPARE(ColumnEncoder::decode(liveToken), std::string("Score"));
	QVERIFY2(canonical->currentNames() == liveColumns,		"live canonical still untouched after the replay");
	QCOMPARE(liveView->encode("Score"), liveToken);
	QCOMPARE(extras.currentNames().size(), size_t(1));

	delete liveView;
	delete canonical;
}

void TestColumnEncoderContext::currentEncoderReTargetsOnSwitchAndClearsOnDestruction()
{
	ColumnEncoder * defaultEncoder = ColumnEncoder::columnEncoder();
	QVERIFY(defaultEncoder != nullptr);

	ColumnEncoder first("firstGroup_");
	ColumnEncoder second("secondGroup_");

	first .setCurrentNames(names({{"first score",	columnType::scale}}));
	second.setCurrentNames(names({{"second score",	columnType::scale}}));

	//The indirection must follow whichever encoder is marked "current" (the multi-dataset path
	//points it at the shown dataset's encoder on setShownDataSet / provideAndUpdateDataSet).
	ColumnEncoder::setCurrentEncoder(&first);
	QCOMPARE(ColumnEncoder::currentEncoder(), &first);
	QVERIFY2(ColumnEncoder::isColumnName("first score"),		"Current encoder (first) should know 'first score'.");
	QVERIFY2(!ColumnEncoder::isColumnName("second score"),	"Non-current encoder's column must not be seen.");

	ColumnEncoder::setCurrentEncoder(&second);
	QCOMPARE(ColumnEncoder::currentEncoder(), &second);
	QVERIFY2(ColumnEncoder::isColumnName("second score"),	"Current encoder (second) should know 'second score'.");
	QVERIFY2(!ColumnEncoder::isColumnName("first score"),	"Switching away must drop the first encoder's columns.");

	//Destroying the encoder that is currently pointed-at must clear the indirection so a later use
	//cannot dereference a dangling encoder (the ~ColumnEncoder guard for the per-dataset case).
	auto * transient = new ColumnEncoder("transient_");
	transient->setCurrentNames(names({{"transient score", columnType::scale}}));
	ColumnEncoder::setCurrentEncoder(transient);
	QCOMPARE(ColumnEncoder::currentEncoder(), transient);
	delete transient;
	QCOMPARE(ColumnEncoder::currentEncoder(), nullptr);

	//Next use falls back to the default instance rather than the destroyed one.
	ColumnEncoder * fallback = ColumnEncoder::columnEncoder();
	QVERIFY(fallback != nullptr);
	QVERIFY2(fallback != transient, "Fallback must not return the destroyed encoder.");
	QCOMPARE(fallback, defaultEncoder);

	//Leave the global pointing at the default so init/cleanup expectations hold for later tests.
	ColumnEncoder::setCurrentEncoder(defaultEncoder);
}

void TestColumnEncoderContext::encodePerDataSetRoutesOptionsToEncoderOfTheirDataSet()
{
	ColumnEncoder dsOne("JASPColumn_1_"), dsTwo("JASPColumn_2_");
	makeTwoDataSets(dsOne, dsTwo);

	Json::Value options = twoDataSetOptions();

	// The sidecar flip: provenance is read from the `.filterIds` sidecar, not from the .meta
	//stamps anymore - and the stamps still sitting in this fixture are now inert input. Make
	//them LIE about the dataset: the encoding and the per-dataset attribution must ignore them
	//completely (the resolver re-attributes dataSetId from the resolved filter).
	options[".filterIds"]["dependent"]	= 11;	//filter 11 lives in dataset 1
	options[".filterIds"]["covariate"]	= 22;	//filter 22 lives in dataset 2
	options[".meta"]["dependent"]["dataSetId"]	= 2;
	options[".meta"]["covariate"]["dataSetId"]	= 1;

	ColumnEncoder::perDataSetColsPlusTypes colsPerDataSet = ColumnEncoder::encodeColumnNamesinOptionsPerDataSet(
			options, true,
			[&dsOne, &dsTwo](int & dataSetId, int filterId) -> ColumnEncoder *
			{
				// resolver shape: the sidecar filterId resolves the encoder AND
				//re-attributes the dataset (filter ids imply their dataset).
				if(filterId == 11)	{ dataSetId = 1; return &dsOne; }
				if(filterId == 22)	{ dataSetId = 2; return &dsTwo; }
				return nullptr;
			},
			1);

	//Both options referred to a column called "Score", but each got the encoded name of its own dataset:
	const std::string encodedOne = dsOne.encode("Score.scale");
	const std::string encodedTwo = dsTwo.encode("Score.scale");

	QCOMPARE(QString::fromStdString(options["dependent"][0].asString()),  QString::fromStdString(encodedOne));
	QCOMPARE(QString::fromStdString(options["covariate"][0].asString()),  QString::fromStdString(encodedTwo));
	QVERIFY2(encodedOne != encodedTwo, "The same raw name in two datasets must not encode to the same name.");

	//And the requested cols+types are attributed per dataset:
	QCOMPARE(colsPerDataSet.size(), size_t(2));
	QVERIFY(colsPerDataSet.count(1) == 1 && colsPerDataSet.count(2) == 1);
	QCOMPARE(colsPerDataSet[1].size(), size_t(1));
	QCOMPARE(colsPerDataSet[2].size(), size_t(1));
	QVERIFY(colsPerDataSet[1].count(std::make_pair(std::string("Score.scale"), columnType::scale)) == 1);
	QVERIFY(colsPerDataSet[2].count(std::make_pair(std::string("Score.scale"), columnType::scale)) == 1);
}

// the resolver gets the filterId that governs every option node (since the
// sidecar flip: first from the `.filterIds` sidecar, before it from the .meta stamp), so two options that
// refer to the same column through two different filters of ONE dataset encode into two distinct
// namespaces - the same two namespaces their slices are handed to R in. An option without a
// sidecar node (or naming a dead filter) must fall back to the dataset-level view the resolver
// picks (legacy).
void TestColumnEncoderContext::encodePerDataSetRoutesOptionsToStampedFilterView()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Group", columnType::nominal}, {"Score", columnType::scale}}));

	ColumnEncoder * viewShown = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");	//the dataset's shown filter
	ColumnEncoder * viewHost  = ColumnEncoder::createView(canonical, "JASPColumn_D1_F12_");	//a form's host filter: NOT shown

	Json::Value options(Json::objectValue);
	options["dependent"]				= Json::Value(Json::objectValue);
	options["dependent"]["value"]		= Json::Value(Json::arrayValue);
	options["dependent"]["value"].append("Score");
	options["dependent"]["types"]		= Json::Value(Json::arrayValue);
	options["dependent"]["types"].append("scale");
	options["splitBy"]					= Json::Value(Json::objectValue);
	options["splitBy"]["value"]			= Json::Value(Json::arrayValue);
	options["splitBy"]["value"].append("Group");
	options["splitBy"]["types"]			= Json::Value(Json::arrayValue);
	options["splitBy"]["types"].append("nominal");
	options["unqualified"]				= Json::Value(Json::objectValue);
	options["unqualified"]["value"]		= Json::Value(Json::arrayValue);
	options["unqualified"]["value"].append("Score");
	options["unqualified"]["types"]		= Json::Value(Json::arrayValue);
	options["unqualified"]["types"].append("scale");

	options[".meta"]["dependent"]["shouldEncode"]	= true;
	options[".meta"]["splitBy"]["shouldEncode"]		= true;
	options[".meta"]["unqualified"]["shouldEncode"]	= true;
	// The sidecar flip: the (dataSetId, filterId) stamps move from .meta to the transient
	//`.filterIds` sidecar; an option the sidecar does not name stays unqualified (the fallback).
	options[".filterIds"]["dependent"]	= 12;					//the HOST filter, not the shown one
	options[".filterIds"]["splitBy"]	= 11;					//the shown filter
	//no node for "unqualified": resolver fallback, exactly the old no-filterId dual-read

	ColumnEncoder::perDataSetColsPlusTypes colsPerDataSet = ColumnEncoder::encodeColumnNamesinOptionsPerDataSet(
			options, true,
			[&viewShown, &viewHost](int &, int filterId) -> ColumnEncoder *
			{
				//exactly the shape of DataBridge::prepareMultiDataSetRun's resolver
				return filterId == 12 ? viewHost : viewShown;
			},
			1);

	QCOMPARE(QString::fromStdString(options["dependent"][0].asString()),  QString::fromStdString(viewHost->encode("Score.scale")));
	QCOMPARE(QString::fromStdString(options["splitBy"][0].asString()),    QString::fromStdString(viewShown->encode("Group.nominal")));
	QCOMPARE(QString::fromStdString(options["unqualified"][0].asString()),QString::fromStdString(viewShown->encode("Score.scale")));

	const std::string dependentToken = options["dependent"][0].asString();
	QVERIFY2(dependentToken.rfind("JASPColumn_D1_F12_", 0) == 0,	qPrintable(QString::fromStdString("stamped option must encode in its filter's namespace, got: " + dependentToken)));
	QVERIFY2(options["splitBy"][0].asString().rfind("JASPColumn_D1_F11_", 0) == 0,	"shown-stamped option encodes in the shown view");

	//Both namespaces are live in the one table, so a single context-free sweep decodes both sides
	//of the same-name collision - the host/shown landmine resolving through the table:
	Json::Value sweep(Json::arrayValue);
	sweep.append(dependentToken);
	sweep.append(options["splitBy"][0].asString());
	ColumnEncoder::decodeJson(sweep);
	QCOMPARE(sweep[0].asString(), std::string("Score"));
	QCOMPARE(sweep[1].asString(), std::string("Group"));

	//Requested cols are still attributed per dataset (the slice queue keys on the filter ids):
	QCOMPARE(colsPerDataSet.size(), size_t(1));
	QVERIFY(colsPerDataSet.count(1) == 1);
	QVERIFY(colsPerDataSet[1].count(std::make_pair(std::string("Score.scale"), columnType::scale)) == 1);
	QVERIFY(colsPerDataSet[1].count(std::make_pair(std::string("Group.nominal"), columnType::nominal)) == 1);

	delete viewHost;
	delete viewShown;
	delete canonical;
}

void TestColumnEncoderContext::encodePerDataSetAttributedToPrimaryWithoutProvenance()
{
	ColumnEncoder dsOne("JASPColumn_1_"), dsTwo("JASPColumn_2_");
	makeTwoDataSets(dsOne, dsTwo);

	Json::Value options = twoDataSetOptions();
	options[".meta"]["covariate"].removeMember("dataSetId"); // .meta stamps are inert input; this tree carries no `.filterIds` sidecar at all, so EVERY option - named or not - falls back to the primary dataset

	ColumnEncoder::perDataSetColsPlusTypes colsPerDataSet = ColumnEncoder::encodeColumnNamesinOptionsPerDataSet(
			options, true,
			[&dsOne, &dsTwo](int dataSetId, int) -> ColumnEncoder *
			{
				if(dataSetId == 1)	return &dsOne;
				if(dataSetId == 2)	return &dsTwo;
				return nullptr;
			},
			1);

	QCOMPARE(colsPerDataSet.size(), size_t(1));
	QVERIFY(colsPerDataSet.count(1) == 1);
	QCOMPARE(colsPerDataSet[1].size(), size_t(1)); //dependent and covariate ask for the same Score.scale, and the set deduplicates

	//Without a dataSetId the option is encoded against the primary dataset's encoder as well:
	QCOMPARE(QString::fromStdString(options["covariate"][0].asString()), QString::fromStdString(dsOne.encode("Score.scale")));
}

void TestColumnEncoderContext::encodePerDataSetWithoutResolverIsLegacyEquivalent()
{
	ColumnEncoder * current = ColumnEncoder::columnEncoder();
	current->setCurrentNames(names({{"Score", columnType::scale}, {"Group", columnType::nominal}}));

	Json::Value legacyOptions	= twoDataSetOptions(),
				newOptions		= twoDataSetOptions();

	//Drop provenance: legacy JASP files have no dataSetId in their meta at all.
	legacyOptions[".meta"]["dependent"].removeMember("dataSetId");
	legacyOptions[".meta"]["dependent"].removeMember("filterId");
	legacyOptions[".meta"]["covariate"].removeMember("dataSetId");
	legacyOptions[".meta"]["covariate"].removeMember("filterId");
	newOptions[".meta"]["dependent"].removeMember("dataSetId");
	newOptions[".meta"]["dependent"].removeMember("filterId");
	newOptions[".meta"]["covariate"].removeMember("dataSetId");
	newOptions[".meta"]["covariate"].removeMember("filterId");

	ColumnEncoder::colsPlusTypes legacyCols = ColumnEncoder::encodeColumnNamesinOptions(legacyOptions, true);

	ColumnEncoder::perDataSetColsPlusTypes newColsPerDataSet = ColumnEncoder::encodeColumnNamesinOptionsPerDataSet(newOptions, true, nullptr, 0);

	QCOMPARE(newColsPerDataSet.size(), size_t(1)); //everything attributed to the single (primary) dataset
	QVERIFY(newColsPerDataSet.count(0) == 1);

	ColumnEncoder::colsPlusTypes newCols = newColsPerDataSet[0];

	QVERIFY2(newCols == legacyCols, "Per-dataset encoding without resolver must collect the very same cols+types as the legacy function.");
	QCOMPARE(QString::fromStdString(newOptions.toStyledString()), QString::fromStdString(legacyOptions.toStyledString()));

	//And the merged-map variant of the new function must match the legacy output too:
	Json::Value mergedOptions = twoDataSetOptions();
	mergedOptions[".meta"]["dependent"].removeMember("dataSetId");
	mergedOptions[".meta"]["dependent"].removeMember("filterId");
	mergedOptions[".meta"]["covariate"].removeMember("dataSetId");
	mergedOptions[".meta"]["covariate"].removeMember("filterId");

	ColumnEncoder::perDataSetColsPlusTypes stillLegacy = ColumnEncoder::encodeColumnNamesinOptionsPerDataSet(mergedOptions, true, nullptr, 0);
	QCOMPARE(QString::fromStdString(mergedOptions.toStyledString()), QString::fromStdString(legacyOptions.toStyledString()));
	(void) stillLegacy;
}

void TestColumnEncoderContext::stringLiteralReferencesAreCollectedButNotRewritten()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}, {"Operator", columnType::nominal}}));

	const std::string script =
		"mean(data$LL)\n"
		"mean(data[[\"LL\"]])\n"
		"subset(data, select = \"Operator\")\n"
		"paste(\"the LL column\")\n";

	std::set<std::string> columnsFound;
	const std::string encoded = ColumnEncoder::columnEncoder()->encodeRScript(script, &columnsFound);

	QVERIFY2(encoded.find("data$JaspColumn_0_Encoded") != std::string::npos, "Bare column reference was not encoded.");
	QVERIFY2(encoded.find("data[[\"LL\"]]") != std::string::npos, "A whole-string column reference was rewritten, but collection must not rewrite anything.");
	QVERIFY2(encoded.find("select = \"Operator\"") != std::string::npos, "A whole-string column reference was rewritten, but collection must not rewrite anything.");
	QVERIFY2(encoded.find("paste(\"the LL column\")") != std::string::npos, "A string that merely contains a column name was rewritten.");

	QVERIFY2(columnsFound.count("LL") == 1, "The whole-string reference to LL was not collected.");
	QVERIFY2(columnsFound.count("Operator") == 1, "The whole-string reference to Operator was not collected.");
	QVERIFY2(columnsFound.size() == 2, "Unexpected columns were collected: the bare reference and the two whole-string references are the same columns and \"the LL column\" is not a reference.");
}

void TestColumnEncoderContext::stringLiteralCollectionIsCommentEscapeAndRawStringAware()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}, {"Operator", columnType::nominal}}));

	//There are no bare column references in this script, so collect-only means the script must come back unchanged
	const std::string script =
		"# a comment mentioning \"LL\" and 'Operator' should not desync the scanner\n"
		"note <- 'it\\'s fine'\n"
		"ref  <- data[[\"Operator\"]]\n"
		"raw  <- r\"(LL)\"\n";

	std::set<std::string> columnsFound;
	const std::string encoded = ColumnEncoder::columnEncoder()->encodeRScript(script, &columnsFound);

	QVERIFY2(encoded == script, "The script was rewritten even though it contains no bare column references.");

	QVERIFY2(columnsFound.count("Operator") == 1, "The quoted reference after the comment and the escaped quote was missed.");
	QVERIFY2(columnsFound.count("LL") == 1, "The raw string's content exactly names a column and was not collected, so data[[r\"(LL)\"]] would not be preloaded.");

	//An unterminated string stops the scan: nothing after it can be trusted
	const std::string brokenScript = "good <- data[[\"LL\"]]\nbroken <- 'unterminated\nmore <- data[[\"Operator\"]]\n";

	std::set<std::string> brokenFound;
	ColumnEncoder::columnEncoder()->encodeRScript(brokenScript, &brokenFound);

	QVERIFY2(brokenFound.count("LL") == 1, "References before the unterminated string should still be collected.");
	QVERIFY2(brokenFound.count("Operator") == 0, "Nothing after an unterminated string can be trusted, so it is not collected.");
}

void TestColumnEncoderContext::prefixedEncodingCollectsStringLiteralsWithoutRewriting()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}}));

	std::map<std::string, std::set<std::string>> prefixedColumnsFound;
	const std::string encoded = ColumnEncoder::columnEncoder()->encodeRScript("value <- data.[[\"LL\"]]", prefixedColumnsFound, {"data."});

	QVERIFY2(encoded.find("data.[[\"LL\"]]") != std::string::npos, "The whole-string reference was rewritten in prefixed encoding.");
	QVERIFY2(prefixedColumnsFound[""].count("LL") == 1, "The unprefixed run did not collect the whole-string reference.");
}

void TestColumnEncoderContext::commentAndEscapeDesyncIsFixed()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}}));

	//An apostrophe in a comment used to put the scanner in string mode and suppress every match after it
	const std::string script = "# don't use data$LL here\nmean(data$LL)\n";

	std::set<std::string> columnsFound;
	const std::string encoded = ColumnEncoder::columnEncoder()->encodeRScript(script, &columnsFound);

	QVERIFY2(encoded.find("mean(data$JaspColumn_0_Encoded)") != std::string::npos, "The bare reference after the comment was suppressed by the apostrophe in the comment.");
	QVERIFY2(encoded.find("# don't use data$LL here") != std::string::npos, "The comment was not left alone.");
	QVERIFY2(columnsFound.count("LL") == 1, "LL was not collected.");

	//An escaped quote inside a string used to close it early and reopen string mode at the real end
	const std::string escapeScript = "note <- 'it\\'s fine'\nmean(data$LL)\n";

	std::set<std::string> escapeFound;
	const std::string escapeEncoded = ColumnEncoder::columnEncoder()->encodeRScript(escapeScript, &escapeFound);

	QVERIFY2(escapeEncoded.find("mean(data$JaspColumn_0_Encoded)") != std::string::npos, "The bare reference after the escaped quote was suppressed.");
}

void TestColumnEncoderContext::newlinesAndTabsInsideStringsStayStringContent()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}}));

	//R string literals may contain raw newlines and tabs: only the unescaped delimiter ends
	//the string, so the scanner must sail over both and still trust the code after the string.
	const std::string rawScript =
		"text <- \"line1\nline2\tend\"\n"
		"mean(data$LL)\n";

	std::set<std::string> rawFound;
	const std::string rawEncoded = ColumnEncoder::columnEncoder()->encodeRScript(rawScript, &rawFound);

	QVERIFY2(rawFound.count("LL") == 1, "The raw newline and tab inside the string desynced the scan.");
	QVERIFY2(rawEncoded.find("\"line1\nline2\tend\"") != std::string::npos, "The string content was rewritten even though it is not a column reference.");
	QVERIFY2(rawEncoded.find("mean(data$JaspColumn_0_Encoded)") != std::string::npos, "The reference after the multi-line string was not rewritten.");

	//The two-character escape sequences \n and \t must not end the string either
	const std::string escapeScript = "note <- \"a\\nb\\tc\"\nmean(data$LL)\n";

	std::set<std::string> escapeFound;
	const std::string escapeEncoded = ColumnEncoder::columnEncoder()->encodeRScript(escapeScript, &escapeFound);

	QVERIFY2(escapeFound.count("LL") == 1, "The \\n and \\t escape sequences desynced the scan.");
	QVERIFY2(escapeEncoded.find("mean(data$JaspColumn_0_Encoded)") != std::string::npos, "The reference after the escape sequences was not rewritten.");

	//A lone backslash at the very end of the text must not walk the scanner out of bounds
	const std::string eofBackslash = "mean(data$LL)\nnot <- \"dangling\\";

	std::set<std::string> eofFound;
	const std::string eofEncoded = ColumnEncoder::columnEncoder()->encodeRScript(eofBackslash, &eofFound);

	QVERIFY2(eofFound.count("LL") == 1, "The dangling escape corrupted the scan before it.");
}

void TestColumnEncoderContext::pathologicalNamesRawStringsAndBackticksAreHandled()
{
	//An apostrophe inside a backticked symbol is symbol content, not a string start: both references
	//must be rewritten (the second used to be suppressed by the desync the first one caused)
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"don't", columnType::scale}}));

	const std::string apostropheScript = "x <- data$`don't` + data$`don't`\n";

	std::set<std::string> apostropheFound;
	const std::string apostropheEncoded = ColumnEncoder::columnEncoder()->encodeRScript(apostropheScript, &apostropheFound);

	QVERIFY2(apostropheEncoded.find("data$`JaspColumn_0_Encoded` + data$`JaspColumn_0_Encoded`") != std::string::npos, "The second backticked reference with an apostrophe was suppressed by the desync.");
	QVERIFY2(apostropheFound.count("don't") == 1, "The backticked reference with an apostrophe was not collected.");

	//A columnname starting with a quote can only be referenced through backticks: a genuine string
	//"x" must never be rewritten (the scanner used to match the name at the string start and corrupt it)
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"\"x", columnType::scale}}));

	const std::string quoteNameScript = "y <- \"x\"\nz <- data$`\"x`\n";

	std::set<std::string> quoteNameFound;
	const std::string quoteNameEncoded = ColumnEncoder::columnEncoder()->encodeRScript(quoteNameScript, &quoteNameFound);

	QVERIFY2(quoteNameEncoded.find("y <- \"x\"") != std::string::npos, "The string was corrupted by a match of the quote-starting columnname at the string start.");
	QVERIFY2(quoteNameEncoded.find("z <- data$`JaspColumn_0_Encoded`") != std::string::npos, "The backticked reference to the quote-starting columnname was not rewritten.");
	QVERIFY2(quoteNameFound.count("\"x") == 1, "The backticked reference to the quote-starting columnname was not collected.");

	//So the code that JASP generates puts names with quotes or # in backticks
	for(const std::string & name : {"a \"q\"", "don't", "item #1", "\"x\""})
	{
		ColumnEncoder::columnEncoder()->setCurrentNames(names({{name, columnType::scale}}));

		const std::string generated = ColumnEncoder::columnEncoder()->encodeRScript("generatedFilter <- (" + ColumnEncoder::columnNameInRScript(name + ".scale") + " > 1)");
		QVERIFY2(generated.find(name) == std::string::npos && generated.find("_Encoded` > 1)") != std::string::npos, generated.c_str());
	}
	QCOMPARE(ColumnEncoder::columnNameInRScript("plain name.scale"), std::string("plain name.scale"));

	//A raw string is data for the rewriting: its content is never rewritten, it is only collected
	//when it exactly names a column, and the code after a raw string whose content contains quotes
	//must still be rewritten
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}}));

	const std::string rawStringScript = "x <- r\"---(say \"LL\" out loud)---\"\n";

	std::set<std::string> rawStringFound;
	const std::string rawStringEncoded = ColumnEncoder::columnEncoder()->encodeRScript(rawStringScript, &rawStringFound);

	QVERIFY2(rawStringEncoded == rawStringScript, "The raw string content was rewritten or the scan desynced on its embedded quotes.");
	QVERIFY2(rawStringFound.count("LL") == 0, "The raw string content was collected even though raw strings keep meaning data.");

	const std::string rawStringThenCodeScript = "x <- r\"---(say \"LL\" out loud)---\"\nmean(data$LL)\n";

	std::set<std::string> rawStringThenCodeFound;
	const std::string rawStringThenCodeEncoded = ColumnEncoder::columnEncoder()->encodeRScript(rawStringThenCodeScript, &rawStringThenCodeFound);

	QVERIFY2(rawStringThenCodeEncoded.find("mean(data$JaspColumn_0_Encoded)") != std::string::npos, "The reference after the raw string with embedded quotes was suppressed.");
	QVERIFY2(rawStringThenCodeFound.count("LL") == 1, "The reference after the raw string was not collected.");

	//A raw string can also carry the reference itself (data[[r"(LL)"]]): its content is checked for
	//columnnames just like a string literal's, so the column gets loaded
	const std::string rawReferenceScript = "x <- data[[r\"(LL)\"]]\n";

	std::set<std::string> rawReferenceFound;
	const std::string rawReferenceEncoded = ColumnEncoder::columnEncoder()->encodeRScript(rawReferenceScript, &rawReferenceFound);

	QVERIFY2(rawReferenceEncoded == rawReferenceScript, "The raw string reference was rewritten even though strings keep meaning data.");
	QVERIFY2(rawReferenceFound.count("LL") == 1, "The raw string's content was not collected as a column reference.");

	//A backticked symbol is one name: a columnname inside it is not a reference (this used to corrupt
	//`data$LL` into `data$<encoded>`), while a symbol that is exactly the columnname still matches
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}}));

	const std::string backtickScript = "x <- `data$LL`\nmean(data$`LL`)\n";

	std::set<std::string> backtickFound;
	const std::string backtickEncoded = ColumnEncoder::columnEncoder()->encodeRScript(backtickScript, &backtickFound);

	QVERIFY2(backtickEncoded.find("`data$LL`") != std::string::npos, "The backticked symbol data$LL was corrupted by a substring match.");
	QVERIFY2(backtickEncoded.find("mean(data$`JaspColumn_0_Encoded`)") != std::string::npos, "The backticked symbol that is exactly the columnname was not rewritten.");
	QVERIFY2(backtickFound.count("LL") == 1, "The backticked symbol that is exactly the columnname was not collected.");

	//An unterminated raw string stops the scan: nothing after it can be trusted
	const std::string unterminatedScript = "x <- r\"(LL\nmean(data$LL)\n";

	std::set<std::string> unterminatedFound;
	ColumnEncoder::columnEncoder()->encodeRScript(unterminatedScript, &unterminatedFound);

	QVERIFY2(unterminatedFound.count("LL") == 0, "Something after an unterminated raw string was collected anyway.");
}

void TestColumnEncoderContext::colsPlusTypesForResolvesColumnsAndTypes()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"LL", columnType::scale}, {"part length", columnType::ordinal}}));

	const ColumnEncoder::colsPlusTypes requested = ColumnEncoder::columnEncoder()->colsPlusTypesFor(
		{"LL", "LL.nominal", "part length.ordinal", "notAColumn", "LL.notAType"});

	QVERIFY2(requested.count({"LL",						columnType::scale})		== 1, "An exact columnname did not get its current type.");
	QVERIFY2(requested.count({"LL.nominal",				columnType::nominal})	== 1, "A typed reference did not keep its name and get the asked type.");
	QVERIFY2(requested.count({"part length.ordinal",	columnType::ordinal})	== 1, "A typed reference to a non-syntactic columnname was not resolved.");
	QVERIFY2(requested.size() == 3, "colsPlusTypesFor resolved something that is not a column (reference).");
}

void TestColumnEncoderContext::flattenTypesInOptionsSplitsLikeNonPreloadedEncoding()
{
	Json::Value options = savedOptionsWithTerms();
	ColumnEncoder::flattenTypesInOptions(options);

	QCOMPARE(options["variables"],				parseJsonOrFail(R"(["x", "y"])"));
	QCOMPARE(options["variables.types"],		parseJsonOrFail(R"(["scale", "nominal"])"));
	QCOMPARE(options["split"].asString(),		std::string(""));
	QVERIFY(options.isMember("split.types") && options["split.types"].isArray() && options["split.types"].empty());

	//an optionKey without other members: its rows become the value, one type per row
	QCOMPARE(options["modelTerms"],				parseJsonOrFail(R"([ { "components": ["x"] }, { "components": ["y"] } ])"));
	QCOMPARE(options["modelTerms.types"],		parseJsonOrFail(R"(["scale", "nominal"])"));

	//an optionKey with other members keeps its saved shape
	QCOMPARE(options["syntax"]["model"].asString(),	std::string("x ~ 1"));
	QCOMPARE(options["syntax"]["value"],			parseJsonOrFail(R"(["x"])"));
	QCOMPARE(options["syntax.types"],				parseJsonOrFail(R"(["scale"])"));

	//nested term options get their .types next to them
	QCOMPARE(options["rows"][0]["coefficientAlpha"].asString(),	std::string(""));
	QVERIFY(options["rows"][0].isMember("coefficientAlpha.types"));
	QCOMPARE(options["rows"][1]["coefficientAlpha"].asString(),	std::string("x"));
	QCOMPARE(options["rows"][1]["coefficientAlpha.types"],		parseJsonOrFail(R"(["scale"])"));
	QVERIFY(!options.isMember("rows.types"));
	QCOMPARE(options["nested"]["splitBy"].asString(),			std::string("group"));
	QCOMPARE(options["nested"]["splitBy.types"],				parseJsonOrFail(R"(["nominal"])"));

	QVERIFY(options["checked"].asBool());
	QCOMPARE(options[".meta"], savedOptionsWithTerms()[".meta"]);

	//It IS the non-preloadData walk of encodeColumnNamesinOptions(): with no columns to encode, that gives the very same tree.
	Json::Value encoded = savedOptionsWithTerms();
	ColumnEncoder::encodeColumnNamesinOptions(encoded, false);
	QCOMPARE(QString::fromStdString(options.toStyledString()), QString::fromStdString(encoded.toStyledString()));
}

void TestColumnEncoderContext::flattenTypesInOptionsKeepsColumnNamesPlain()
{
	ColumnEncoder::columnEncoder()->setCurrentNames(names({{"x", columnType::scale}, {"y", columnType::nominal}}));

	Json::Value options = savedOptionsWithTerms();
	options.removeMember(".meta");
	ColumnEncoder::flattenTypesInOptions(options);

	QCOMPARE(options["variables"],			parseJsonOrFail(R"(["x", "y"])"));
	QCOMPARE(options["variables.types"],	parseJsonOrFail(R"(["scale", "nominal"])"));
	QVERIFY(!options.isMember(".meta"));				//not created by the walk
	QVERIFY(!options.isMember(ColumnEncoder::FILTERIDS_MEMBER));

	//whereas the encoding does replace these names
	Json::Value encoded = savedOptionsWithTerms();
	ColumnEncoder::encodeColumnNamesinOptions(encoded, false);
	QVERIFY(encoded["variables"][0].asString() != "x");
}

void TestColumnEncoderContext::suggestColumnNamesRanksCloseMatchesFirst()
{
	//setCurrentNames also generates the ".scale"/".ordinal"/".nominal" variants of every column,
	//so the suggestions have to rank the plain columnNames above those.
	ColumnEncoder::columnEncoder()->setCurrentNames(names({
		{"part length",		columnType::scale},
		{"temperature",		columnType::scale},
		{"temperature high", columnType::nominal},
		{"pressure",		columnType::ordinal}
	}));

	//Identical up to case beats everything else
	ColumnEncoder::colVec suggestions = ColumnEncoder::suggestColumnNames("PART LENGTH", 1);
	QCOMPARE(suggestions.size(), size_t(1));
	QCOMPARE(QString::fromStdString(suggestions[0]), QString("part length"));

	//A prefix matches, and the plain columnname comes before its typed variants
	suggestions = ColumnEncoder::suggestColumnNames("temp", 3);
	QCOMPARE(suggestions.size(), size_t(3));
	QCOMPARE(QString::fromStdString(suggestions[0]), QString("temperature"));
	QCOMPARE(QString::fromStdString(suggestions[1]), QString("temperature high"));

	//A small edit distance matches
	suggestions = ColumnEncoder::suggestColumnNames("pressur", 2);
	QCOMPARE(suggestions.size(), size_t(2));
	QCOMPARE(QString::fromStdString(suggestions[0]), QString("pressure"));

	//A substring matches
	suggestions = ColumnEncoder::suggestColumnNames("ature", 2);
	QCOMPARE(QString::fromStdString(suggestions[0]), QString("temperature"));

	//A mistyped type-suffix can be suggested as well
	suggestions = ColumnEncoder::suggestColumnNames("partlength.nomnal", 1);
	QCOMPARE(QString::fromStdString(suggestions[0]), QString("part length.nominal"));

	//Nothing close, an empty query or no room for suggestions all give nothing
	QVERIFY(ColumnEncoder::suggestColumnNames("zzzzzz", 5).empty());
	QVERIFY(ColumnEncoder::suggestColumnNames("", 5).empty());
	QVERIFY(ColumnEncoder::suggestColumnNames("temp", 0).empty());
}

QTEST_MAIN(TestColumnEncoderContext)

// The single all-blocks results decoder that Engine::sendString, the syntax bridge, the plotly
// loader and the computed-column site all use now: it resolves tokens minted by the global current
// encoder, the extras encoder AND every live dataset's filter blocks in ONE context-free
// sweep (the instance-rooted across-encoders decode and its encoder-vector parameter retired), and the
// safeHtml switch must be the only difference between desktop (escaped) and bridge/wrapper
// (plain) output.
void TestColumnEncoderContext::decodeJsonCoversEveryBlockAndHonoursSafeHtml()
{
	ColumnEncoder * defaultEncoder = ColumnEncoder::columnEncoder();
	ColumnEncoder::setCurrentEncoder(defaultEncoder);

	ColumnEncoder   extras(ExtraOptionsPrefix);
	ColumnEncoder   dsOne("JASPColumn_1_"), dsTwo("JASPColumn_2_");

	defaultEncoder->setCurrentNames(names({{"global col",	columnType::scale}}));
	extras        .setCurrentNames(names({{"extra col",		columnType::scale}}));
	dsOne         .setCurrentNames(names({{"one col",		columnType::scale}}));
	dsTwo         .setCurrentNames(names({{"two col",		columnType::scale}}));

	Json::Value payload;
	payload["a"] = defaultEncoder->encodeAll("global col");	//global/current encoder's token
	payload["b"] = extras        .encodeAll("extra col");		//extras (a first-class block)
	payload["c"] = dsOne         .encodeAll("one col");			//a dataset block's token
	payload["d"] = dsTwo         .encodeAll("two col");			//...and a second one's

	QVERIFY2(payload["a"].asString() != "global col" && payload["c"].asString() != "one col",
			 "sanity: the inputs must actually be encoded tokens");

	ColumnEncoder::decodeJson(payload);							//one static sweep, no encoder vector

	QCOMPARE(payload["a"].asString(), std::string("global col"));
	QCOMPARE(payload["b"].asString(), std::string("extra col"));
	QCOMPARE(payload["c"].asString(), std::string("one col"));
	QCOMPARE(payload["d"].asString(), std::string("two col"));

	// safeHtml is the only difference: a name with HTML-special characters comes back escaped,
	// plain does not. (Exact escaped form is stringUtils::escapeHtmlStuff's business; we only
	// assert the modes differ and that escaping actually happened.)
	ColumnEncoder ds("JASPColumn_8_");
	ds.setCurrentNames(names({{"Score & Rank [x]", columnType::scale}}));
	const std::string specialToken = ds.encodeAll("Score & Rank [x]");

	Json::Value plainVal, htmlVal;
	plainVal["v"] = specialToken;
	htmlVal["v"]  = specialToken;

	ColumnEncoder::decodeJson(plainVal);
	ColumnEncoder::decodeJson(htmlVal, /*replaceNames=*/true, /*safeHtml=*/true);

	QCOMPARE(plainVal["v"].asString(), std::string("Score & Rank [x]"));
	QVERIFY2(htmlVal["v"].asString() != plainVal["v"].asString(), "safeHtml must escape where plain does not");
	QVERIFY2(htmlVal["v"].asString().find("&amp;") != std::string::npos, "safeHtml should escape the ampersand");

	//Leave the global in a clean state for later tests in this binary.
	defaultEncoder->setCurrentNames(emptyNames());
	ColumnEncoder::setCurrentEncoder(defaultEncoder);
}

// ---------------------------------------------------------------------------------------------
// canonical mint + per-filter views + the one global decode table
// ---------------------------------------------------------------------------------------------

void TestColumnEncoderContext::canonicalAnswersNoFullStringEncodeDecode()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();

	canonical->setCurrentNames(names({{"Group", columnType::nominal}, {"Score", columnType::scale}}));

	// The mint answers membership of original names and holds the type state ...
	QVERIFY2(canonical->shouldEncode("Score"),			"the canonical must know its own column names");
	QVERIFY2(canonical->shouldEncode("Score.nominal"),	"qualified names belong to the mint too");
	QVERIFY2(!canonical->shouldEncode("Nope"),			"unknown names are not members");
	QCOMPARE(canonical->currentNames().size(), size_t(2));

	// ... but full-string encode is not the canonical's job. Decode-side there is nothing left
	// to assert: the instance decode API is gone entirely (decode/shouldDecode/
	// columnTypeFromEncoded/decodeAll/decodeJson are static table entries now), so the canonical
	// not answering full-string decode is enforced by the compile itself.
	QVERIFY2(!captureError([&](){ canonical->encode("Score"); }).empty(),	"encode on a canonical must throw");
	QCOMPARE(canonical->encodePrefix(), std::string());	// no namespace of its own

	// The only decode answer for a canonical-looking token is the global table's, and the
	// canonical registers nothing there: without a live view the token is simply unknown.
	QVERIFY2(!ColumnEncoder::shouldDecode("JASPColumn_D1_F11_3_Encoded"),	"a bare canonical registers no block");
	QCOMPARE(ColumnEncoder::decode("JASPColumn_D1_F11_3_Encoded"), std::string("JASPColumn_D1_F11_3_Encoded"));	//raw

	delete canonical;
}

void TestColumnEncoderContext::filterViewsMintDistinctTokensThatBothDecode()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Group", columnType::nominal}, {"Score", columnType::scale}}));

	ColumnEncoder * viewOne = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");
	ColumnEncoder * viewTwo = ColumnEncoder::createView(canonical, "JASPColumn_D1_F12_");

	const std::string tokenOne = viewOne->encode("Score");
	const std::string tokenTwo = viewTwo->encode("Score");

	// The token shape + the alphabetical mint (Group owns 0-5 with bare->2, Score 6-11 with bare->6):
	QCOMPARE(tokenOne, std::string("JASPColumn_D1_F11_6_Encoded"));
	QCOMPARE(tokenTwo, std::string("JASPColumn_D1_F12_6_Encoded"));
	QVERIFY2(tokenOne != tokenTwo, "the same name in two filters of one dataset must mint distinct tokens");

	// Both decode through the one global table, context-free:
	QCOMPARE(ColumnEncoder::decode(tokenOne), std::string("Score"));
	QCOMPARE(ColumnEncoder::decode(tokenTwo), std::string("Score"));
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(tokenOne), columnType::scale);
	QVERIFY2(ColumnEncoder::shouldDecode(tokenTwo), "decode is context-free: the table resolves foreign live tokens too");

	// Qualified variants get their own index and type:
	QCOMPARE(viewTwo->encode("Score.nominal"), std::string("JASPColumn_D1_F12_8_Encoded"));
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(std::string("JASPColumn_D1_F12_8_Encoded")), columnType::nominal);
	QCOMPARE(ColumnEncoder::decode(std::string("JASPColumn_D1_F12_0_Encoded")), std::string("Group"));

	// shouldEncode is canonical membership, not a per-view map:
	QVERIFY2(viewOne->shouldEncode("Group"),	"membership comes from the shared mint");
	QVERIFY2(!viewOne->shouldEncode("Nope"),	"unknown names are not encodable");

	delete viewTwo;
	delete viewOne;
	delete canonical;
}

void TestColumnEncoderContext::newTypesMintVariantsAndLegacyDecoderKeepsReleasedTriple()
{
	// Alphabetical mint with the appended variants: Group owns 0-5 (scale, ordinal, nominal,
	// currency, date, datetime), Salary 6-11. The bare name follows the column's own type.
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Group", columnType::nominal}, {"Salary", columnType::currency}}));

	ColumnEncoder * view = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");

	QCOMPARE(view->encode("Salary"), std::string("JASPColumn_D1_F11_9_Encoded"));	//bare -> its own type (currency)
	QCOMPARE(view->encode("Salary.currency"), std::string("JASPColumn_D1_F11_9_Encoded"));
	QCOMPARE(view->encode("Group.date"), std::string("JASPColumn_D1_F11_4_Encoded"));
	QCOMPARE(view->encode("Group.datetime"), std::string("JASPColumn_D1_F11_5_Encoded"));

	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(std::string("JASPColumn_D1_F11_9_Encoded")), columnType::currency);
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(std::string("JASPColumn_D1_F11_4_Encoded")), columnType::date);
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(std::string("JASPColumn_D1_F11_5_Encoded")), columnType::datetime);
	QCOMPARE(ColumnEncoder::decode(std::string("JASPColumn_D1_F11_5_Encoded")), std::string("Group"));

	// The legacy result decoder must keep the RELEASED triple: with {Group: 0-2, Salary: 3-5}
	// the persisted token index 4 belongs to Salary - under the current 6-variant mint it would
	// belong to Group.date, which would mis-decode every pre-7.x result token after index 2.
	Json::Value json(Json::objectValue);
	json["JaspColumn_4_Encoded"] = "payload";
	ColumnEncoder::decodeJsonLegacyTokens(json, names({{"Group", columnType::nominal}, {"Salary", columnType::currency}}));
	QCOMPARE(QString::fromStdString(json["Salary"].asString()), QString("payload"));
	QVERIFY2(json.isMember("JaspColumn_4_Encoded") == false, "the legacy token must be replaced, not left raw");

	delete view;
	delete canonical;
}

void TestColumnEncoderContext::remintRewritesEveryViewBlockAndStaleTokensGoRaw()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Alpha", columnType::scale}, {"Zeta", columnType::scale}}));

	ColumnEncoder * viewOne = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");
	ColumnEncoder * viewTwo = ColumnEncoder::createView(canonical, "JASPColumn_D1_F12_");

	const std::string alphaOne	= viewOne->encode("Alpha");
	const std::string zetaOne	= viewOne->encode("Zeta");
	const std::string zetaTwo	= viewTwo->encode("Zeta");
	QCOMPARE(ColumnEncoder::decode(zetaOne), std::string("Zeta"));

	// Column removal (setCurrentNames is the single funnel): the mint shrinks and every view block
	// is rewritten as an automatic consequence - no caller has to remember.
	canonical->setCurrentNames(names({{"Alpha", columnType::scale}}));

	QCOMPARE(viewOne->encode("Alpha"), alphaOne);
	QCOMPARE(ColumnEncoder::decode(alphaOne), std::string("Alpha"));
	QCOMPARE(ColumnEncoder::decode(zetaOne), zetaOne);	//stale token: decodes raw
	QCOMPARE(ColumnEncoder::decode(zetaTwo), zetaTwo);	//...in every view of the canonical
	QVERIFY2(!ColumnEncoder::shouldDecode(zetaOne), "shrunk-away tokens must be gone from the table");
	QVERIFY2(!ColumnEncoder::shouldDecode(zetaTwo), "shrunk-away tokens of the other view must be gone too");

	// Rename keeps the token space closed as well: the old "Alpha" name is gone, so its old index
	// now belongs to "Bravo" - the table answers with the CURRENT mapping only, never both.
	canonical->setCurrentNames(names({{"Bravo", columnType::scale}, {"Zeta", columnType::scale}}));
	QCOMPARE(ColumnEncoder::decode(alphaOne), std::string("Bravo"));	//re-minted index: current entry wins
	QCOMPARE(ColumnEncoder::decode(viewOne->encode("Zeta")), std::string("Zeta"));

	delete viewTwo;
	delete viewOne;
	delete canonical;
}

void TestColumnEncoderContext::typeOnlyChangeKeepsTokensAndMovesBareDefaults()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Score", columnType::scale}}));

	ColumnEncoder * view = ColumnEncoder::createView(canonical, "JASPColumn_D1_F11_");

	const std::string bareToken	= view->encode("Score");			// -> the scale entry
	const std::string ordToken	= view->encode("Score.ordinal");

	// Type-only change (column.cpp:396 funnels here): no re-mint, only the bare-name default moves.
	canonical->updateColumnTypesOnly(names({{"Score", columnType::ordinal}}));

	QCOMPARE(view->encode("Score"), ordToken);							//bare default follows the data type
	QCOMPARE(ColumnEncoder::decode(bareToken), std::string("Score"));	//no token was re-minted
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(bareToken), columnType::scale);
	QCOMPARE(ColumnEncoder::columnTypeFromEncoded(ordToken), columnType::ordinal);
	QCOMPARE(view->currentNames().at("Score"), columnType::ordinal);		//type state follows (view -> canonical)

	delete view;
	delete canonical;
}

void TestColumnEncoderContext::destroyingViewOrCanonicalErasesBlocks()
{
	ColumnEncoder * canonical = ColumnEncoder::createCanonical();
	canonical->setCurrentNames(names({{"Score", columnType::scale}}));

	ColumnEncoder * doomedView = ColumnEncoder::createView(canonical, "JASPColumn_D1_F42_");
	ColumnEncoder * liveView   = ColumnEncoder::createView(canonical, "JASPColumn_D1_F43_");

	const std::string deadToken = doomedView->encode("Score");
	const std::string liveToken = liveView->encode("Score");

	// Filter destroy: the view dies, its block is erased, the canonical and its other views
	// keep working.
	delete doomedView;

	QCOMPARE(ColumnEncoder::decode(deadToken), deadToken);
	QVERIFY2(!ColumnEncoder::shouldDecode(deadToken), "a destroyed filter's tokens must not decode anymore");
	QCOMPARE(ColumnEncoder::decode(liveToken), std::string("Score"));

	// Dataset unload: ~DataSet deletes the canonical while the filters (as its QObject children)
	// die only later - the canonical must detach and erase every live view first.
	delete canonical;

	QCOMPARE(ColumnEncoder::decode(liveToken), liveToken);
	QVERIFY2(!ColumnEncoder::shouldDecode(liveToken), "a dataset unload must erase the blocks of all its filters");

	delete liveView;	//still alive (like a not-yet-deleted child) but detached - must not crash
}

void TestColumnEncoderContext::independentCanonicalsFromIdenticalMapsProduceIdenticalBlocks()
{
	const ColumnEncoder::colTypeMap columns = names({{"Group", columnType::nominal}, {"Score", columnType::scale}, {"x y", columnType::unknown}});

	ColumnEncoder * canonicalOne = ColumnEncoder::createCanonical();
	ColumnEncoder * canonicalTwo = ColumnEncoder::createCanonical();
	canonicalOne->setCurrentNames(columns);
	canonicalTwo->setCurrentNames(columns);

	ColumnEncoder * viewOne = ColumnEncoder::createView(canonicalOne, "JASPColumn_D7_F70_");
	ColumnEncoder * viewTwo = ColumnEncoder::createView(canonicalTwo, "JASPColumn_D8_F80_");

	// Deterministic minting: identical column maps yield identical indices, so the two processes'
	// (desktop/engine/syntax-bridge analog) blocks agree on every name's index - only the prefix
	// differs - and every token decodes back to the same name and type.
	for(const std::string & name : { std::string("Group"), std::string("Group.scale"), std::string("Score"), std::string("Score.nominal"), std::string("x y") })
	{
		const std::string tokenOne = viewOne->encode(name);
		const std::string tokenTwo = viewTwo->encode(name);

		QVERIFY2(tokenOne.size() > 16 && tokenTwo.size() > 16, "sanity: both must be full tokens");
		QCOMPARE(QString::fromStdString(tokenOne.substr(std::string("JASPColumn_D7_F70_").size())),
		         QString::fromStdString(tokenTwo.substr(std::string("JASPColumn_D8_F80_").size())));	//same index part

		const std::string bareName = name.substr(0, name.find('.'));
		QCOMPARE(ColumnEncoder::decode(tokenOne), bareName);
		QCOMPARE(ColumnEncoder::decode(tokenTwo), bareName);
		QCOMPARE(ColumnEncoder::columnTypeFromEncoded(tokenOne), ColumnEncoder::columnTypeFromEncoded(tokenTwo));
	}

	delete viewTwo;
	delete viewOne;
	delete canonicalTwo;
	delete canonicalOne;
}

void TestColumnEncoderContext::extrasStyleInstanceFeedsTheGlobalTable()
{
	std::string tokenA, tokenB;

	{
		ColumnEncoder extras(ExtraOptionsPrefix);	//a FULL self-contained instance: the extras shape
		extras.setCurrentNames(names({{"level A", columnType::unknown}, {"level B", columnType::unknown}}));

		tokenA = extras.encode("level A");
		tokenB = extras.encode("level B");

		QCOMPARE(tokenA, std::string("JaspExtraOptions_0_Encoded"));
		QCOMPARE(tokenB, std::string("JaspExtraOptions_1_Encoded"));

		// extras tokens decode at every decode site (context-free):
		QCOMPARE(ColumnEncoder::decode(tokenA), std::string("level A"));
		QCOMPARE(ColumnEncoder::columnTypeFromEncoded(tokenA), columnType::unknown);

		Json::Value payload(Json::objectValue);
		payload["k"] = tokenB;
		ColumnEncoder::decodeJson(payload);
		QCOMPARE(payload["k"].asString(), std::string("level B"));

		// The per-request refresh (setCurrentNamesFromOptionsMeta) closes over the old key space:
		Json::Value options(Json::objectValue);
		options[".meta"]["lv"]["encodeThis"] = "level C";
		extras.setCurrentNamesFromOptionsMeta(options);

		QCOMPARE(ColumnEncoder::decode(tokenA), std::string("level C"));	//index 0 was rewritten
		QVERIFY2(!ColumnEncoder::shouldDecode(tokenB), "index 1 is outside the fresh mint and must be erased, not kept");
	}

	// The extras instance's death erases its whole block.
	QVERIFY2(!ColumnEncoder::shouldDecode(tokenA), "a destroyed extras encoder must leave nothing decodable");
	QVERIFY2(!ColumnEncoder::shouldDecode(tokenB), "a destroyed extras encoder must leave nothing decodable");
}

void TestColumnEncoderContext::emptyColumnNameIsNeverRemovedFromRScript()
{
	//A nameless column (columns are inserted before they are named, so a concurrent reader can
	//observe one) must never be "removed" from an R script: std::string::find("") matches at
	//every position, so this used to rewrite the entire script with stop('column  was removed
	//...') calls - the filter-mangling bug.
	QCOMPARE(ColumnEncoder::removeColumnNamesFromRScript("contBinom == \"0\"", {""}),
			 std::string("contBinom == \"0\""));

	//Removing a really existing column still produces the designed stop-call breaker.
	QCOMPARE(ColumnEncoder::removeColumnNamesFromRScript("contBinom == \"0\" && V1 > 2", {"V1"}),
			 std::string("contBinom == \"0\" && stop('column V1 was removed from this RScript') > 2"));
}
