#include "compareresults.h"
#include <QXmlStreamReader>
#include <stack>
#include <iostream>
#include "log.h"
#include <QFile>
#include <QTextStream>
#include <QFileInfo>
#include <QtGlobal>
#include "analysis/analyses.h"

namespace resultXmlCompare
{

compareResults * compareResults::singleton = nullptr;

compareResults * compareResults::theOne()
{
	if(singleton == nullptr)
		singleton = new compareResults();

	return singleton;
}

void compareResults::sanitizeHtml(QString & result)
{
	// If there are other elements that need to be replaced this function probably should be rewritten somewhat intelligently with a map or a vector or something.

	std::vector<std::pair<QString, QString>> replacers (
		{
			std::make_pair("&nbsp;",						" "),
			std::make_pair("&tau;",							"tau"),
			std::make_pair("<br>",							"\n"),
			std::make_pair("&qout;Segoe UI&qout;",			""), //Why are we replacing these fonts anyway?
			std::make_pair("&qout;Helvetica Neue&qout;",	""),
			std::make_pair("&qout;Lucida Grande&qout;",		"")
		});

	for(auto & p : replacers)
		result = result.replace(p.first, p.second);

	//The exported results HTML uses HTML named entities (&times;, &alpha;, ...).
	//QXmlStreamReader only knows the XML five plus numeric references, so an
	//undeclared entity makes it error out and silently truncate the rest of the
	//document (which looked like "new export has 3 of 11 tables" in the
	//comparison). Decode the common named entities to their unicode characters
	//before parsing; numeric (&#...;) and the XML five are already valid.
	static const std::vector<std::pair<QString, QString>> entities(
		{
			std::make_pair("&Alpha;",		"\u0391"), std::make_pair("&Beta;",			"\u0392"),
			std::make_pair("&Gamma;",		"\u0393"), std::make_pair("&Delta;",		"\u0394"),
			std::make_pair("&Epsilon;",		"\u0395"), std::make_pair("&Zeta;",			"\u0396"),
			std::make_pair("&Eta;",			"\u0397"), std::make_pair("&Theta;",		"\u0398"),
			std::make_pair("&Iota;",		"\u0399"), std::make_pair("&Kappa;",		"\u039A"),
			std::make_pair("&Lambda;",		"\u039B"), std::make_pair("&Mu;",			"\u039C"),
			std::make_pair("&Nu;",			"\u039D"), std::make_pair("&Xi;",			"\u039E"),
			std::make_pair("&Omicron;",		"\u039F"), std::make_pair("&Pi;",			"\u03A0"),
			std::make_pair("&Rho;",			"\u03A1"), std::make_pair("&Sigma;",		"\u03A3"),
			std::make_pair("&Tau;",			"\u03A4"), std::make_pair("&Upsilon;",		"\u03A5"),
			std::make_pair("&Phi;",			"\u03A6"), std::make_pair("&Chi;",			"\u03A7"),
			std::make_pair("&Psi;",			"\u03A8"), std::make_pair("&Omega;",		"\u03A9"),
			std::make_pair("&alpha;",		"\u03B1"), std::make_pair("&beta;",			"\u03B2"),
			std::make_pair("&gamma;",		"\u03B3"), std::make_pair("&delta;",		"\u03B4"),
			std::make_pair("&epsilon;",		"\u03B5"), std::make_pair("&zeta;",			"\u03B6"),
			std::make_pair("&eta;",			"\u03B7"), std::make_pair("&theta;",		"\u03B8"),
			std::make_pair("&iota;",		"\u03B9"), std::make_pair("&kappa;",		"\u03BA"),
			std::make_pair("&lambda;",		"\u03BB"), std::make_pair("&mu;",			"\u03BC"),
			std::make_pair("&nu;",			"\u03BD"), std::make_pair("&xi;",			"\u03BE"),
			std::make_pair("&omicron;",		"\u03BF"), std::make_pair("&pi;",			"\u03C0"),
			std::make_pair("&rho;",			"\u03C1"), std::make_pair("&sigmaf;",		"\u03C2"),
			std::make_pair("&sigma;",		"\u03C3"), std::make_pair("&tau;",			"\u03C4"),
			std::make_pair("&upsilon;",		"\u03C5"), std::make_pair("&phi;",			"\u03C6"),
			std::make_pair("&chi;",			"\u03C7"), std::make_pair("&psi;",			"\u03C8"),
			std::make_pair("&omega;",		"\u03C9"),
			std::make_pair("&infin;",		"\u221E"), std::make_pair("&plusmn;",		"\u00B1"),
			std::make_pair("&times;",		"\u00D7"), std::make_pair("&divide;",		"\u00F7"),
			std::make_pair("&ne;",			"\u2260"), std::make_pair("&le;",			"\u2264"),
			std::make_pair("&ge;",			"\u2265"), std::make_pair("&asymp;",		"\u2248"),
			std::make_pair("&sim;",			"\u223C"), std::make_pair("&cong;",			"\u2245"),
			std::make_pair("&prop;",		"\u221D"), std::make_pair("&prime;",		"\u2032"),
			std::make_pair("&Prime;",		"\u2033"), std::make_pair("&middot;",		"\u00B7"),
			std::make_pair("&lowast;",		"\u2217"), std::make_pair("&radic;",		"\u221A"),
			std::make_pair("&sum;",			"\u2211"), std::make_pair("&prod;",			"\u220F"),
			std::make_pair("&int;",			"\u222B"), std::make_pair("&part;",			"\u2202"),
			std::make_pair("&nabla;",		"\u2207"), std::make_pair("&forall;",		"\u2200"),
			std::make_pair("&exist;",		"\u2203"), std::make_pair("&empty;",		"\u2205"),
			std::make_pair("&isin;",		"\u2208"), std::make_pair("&notin;",		"\u2209"),
			std::make_pair("&ni;",			"\u220B"), std::make_pair("&cap;",			"\u2229"),
			std::make_pair("&cup;",			"\u222A"), std::make_pair("&sub;",			"\u2282"),
			std::make_pair("&sup;",			"\u2283"), std::make_pair("&sube;",			"\u2286"),
			std::make_pair("&supe;",		"\u2287"), std::make_pair("&oplus;",		"\u2295"),
			std::make_pair("&otimes;",		"\u2297"), std::make_pair("&perp;",			"\u22A5"),
			std::make_pair("&sdot;",		"\u22C5"), std::make_pair("&and;",			"\u2227"),
			std::make_pair("&or;",			"\u2228"), std::make_pair("&there4;",		"\u2234"),
			std::make_pair("&mdash;",		"\u2014"), std::make_pair("&ndash;",		"\u2013"),
			std::make_pair("&hellip;",		"\u2026"), std::make_pair("&lsquo;",		"\u2018"),
			std::make_pair("&rsquo;",		"\u2019"), std::make_pair("&ldquo;",		"\u201C"),
			std::make_pair("&rdquo;",		"\u201D"), std::make_pair("&laquo;",		"\u00AB"),
			std::make_pair("&raquo;",		"\u00BB"), std::make_pair("&bull;",			"\u2022"),
			std::make_pair("&dagger;",		"\u2020"), std::make_pair("&Dagger;",		"\u2021"),
			std::make_pair("&permil;",		"\u2030"), std::make_pair("&larr;",			"\u2190"),
			std::make_pair("&uarr;",		"\u2191"), std::make_pair("&rarr;",			"\u2192"),
			std::make_pair("&darr;",		"\u2193"), std::make_pair("&harr;",			"\u2194"),
			std::make_pair("&deg;",			"\u00B0"), std::make_pair("&sup2;",			"\u00B2"),
			std::make_pair("&sup3;",		"\u00B3"), std::make_pair("&frac12;",		"\u00BD"),
			std::make_pair("&frac14;",		"\u00BC"), std::make_pair("&frac34;",		"\u00BE"),
			std::make_pair("&micro;",		"\u00B5"), std::make_pair("&para;",			"\u00B6"),
			std::make_pair("&sect;",		"\u00A7"), std::make_pair("&trade;",		"\u2122")
		});

	for(auto & e : entities)
		result = result.replace(e.first, e.second);
}

void compareResults::setOriginalResult(QString result)
{
	originalResultExport  = result;
	sanitizeHtml(originalResultExport);
}

void compareResults::setRefreshResult(QString result)
{
	refreshedResultExport = result;
	sanitizeHtml(refreshedResultExport);
}

bool compareResults::checkForAnalysisError()
{
	Analyses::analyses()->applyToSome([&](Analysis * a) -> bool
	{
		if(a->status() == Analysis::Status::FatalError || a->status() == Analysis::Status::ValidationError)
		{
			_analysisHadError = true;
			return false;
		}
		else
			return true;
	});

	return _analysisHadError;
}

result compareResults::convertXmltoResultStruct(const QString &  resultXml)
{
	QXmlStreamReader xml(resultXml);

	enum class stateType { nothing, result, table, head, body, foot, row, headercell, bodycell, h2 };

	typedef QXmlStreamReader::TokenType ttype;
	typedef std::stack<stateType>		typeStack;

	result res;
	typeStack levels;
	levels.push(stateType::result);

	auto curLinePos = [&](){ return "(line: " + std::to_string(xml.lineNumber()) + " col: " + std::to_string(xml.columnNumber()) + ")"; };
	auto curBlock	= [&]()
	{
		typeStack		levelCopy			= levels;
		tableBlock *	returnMe			= res.curTable().body(); // body is default

		auto			checkSaveAndPopTop	= [&](stateType checkMe)
		{
			bool	isType = levelCopy.top() == checkMe;

			if(isType)
				levelCopy.pop();
			return isType;
		};

		checkSaveAndPopTop(stateType::headercell);
		checkSaveAndPopTop(stateType::bodycell);
		checkSaveAndPopTop(stateType::row);

		if(levelCopy.top() == stateType::head)
			returnMe = res.curTable().head();
		else if(levelCopy.top() == stateType::foot)
			returnMe = res.curTable().foot();

		return returnMe;
	};

	auto topIs = [&](stateType checkMe) { return levels.top() == checkMe; };

	while (!xml.atEnd())
	{
		switch(xml.readNext())
		{
		case ttype::StartElement:
		{
			auto elementName = xml.name().toString().toStdString();

			if(elementName == "table")
			{
				res.genTable();
				levels.push(stateType::table);
			}

			if(elementName == "thead")
			{
				if(!topIs(stateType::table))
					std::cerr << "found table head " << curLinePos() << " outside of table!" << std::endl;

				levels.push(stateType::head);
			}

			if(elementName == "tbody")
			{
				if(!topIs(stateType::table))
					std::cerr << "found table body " << curLinePos() << " outside of table!" << std::endl;

				levels.push(stateType::body);
			}

			if(elementName == "tfoot")
			{
				if(!topIs(stateType::table))
					std::cerr << "found table footer " << curLinePos() << " outside of footer!" << std::endl;

				levels.push(stateType::foot);
			}

			if(elementName == "tr")
			{
				if(!(topIs(stateType::head) || topIs(stateType::body) || topIs(stateType::foot)))
					std::cerr << "found row " << curLinePos() << " outside of table head, body or footer!" << std::endl;

				levels.push(stateType::row);

				curBlock()->genRow();
			}

			if(elementName == "th")
			{
				if(!topIs(stateType::row))
					std::cerr << "found headercell " << curLinePos() << " outside of row!" << std::endl;

				levels.push(stateType::headercell);

				curBlock()->curRow().genHeaderCell();
			}

			if(elementName == "td")
			{
				if(!topIs(stateType::row))
					std::cerr << "found bodycell " << curLinePos() << " outside of row!" << std::endl;

				levels.push(stateType::bodycell);

				curBlock()->curRow().genBodyCell();
			}

			if(elementName == "h2")
				levels.push(stateType::h2);
			break;
		}

		case ttype::Characters:
			if(!xml.isWhitespace())
			{
				std::string text(xml.text().toString().trimmed().toStdString());

				if(topIs(stateType::h2))
					if(text == "error")
						res.setError();

				if(topIs(stateType::headercell) || topIs(stateType::bodycell))
				{
					tableBlock * curBlk = curBlock();
					curBlk->curRow().curCell().addToValue(text);
				}
			}
			break;

		case ttype::EndElement:
		{
			auto elementName = xml.name().toString().toStdString();

			if(elementName == "th")
			{
				if(!topIs(stateType::headercell))
					std::cerr << "found end of headercell " << curLinePos() << " outside of headercell!" << std::endl;
				levels.pop();
			}

			if(elementName == "td")
			{
				if(!topIs(stateType::bodycell))
					std::cerr << "found end of bodycell " << curLinePos() << " outside of bodycell!" << std::endl;
				levels.pop();
			}

			if(elementName == "tr")
			{
				if(!topIs(stateType::row))
					std::cerr << "found end of row " << curLinePos() << " outside of row!" << std::endl;
				levels.pop();
			}

			if(elementName == "thead")
			{
				if(!topIs(stateType::head))
					std::cerr << "found table head " << curLinePos() << " outside of table!" << std::endl;
				levels.pop();
			}

			if(elementName == "tbody")
			{
				if(!topIs(stateType::body))
					std::cerr << "found end of body of table " << curLinePos() << " outside of body!" << std::endl;
				levels.pop();
			}

			if(elementName == "tfoot")
			{
				if(!topIs(stateType::foot))
					std::cerr << "found end of footer of table " << curLinePos() << " outside of footer!" << std::endl;
				levels.pop();
			}

			if(elementName == "table")
			{
				if(!topIs(stateType::table))
					std::cerr << "found end of table " << curLinePos() << " outside of table!" << std::endl;
				levels.pop();
			}

			if(elementName == "h2")
			{
				if(!topIs(stateType::h2))
					std::cerr << "found end of h2 " << curLinePos() << " outside of h2" << std::endl;
				levels.pop();
			}
			break;
		}

		default:
			//ignore
			break;
		}
		
		if(xml.hasError())
		{
			std::cerr << "xml hadError at (line=" << xml.lineNumber() << ", col=" << xml.columnNumber() << ", slice=" << resultXml.sliced(xml.characterOffset(), std::min(10, int(resultXml.size() - xml.characterOffset()))) << ") : " << xml.errorString().toStdString() << "!" << std::endl;
			//const char * xmlDivider = "<---------------------------------------------------------------------------------------------------------------------------------------------------------------------->\n";
			//std::cerr << "broken XML:\n" << xmlDivider << resultXml.toStdString() << xmlDivider << std::endl;
		}
	}

	return res;
}

bool compareResults::compare()
{
	return compare(originalResultExport, refreshedResultExport);
}

bool compareResults::compare(const QString & resultOld, const QString & resultNew)
{
	ranCompare = true;

	//Debug aid for the testmode: dump both sides of the comparison to disk so a
	//parse error in the (very large) results HTML can actually be inspected.
	if(!qEnvironmentVariableIsEmpty("JASP_COMPARE_DUMP"))
	{
		const QString dir = qEnvironmentVariable("JASP_COMPARE_DUMP");
		QFile oldDump(dir + "/compare-old.html"), newDump(dir + "/compare-new.html");
		if(oldDump.open(QIODevice::WriteOnly | QIODevice::Truncate)) oldDump.write(resultOld.toUtf8());
		if(newDump.open(QIODevice::WriteOnly | QIODevice::Truncate)) newDump.write(resultNew.toUtf8());
	}

	std::cout << "Old result conversion:" << std::endl;
	/*QFile file("out.txt");
	if (!file.open(QIODevice::WriteOnly | QIODevice::Text))
		return false;
	QFileInfo fileInfo(file);
	QString path = fileInfo.absolutePath();

	QTextStream out(&file);
	out << "hallo";
	out << "Old result:\n" << resultOld << "\n";
	out << "Old result conversion:" << "\n"; */
	
	result oldRes = convertXmltoResultStruct(resultOld);
	std::cout << "\nConverted to:\n" << oldRes.toString() << "" << std::endl;
	//out << "\nConverted to:\n" << tq(oldRes.toString()) << "\n\n----------------------\n\n";

	std::cout << "New result conversion:" << std::endl;
	//out << "New result\n" << resultNew << "\n" << "\n";
	//out << "New result conversion:" << "\n";
	result newRes = convertXmltoResultStruct(resultNew);
	std::cout << "\nConverted to:\n" << newRes.toString() << "" << std::endl;
	//out << "\nConverted to:\n" << tq(newRes.toString()) << "\n";
	//file.close();

	succes = oldRes == newRes;

	std::stringstream compareConclusion;
	compareConclusion << "The results are " << (succes ? "the same!" : "different...") << "\n";

	if(!succes)
		compareConclusion << oldRes.diffToString(newRes) << "\n";

	std::cerr  << compareConclusion.str() << std::endl;
	Log::log() << compareConclusion.str();
	return succes;
}


}
