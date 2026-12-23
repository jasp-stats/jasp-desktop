//
// Copyright (C) 2013-2018 University of Amsterdam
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

#include "rsyntaxhighlighter.h"
#include "columnrefclassifier.h"
#include "workspace.h"

RSyntaxHighlighter::RSyntaxHighlighter(QTextDocument *parent, VariableInfo * varInfo)
	: QSyntaxHighlighter(parent), VariableInfoConsumer(nullptr), _textDocument(parent)
{
	if(!varInfo)
	{
		DataSet * shownDataSet = Workspace::singleton() ? Workspace::singleton()->shownDataSet() : nullptr;
		varInfo = shownDataSet ? shownDataSet->shownFilter()->varInfo() : nullptr; //may stay null if no live dataset: VariableInfoConsumer guards on it
	}
	setVarInfo(varInfo);

	HighlightingRule rule;
	
	// most of these R regExp are copied from: https://github.com/PrismJS/prism/blob/master/components/prism-r.js
	// the order of rules is most important here and should adjust to fix some parser bugs.


	// variables
	_variableFormat.setToolTip("variable");
	rule.pattern = QRegularExpression(R"(\b\w*\b)");
	rule.format = _variableFormat;
	_highlightingRules.append(rule);

	// string
	_stringFormat.setForeground(Qt::darkGreen);
	rule.pattern = QRegularExpression(R"(([`'"])(?:\\.|(?!\1)[^\\\r\n])*\1)");
	rule.format = _stringFormat;
	_highlightingRules.append(rule);

	// keyword
	// keyword: reserved words (if, for, etc.) from function names (abs, lm, etc.).
	QStringList reservedWords;
	reservedWords << "NA" << "NA_character_" << "NA_complex_" << "NA_integer_" << "NA_real_" << "NULL" 
								<< "break" << "else" << "for" << "function" << "if" << "in" << "next" << "repeat" << "while";
	
	// process reserved words (normal matching)
	_keywordFormat.setForeground(QColor(0, 150, 200));
	rule.pattern = QRegularExpression(R"(\b(?:)" + reservedWords.join('|') + R"()\b)");
	rule.format = _keywordFormat;
	_highlightingRules.append(rule);
	
	// keyword: function names. This is a cosmetic vocabulary of the functions users tend to
	//call in filters and computed columns (it used to be the R function whitelist, which the
	//engine sandbox made redundant); it only drives highlighting, nothing may run because of it.
	static const QStringList functionList = {
		"AIC", "Arg", "Conj", "Im", "Mod", "NCOL", "Re", "abs", "acos", "aggregate", "anova", "aov",
		"apply", "approx", "array", "as.Date", "as.POSIXct", "as.array", "as.character", "as.complex",
		"as.data.frame", "as.difftime", "as.logical", "as.numeric", "as.factor", "as.list", "as.integer",
		"asin", "atan", "atanh", "atan2", "attr", "attributes", "BoxCox", "BoxCoxAuto", "binom.test",
		"by", "c", "cat", "cbind", "choose", "class", "coef", "colMeans", "colSums", "colsum",
		"convolve", "cor", "cos", "cummax", "cummin", "cumprod", "cumsum", "cut", "data.frame",
		"density", "deviance", "df.residual", "diag", "diff", "difftime", "dim", "dimnames", "exp",
		"expand.grid", "factor", "fft", "filter", "fitted", "fishZ", "for", "format", "function", "gl",
		"glm", "gregexpr", "grep", "grepl", "gsub", "if", "ifelse", "ifElse", "intersect", "ISOdate",
		"ISOdatetime", "invBoxCox", "invFishZ", "invLogit", "is.array", "is.character", "is.complex",
		"is.data.frame", "is.element", "is.logical", "is.na", "is.null", "is.numeric", "Johnson", "lag",
		"lapply", "length", "levels", "library", "list", "local", "logit", "lm", "loess", "log", "log2",
		"log10", "logb", "logLik", "ls", "ls.srt", "match", "matrix", "max", "mean", "median", "merge",
		"methods", "min", "months", "mvfft", "na.fail", "na.omit", "nchar", "ncol", "names", "nlm",
		"nls", "nrow", "optim", "pairwise.t.test", "paste", "paste0", "pmatch", "pmax", "pmin", "poly",
		"powerTransform", "powerTransformAuto", "power.t.test", "predict", "print", "prod",
		"prop.table", "prop.test", "quantile", "quarters", "range", "rank", "rbeta", "rbind", "rbinom",
		"rcauchy", "rchisq", "regexec", "regexpr", "rep", "replicate", "reshape", "residuals", "return",
		"rev", "rexp", "rf", "rgamma", "rgeom", "rhyper", "rlnorm", "rlogis", "rnbinom", "rnorm",
		"round", "rowMeans", "rowSums", "rowsum", "rpois", "rt", "runif", "rweibull", "rwilcox",
		"sample", "scale", "sd", "seq", "setdiff", "setequal", "sin", "sign", "solve", "sort",
		"spline", "sprintf", "sqrt", "stack", "str", "strftime", "strptime", "strsplit", "sub", "subset",
		"substr", "sum", "summary", "t", "t.test", "table", "tan", "tanh", "tapply", "tolower",
		"toString", "toupper", "trimws", "unclass", "union", "unique", "unstack", "var",
		"weighted.mean", "weekdays", "which", "which.max", "which.min", "xtabs", "YeoJohnson",
		"YeoJohnsonAuto", ".setColumnDataAsScale", ".setColumnDataAsOrdinal", ".setColumnDataAsNominal",
		".setColumnDataAsNominalText",
		"function", "stop",
		// Registry additions (scriptconstructorregistry.cpp): the constructors' vocabulary must
		// highlight in the R code view too. Cosmetic: highlighting only, the engine sandbox gates
		// what actually runs.
		"startsWith", "endsWith", "floor", "ceiling", "trunc", "signif", "IQR", "droplevels", "relevel",
		"normalDist", "tDist", "chiSqDist", "fDist", "binomDist", "negBinomDist", "geomDist",
		"poisDist", "integerDist", "betaDist", "unifDist", "gammaDist", "expDist", "logNormDist",
		"weibullDist",
		"replaceNA",
		//Some distribution related stuff:
		"dbeta",		"pbeta",		"qbeta",		"rbeta",
		"dbinom",		"pbinom",		"qbinom",		"rbinom",
		"dcauchy",		"pcauchy",		"qcauchy",		"rcauchy",
		"dchisq",		"pchisq",		"qchisq",		"rchisq",
		"dexp",			"pexp",			"qexp",			"rexp",
		"df",			"pf",			"qf",			"rf",
		"dgamma",		"pgamma",		"qgamma",		"rgamma",
		"dgeom",		"pgeom",		"qgeom",		"rgeom",
		"dhyper",		"phyper",		"qhyper",		"rhyper",
		"dlnorm",		"plnorm",		"qlnorm",		"rlnorm",
		"dmultinom",	"pmultinom",	"qmultinom",	"rmultinom",
		"dnbinom",		"pnbinom",		"qnbinom",		"rnbinom",
		"dnorm",		"pnorm",		"qnorm",		"rnorm",
		"dpois",		"ppois",		"qpois",		"rpois",
		"dt",			"pt",			"qt",			"rt",
		"dunif",		"punif",		"qunif",		"runif",
		"dweibull",		"pweibull",		"qweibull",		"rweibull",
		"dsignrank",	"psignrank",	"qsignrank",	"rsignrank",
		"zScores",
		"hasSubstring",
		"pbirthday",
		"ptukey",
		"dwilcox",
		"switch",
		"rowMean",			"rowMeanNaRm",
		"rowSum",			"rowSumNaRm",
		"rowSD",			"rowSDNaRm",
		"rowVariance",		"rowVarianceNaRm",
		"rowCovariance",
		"rowCorrelation",
		"rowMedian",		"rowMedianNaRm",
		"rowMin",			"rowMinNaRm",
		"rowMax",			"rowMaxNaRm",
		"row.names", "rownames", "colnames"
#ifdef JASP_DEBUG
		,"Sys.sleep", ".crashPlease", "stringi::stri_enc_mark", "stringi::stri_enc_toutf8", "Encoding"
#endif
	};

	// use Lookahead: Optional spaces and left parentheses are required.
	QString functionPattern = R"(\b(?:)" + functionList.join('|') + R"()(?=\s*\())";
	
	// _keywordFormat.setForeground(QColor(0, 150, 200));
	rule.pattern = QRegularExpression(functionPattern);
	rule.format = _keywordFormat;
	_highlightingRules.append(rule);

	// boolean and special number
	_booleanFormat.setForeground(Qt::darkMagenta);
	rule.pattern = QRegularExpression(R"(\b(?:FALSE|TRUE|Inf|NaN)\b)");
	rule.format = _booleanFormat;
	_highlightingRules.append(rule);

	// number
	_numberFormat.setForeground(Qt::darkMagenta);
	rule.pattern = QRegularExpression(R"((?:\b0x[\dA-Fa-f]+(?:\.\d*)?|\b\d+(?:\.\d*)?|\B\.\d+)(?:[EePp][+-]?\d+)?[iL]?)");
	rule.format = _numberFormat;
	_highlightingRules.append(rule);

	// punctuation
	_punctuationFormat.setForeground(Qt::darkYellow);
	rule.pattern = QRegularExpression(R"([(){}\[\],;])");
	rule.format = _punctuationFormat;
	_highlightingRules.append(rule);
	
	// operators
	_operatorFormat.setForeground(QColor(200, 50, 50));
	rule.pattern = QRegularExpression(
			R"(->?>?)"					// -> ->>
			R"(|<(?:=|<?-)?)"		// < <= <- <<=
			R"(|[>=!]=?)"				// > >= = == ! !=
			R"(|::?)"						// : ::
			R"(|&&?)"						// & &&
			R"(|\|(?:\||>)?)"		// | || |>
			R"(|[+*\/^$@~])"		// Arithmetic and others
			R"(|%[^%\s]*%)"			// %in% %% %/% %>% %<>%
			R"(|\\)"						// R4.1+ lambda
	);
	rule.format = _operatorFormat;
	_highlightingRules.append(rule);

	// comments
	_commentFormat.setForeground(Qt::darkGray);
	_commentFormat.setFontItalic(true);
	_commentRule.pattern = QRegularExpression(R"(#[^\n]*)");
	_commentRule.format = _commentFormat;
	
	// columns
	_columnFormat.setForeground(QColor(0, 92, 197));
	_columnFormat.setFontItalic(true);
}




void RSyntaxHighlighter::refreshColumnRefState()
{
	// The reference catalog's context is the filter being edited (Workspace::shownFilter):
	// it decides which bare "Row" and which short-form chains are valid right now. Without a
	// shown filter there is no context (-1) and only the per-dataset chains remain.
	int contextFilterId = -1;
	if(Workspace * ws = Workspace::singleton())
		if(Filter * filter = ws->shownFilter())
			contextFilterId = filter->id();

	_columnRefs.refresh(contextFilterId, requestInfo(varInfoType::VariableNames).toStringList());
}

void RSyntaxHighlighter::highlightBlock(const QString &text)
{
	// Column-reference state is cached (per session, one workspace sweep per refresh - never
	// per token or per line): refreshed on the VariableInfo signals, on setVarInfo, and here
	// whenever the shown filter - the catalog's context - changed under us.
	int contextFilterId = -1;
	if(Workspace * ws = Workspace::singleton())
		if(Filter * filter = ws->shownFilter())
			contextFilterId = filter->id();
	if(!_columnRefs.isValid() || contextFilterId != _columnRefs.contextFilterId())
		refreshColumnRefState();

	// Should apply all standard syntax rules first!
	for (const HighlightingRule & rule : _highlightingRules)
		applyRule(text, rule);

	setStringsFormat(text, '"');
	setStringsFormat(text, '\'');
	setStringsFormat(text, '`');

	// Match complete R symbols, skipping strings and comments. Column names are
	// literal names, so regex metacharacters in them must not affect matching.
	// Classification goes through ColumnRefClassifier (the exact oracles the engine resolves
	// references with), so a token only highlights when it actually resolves.
	static const QRegularExpression tokens(R"(#[^\n]*|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|(`(?:\\.|[^`\\])*`(?:\.(?:scale|ordinal|nominal))?)|([\p{L}_.][\p{L}\p{N}_.]*))");
	auto matches = tokens.globalMatch(text);
	while (matches.hasNext())
	{
		const auto match = matches.next();
		QString name = match.captured(1).isEmpty() ? match.captured(2) : match.captured(1);
		if (name.isEmpty())
			continue;

		if (_columnRefs.classify(name) != ColumnRefKind::None)
			setFormat(match.capturedStart(), match.capturedLength(), _columnFormat);
	}

	applyRule(text, _commentRule);
}

void RSyntaxHighlighter::setStringsFormat(const QString &text, QChar c)
{
	int start = -1;
	for (int i = 0; i < text.size(); ++i)
	{
		if (text[i] == c && (i == 0 || text[i - 1] != '\\'))
		{
			if (start == -1)
				start = i;
			else
			{
				setFormat(start, i - start + 1, _stringFormat);
				start = -1;
			}
		}
	}
}

void RSyntaxHighlighter::applyRule(const QString & text, const QRegularExpression & pattern, const QTextCharFormat & format)
{
	QRegularExpressionMatchIterator matchIterator = pattern.globalMatch(text);

	while (matchIterator.hasNext())
	{
		QRegularExpressionMatch match = matchIterator.next();
		setFormat(match.capturedStart(), match.capturedLength(), format);
	}
}

void RSyntaxHighlighter::setVarInfo(VariableInfo *info)
{
	VariableInfo * current = VariableInfoConsumer::varInfo();
	if (current == info)
		return;
	
	VariableInfoConsumer::setVarInfo(info);
	
	if (info)
	{
		connect(info, &VariableInfo::variableNamesChanged,	this,	&RSyntaxHighlighter::handleNamesChanged,		Qt::UniqueConnection);
		connect(info, &VariableInfo::rowCountChanged,				this,	&RSyntaxHighlighter::handleRowCountChanged,	Qt::UniqueConnection);
	}
  
  refreshColumnRefState();	//the provider changed: its VariableNames and the shown-filter context too
  rehighlight();
  emit varInfoChanged();
}

RSyntaxHighlighterQuick::RSyntaxHighlighterQuick(QQuickItem *parent)
	: QQuickItem(parent)	
{

}

void RSyntaxHighlighterQuick::setTextDocument(QQuickTextDocument *textDocument) 
{
	if(_textDocument == textDocument)	
		return;
	
	_textDocument = textDocument;
	
	if(_textDocument)
	{
		_highlighter = new RSyntaxHighlighter(_textDocument->textDocument(), _varInfo);
		connect(_highlighter, &RSyntaxHighlighter::varInfoChanged,	this, &RSyntaxHighlighterQuick::varInfoChanged);
	}
	
	emit textDocumentChanged();
}

VariableInfo *RSyntaxHighlighterQuick::varInfo() const
{
	return !_highlighter ? _varInfo : _highlighter->varInfo();
}

void RSyntaxHighlighterQuick::setVarInfo(VariableInfo *newVarInfo)
{
	if(_highlighter)
	{
		if(_highlighter->varInfo() == newVarInfo)
			return;

		_highlighter->setVarInfo(newVarInfo);
		return;
	}
	
	if (_varInfo == newVarInfo)
		return;

	_varInfo = newVarInfo;
	emit varInfoChanged();
	
	
}
