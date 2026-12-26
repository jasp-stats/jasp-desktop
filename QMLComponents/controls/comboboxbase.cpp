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

#include "comboboxbase.h"
#include "analysisform.h"
#include "log.h"
#include "jasptheme.h"

ComboBoxBase::ComboBoxBase(QQuickItem* parent)
	: JASPListControl(parent), BoundControlBase(this)
{
	_controlType = ControlType::ComboBox;
	_hasUserInteractiveValue = true;
}

void ComboBoxBase::bindTo(const Json::Value& value)
{
	_model->sourceTermsReset();

	Json::Value valuePart = _isValueWithTypes(value) ? value["value"] : value;
	std::string selectedValue = _scalarAsString(valuePart);

	const Terms& terms = _model->terms();
	int index = -1;

	//A bound value the model cannot serve yet stays pending, never rewritten.
	//bindTo fully recomputes the pending state, so a value waiting from an earlier bind (or an
	//earlier analysis in this form) can never leak into this one.
	_unusedInitialValue	= "";
	_valueAwaitsModel	= false;

	if (terms.size() > 0)
	{
		if (selectedValue.empty())	index = 0;
		else
		{
			index = terms.indexOfValue(tq(selectedValue));

			if (index == -1)
			{
				// Buggy situation: the value is not one of the available values of the DropDown.
				// This might happen with a corrupted JASP file, or an old bug like https://github.com/jasp-stats/jasp-test-release/issues/1836
				// Try to find a label equals to the selectedValue.
				index = terms.indexOfLabel(tq(selectedValue));
			}

			if (index == -1)
			{
				if (!_keepMissingValue)
					addControlError(tr("Unknown option %1 in DropDown %2").arg(tq(selectedValue)).arg(name()));

				// Snapping to index 0 here used to rewrite the option and push the coerced
				// value into whatever the control drives, silently destroying what the file
				// saved (the classic hit: a reopened multi-dataset selection naming a filter
				// the dropdown offers only a moment later). Show the error and
				// keep the value pending instead: the combo stays blank, the option keeps
				// the value as it came in, and termsChangedHandler() binds it for real (and
				// clears the error) the moment the model can serve it.
				_unusedInitialValue	= selectedValue;
				_valueAwaitsModel	= true;
			}
		}
	}
	else if (!selectedValue.empty())
		// The control is bound with a value, but its model is empty.
		// Probably the values are set with a direct reference of a property of another control, like varList.levels, and this control is not yet initialized.
		// (as the combobox has no direct reference to the varList self, it cannot add a dependency in _depends).
		// So keep this value, and use it if the model is reset during the initialization of the form.
		_unusedInitialValue = selectedValue;

	_setCurrentProperties(index, !_valueAwaitsModel);

	_resetItemWidth();

	if (_valueAwaitsModel)
		// The option must keep what the file saved while the value waits for a model that can
		// serve it; writing the empty _currentValue here would destroy it just like the old
		// coercion to entry 0 did.
		BoundControlBase::bindTo(value);
	else if (_control->encodeValue())
	{
		Json::Value newValue(Json::objectValue);
		Json::Value type = _isValueWithTypes(value) ? value["types"] : Json::nullValue;
		std::string currentValue = fq(_currentValue);
		newValue["value"] = currentValue;
		newValue["types"] = (currentValue != selectedValue || type.isNull()) ? _findType(currentValue) : type;
		BoundControlBase::bindTo(newValue);
	}
	else
		BoundControlBase::bindTo(fq(_currentValue));
}

int ComboBoxBase::_getStartIndex() const
{
	const Terms & terms = _model->terms();

	if (!startValue().isEmpty())			return terms.indexOfValue(startValue());
	if (currentIndex() != -1)				return currentIndex();
	if (!currentValue().isEmpty())			return terms.indexOfValue(currentValue());
	if (!currentLabel().isEmpty())			return terms.indexOfLabel(currentLabel());
	return -1;
}

Json::Value ComboBoxBase::createJson() const
{
	return _jsonOfIndex(_getStartIndex());
}

Json::Value ComboBoxBase::_jsonOfIndex(int index) const
{
	const Terms & terms = _model->terms();

	if (terms.size() == 0)									index = -1;
	else if (index == -1 || (index >= int(terms.size())))	index = 0;
	
	std::string selected = index >= 0 ? fq(terms[size_t(index)].value()) : "";
	
	if (_control->encodeValue())
	{
		Json::Value json(Json::objectValue);
		json["value"] = selected;
		json["types"] = _findType(selected);
		return json;
	}
	else
		return selected;
}

// A DropDown stores its value as a string, but R syntax (and jaspTools) naturally give a numeric
// value as a number (`quantilesType = 3`): accept it, as the string the values of the DropDown are matched with.
bool ComboBoxBase::isJsonValid(const Json::Value &optionValue) const
{
	auto isScalar = [](const Json::Value & v) { return v.isString() || v.isNumeric(); };

	return isScalar(optionValue) ||
		(optionValue.type() == Json::objectValue && optionValue.isMember("value") && isScalar(optionValue["value"]));
}

// The string a value of the DropDown is compared with: jsoncpp's asString() writes a real 3 as "3.0",
// which matches no value, so an integral number is written as an integer.
std::string ComboBoxBase::_scalarAsString(const Json::Value &value)
{
	if (value.isString())	return value.asString();
	if (!value.isNumeric())	return "";
	if (value.isInt64())	return std::to_string(value.asInt64());
	if (value.isUInt64())	return std::to_string(value.asUInt64());

	return QString::number(value.asDouble(), 'g', 15).toStdString();
}

// the combo holds ONE selected variable, so the sidecar is a scalar (schema:
//BoundControlTerms::createFilterIds): the selected model term's own filterId when it is qualified
//(the list re-stamps it on host changes), else the option's host filter - exactly
//the id the host's sidecar node carries for this value - else null (non-aware/hostless: no sidecar, as today).
Json::Value ComboBoxBase::createFilterIds() const
{
	if (!encodeValue())
		return Json::nullValue;

	int id = -1;

	if (_model)
	{
		const Terms &	terms	= _model->terms();
		const int		index	= _getStartIndex();

		if (index >= 0 && index < int(terms.size()))
			id = terms[size_t(index)].filterId();
	}

	if (id < 0)
		id = generatedHostFilterId();

	return id >= 0 ? Json::Value(id) : Json::nullValue;
}

void ComboBoxBase::setUp()
{
	JASPListControl::setUp();

	_model->sourceTermsReset();

	connect(this,	&ComboBoxBase::activated,					this,	&ComboBoxBase::activatedSlot);
	connect(this,	&JASPListControl::addEmptyValueChanged,		this,	[this] () { _model->sourceTermsReset(); }	);
	connect(this,	&ComboBoxBase::currentIndexChanged,			this,	[this] () { _setCurrentProperties(currentIndex()); } ); // Case when currentIndex is changed in QML
	connect(this,	&ComboBoxBase::currentValueChanged,			this,	[this] () { if (containsVariables()) checkLevelsConstraints(); } );

	if (form())
	{
		connect(form(), &AnalysisForm::languageChanged,			this,	[this] () { _model->sourceTermsReset(); }	);
		connect(form(), &AnalysisForm::analysisChanged,			this,	[this] () {
			// analysisChanged fires at the END of setAnalysisUp, after the rebind, so it must
			// not drop a value that is still waiting for its model to catch up;
			// bindTo() owns resetting that one.
			if (!_valueAwaitsModel)
				_unusedInitialValue = "";
		});
	}
}

void ComboBoxBase::setUpModel()
{
	_model = new ListModelTermsAvailable(this);
	JASPListControl::setUpModel();
}

std::vector<std::string> ComboBoxBase::usedVariables() const
{
	if (containsVariables())	return { fq(_currentValue) };
	else						return {};
}

void ComboBoxBase::termsChangedHandler()
{
	JASPListControl::termsChangedHandler();

	const Terms& terms = _model->terms();
	int index = -1;

	if (initialized() && _keepMissingValue)
	{
		const QString value = _unusedInitialValue.empty() ? _currentValue : tq(_unusedInitialValue);
		if (!value.isEmpty() && terms.indexOfValue(value) == -1)
		{
			_unusedInitialValue	= fq(value);
			_valueAwaitsModel	= true;
			_setCurrentProperties(-1, false);
			_resetItemWidth();
			return;
		}
	}

	if (terms.size() > 0)
	{
		if (initialized())
		{
			index = terms.indexOfValue(_currentValue);

			if (!_unusedInitialValue.empty())
			{
				int lostValueIndex = terms.indexOfValue(tq(_unusedInitialValue));
				if (lostValueIndex != -1)
				{
					index = lostValueIndex;
					_orgValue = _unusedInitialValue;
					_unusedInitialValue = "";
					_valueAwaitsModel = false;
					clearControlError();
				}
			}
		}
		if (index == -1)
			index = _getStartIndex();

		if (index < 0 || index > int(terms.size()))
		{
			if (_valueAwaitsModel)
			{
				// A value is still waiting for this model (bindTo found no entry for it): it
				// keeps waiting instead of snapping to entry 0 - snapping would write that entry
				// into the option and destroy the saved value all over again (see bindTo). Show
				// nothing, leave the bound value untouched, the error state stays on screen.
				_setCurrentProperties(-1, false);
				_resetItemWidth();
				return;
			}

			index = 0;
		}
	}

	_setCurrentProperties(index);
	
	_resetItemWidth();
}

void ComboBoxBase::activatedSlot(int index)
{
	//A deliberate user pick ends any waiting: the saved value that had no model entry is now
	//superseded by what the user actually chose (and its error, added in bindTo, is cleared).
	if (_valueAwaitsModel)
	{
		_unusedInitialValue	= "";
		_valueAwaitsModel	= false;
		clearControlError();
	}

	_setCurrentProperties(index);
}

bool ComboBoxBase::_checkLevelsConstraints()
{
	return _checkLevelsConstraintsForVariable(_currentValue);
}

void ComboBoxBase::_resetItemWidth()
{
	double maxWidth = 0;
	QString longestLabel;

	QFontMetricsF& metrics = JaspTheme::fontMetrics();

	if (_addEmptyValue)
	{
		maxWidth = metrics.horizontalAdvance(_placeHolderText);
		longestLabel = _placeHolderText;
	}
	for (const Term& term : model()->terms())
	{
		double termWidth = metrics.horizontalAdvance(term.label());
		if (maxWidth < termWidth)
		{
			maxWidth = termWidth;
			longestLabel = term.label();
		}
	}

	if (_longestLabel != longestLabel)
	{
		_longestLabel = longestLabel;
		emit longestValueChanged();
	}
}

void ComboBoxBase::setCurrentLabel(QString label)
{
	if (initialized())
		_setCurrentProperties(_model->terms().indexOfLabel(label));
	else
		_currentLabel = label;
}

void ComboBoxBase::setCurrentValue(QString value)
{
	if (initialized())
	{
		int index = _model->terms().indexOfValue(value);

		if (index != -1 && _valueAwaitsModel)
		{
			//A programmatic selection of a real entry (FilterSelect following its host) is the
			//new truth: a value still waiting from the file must not snatch the control back.
			_unusedInitialValue	= "";
			_valueAwaitsModel	= false;
		}

		_setCurrentProperties(index);
	}
	else
		_currentValue = value;
}
void ComboBoxBase::setCurrentIndex(int index)
{
	if (initialized())
		_setCurrentProperties(index);
	else
		_currentIndex = index; // In this case it is used as start index
}

void ComboBoxBase::_setCurrentProperties(int index, bool bindValue)
{
	QString currentColumnType, currentColumnRealType, currentValue, currentLabel, currentColumnTypeIcon;

	if (_model->rowCount() == 0)
		index = -1;

	if (index >= _model->rowCount())	
		index = 0;

	if (index >= 0)
	{
		QModelIndex modelIndex(_model->index(index, 0));
		const Term& term = _model->terms().at(index);
		
		currentColumnType		= columnTypeToQString(term.type());
		currentLabel			= term.label();
		currentValue			= term.value();
		currentColumnRealType	= _model->data(modelIndex, ListModel::ColumnRealTypeRole).toString();
		currentColumnTypeIcon	= _model->data(modelIndex, ListModel::ColumnTypeIconRole).toString();
	}

	// emit signals when all values are set, so that when 1 of the signals is caught,
	// all values are coherent
	bool	emitCurrentLabelSignal				= _currentLabel				!= currentLabel,
			emitCurrentValueSignal				= _currentValue				!= currentValue,
			emitCurrentIndexSignal				= _currentIndex				!= index,
			emitCurrentColumnTypeSignal			= _currentColumnType		!= currentColumnType,
			emitCurrentColumnRealTypeSignal		= _currentColumnRealType	!= currentColumnRealType,
			emitCurrentColumnTypeIconSignal		= _currentColumnTypeIcon	!= currentColumnTypeIcon;

			_currentLabel						= currentLabel;
			_currentValue						= currentValue;
			_currentIndex						= index;
			_currentColumnType					= currentColumnType;
			_currentColumnRealType				= currentColumnRealType;
			_currentColumnTypeIcon				= currentColumnTypeIcon;

	if (emitCurrentLabelSignal)				emit currentLabelChanged();
	if (emitCurrentValueSignal)				emit currentValueChanged();
	if (emitCurrentColumnTypeSignal)		emit currentColumnTypeChanged();
	if (emitCurrentColumnTypeIconSignal)	emit currentColumnTypeIconChanged();
	if (emitCurrentIndexSignal)				emit currentIndexChanged();

	if (bindValue && initialized())	
		setBoundValue(fq(_currentValue));
	
	if(emitCurrentValueSignal && containsVariables())
		emit usedVariablesChanged();
}


// the pending combo generates its held raw value, not a model projection (the
//combo is blank because the model cannot serve the value yet, but the OPTION - the component-owned
//_boundValue - keeps it exactly as bound; recovery rebinds it for real when the model grows).
//Bound normally this equals createJson() (the model term at the current index), so the override
//is a no-op for every non-pending state.
Json::Value ComboBoxBase::createEngineValue() const
{
	if (_valueAwaitsModel)
		return boundValue();

	// createJson() is the DEFAULT of the DropDown: it starts from startValue whatever is selected
	// (`startValue: "viridis"` would otherwise replace every other palette the user or the options chose).
	// Once the control is initialized, its value is the current selection.
	return initialized() ? _jsonOfIndex(_currentIndex) : createJson();
}

QString	ComboBoxBase::generateMDHelp(int depth) const
{
	QStringList markdown;

	markdown << printLabelMD(depth);
	markdown << info();

	// If one of the option has an info property, then display the options as an unordered list
	if (_hasOptionInfo())
	{
		for (const Term& term : _model->terms())
		{
			QString label = term.label(),
					info = term.info();
			if (label.isEmpty() || info.isEmpty())
				continue;

			markdown << "\n" << QString{depth * 2, ' '} << "- *" << label << "*" << (": " + info);
		}
	}
	else if(!containsVariables())
	{
		markdown << "\n" << QString{depth * 2, ' '};
		// Display the options in one line separated by a comma.
		markdown << tr("Possible values are: %1").arg(model()->terms().labels().join(", "));
	}

	markdown << "\n";

	return markdown.join("");
}

QString ComboBoxBase::generateDoxygenHelp() const
{
	QString result = JASPListControl::generateDoxygenHelp();
	if (result.isEmpty() || !_hasOptionInfo() || containsVariables())
		return result;

	result += "#' \\itemize{\n";

	for (const Term& term : _model->terms())
	{
		QString value = term.value();
		if (value.isEmpty())
			continue;
		result += "#'   \\item \\code{\"" + value + "\"}";
		if (currentValue() == value)
			result += " (default) ";
		QString info = term.info();
		if (!info.isEmpty())
			result += ": " + info;
		result += "\n";
	}

	result += "#' }\n";

	return result;
}

bool ComboBoxBase::_hasOptionInfo() const
{
	if(!_model)
		return false;
	
	for (const Term& term : _model->terms())
	{
		if (!term.info().isEmpty())
			return true;
	}

	return false;
}

bool ComboBoxBase::hasInfoSomewhere() const
{
	return JASPControl::hasInfoSomewhere() || _hasOptionInfo();
}

std::string ComboBoxBase::_findType(std::string value) const
{
	// Find the type of this value in the terms of the model
	columnType type = columnType::unknown;
	if (!value.empty())
	{
		const Terms& terms = model()->terms();
		int index = terms.indexOfValue(tq(value));
		if (index >= 0)
			type = terms.at(index).type();
	}
	return columnTypeToString(type);
}

void ComboBoxBase::setBoundValue(const Json::Value &value, bool emitChanges)
{
	if (_control->encodeValue())
	{
		Json::Value newValue;

		if (_isValueWithTypes(value))
			newValue = value;
		else
			newValue["value"] = value;

		newValue["types"] = _findType(newValue["value"].asString());
		BoundControlBase::setBoundValue(newValue, emitChanges);
	}
	else
		BoundControlBase::setBoundValue(value, emitChanges);
}
