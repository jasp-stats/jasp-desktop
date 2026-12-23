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

#include "componentslistbase.h"
#include "analysisform.h"
#include "rowcontrols.h"
#include "log.h"

ComponentsListBase::ComponentsListBase(QQuickItem *parent)
	: JASPListControl(parent), BoundControlBase(this)
{
	_controlType			= ControlType::ComponentsList;
	_useControlMouseArea	= false;
}

void ComponentsListBase::setUpModel()
{
	_termsModel = new ListModelTermsAssigned(this);
	JASPListControl::setUpModel();

	// Unique: the model is set up again each time options are set (AnalysisForm::setOptions), and one click must add one row
	connect(this, &ComponentsListBase::keyValueChanged,		this, &ComponentsListBase::keyValueChangedHandler, Qt::UniqueConnection);
	connect(this, &ComponentsListBase::addItem,				this, &ComponentsListBase::addItemHandler, Qt::UniqueConnection);
	connect(this, &ComponentsListBase::removeItem,			this, &ComponentsListBase::removeItemHandler, Qt::UniqueConnection);
	connect(this, &ComponentsListBase::initializedChanged,	this, &ComponentsListBase::resetDefaultValue, Qt::UniqueConnection);
	connect(this, &ComponentsListBase::headerLabelsChanged,	this, &ComponentsListBase::controlNameXOffsetMapChanged, Qt::UniqueConnection);

	// If the model is reset, it loses the currentIndex. So store the current index before the model is reset, and reset it afterwards.
	// As the modelReset will remove all items, setting the currentIndex to -1, the resetCurrentIndex must be called afterwards, so that's why the connect must use QueuedConnection
	connect(_termsModel, &ListModelTermsAssigned::modelAboutToBeReset,	this, &ComponentsListBase::storeCurrentIndex);
	connect(_termsModel, &ListModelTermsAssigned::modelReset,			this, &ComponentsListBase::resetCurrentIndex, Qt::QueuedConnection);
}

void ComponentsListBase::bindTo(const Json::Value& value)
{
	BoundControlBase::bindTo(value);

	Terms::RelatedValuesPerTerm allControlValues;
	Terms	terms(value, fq(_optionKeyValue), fq(_optionKeyLabel), allControlValues),
			sourceTerms = _termsModel->getSourceTerms();

	if (sourceTerms.size() > 0)
	{
		for (Term& term : terms)
		{
			int termInd = sourceTerms.indexOfValue(term);
			if (termInd >= 0)
			{
				term.setTypes(sourceTerms[termInd].types());
				term.setLabel(sourceTerms[termInd].label());
			}
		}
	}

	_termsModel->initTerms(terms, allControlValues);
}

void ComponentsListBase::setUp()
{
	JASPListControl::setUp();

	QQuickItem* ancestor = parentItem();
	while (ancestor)
	{
		JASPControl* control = qobject_cast<JASPControl*>(ancestor);
		if (control && control->dependsOnDynamicComponents())
		{
			control->addDependency(this);
			return;
		}

		ancestor = ancestor->parentItem();
	}
}

Json::Value ComponentsListBase::createJson() const
{
	std::string keyValue = fq(_optionKeyValue),
				keyLabel = fq(_optionKeyLabel);
	Json::Value result(Json::arrayValue);

	if (hasSource())
	{
		Terms initTerms = _termsModel->getSourceTerms();
		for (const Term& term : initTerms)
		{
			Json::Value row(Json::objectValue);
			if (containsInteractions())
			{
				Json::Value keyTerm(Json::arrayValue);
				for (const std::string& termComp: term.scomponents())
					keyTerm.append(termComp);
				row[keyValue] = keyTerm;
				if (!keyLabel.empty())
					row[keyLabel] = keyTerm;
			}
			else
			{
				row[keyValue] = fq(term.value());
				if (!keyLabel.empty())
					row[keyLabel] = fq(term.label());
			}
			result.append(row);
		}
	}
	else
	{
		QList<QVariant>	defaultValues		= _defaultValues;

		while (defaultValues.length() < _minimumItems)
			defaultValues.push_back(_newItemValue);

		QList<QString> keyValues, keyLabels;

		int nbOfRows = _defaultValues.length();
		if (_minimumItems > nbOfRows) nbOfRows = _minimumItems;
		for (int rowNb = 0; rowNb < nbOfRows; rowNb++)
		{
			QVariantMap defaultValuesMap;
			if (rowNb < _defaultValues.length()) defaultValuesMap = _defaultValues[rowNb].toMap();
			Json::Value row(Json::objectValue);

			QString newItemValue = _newItemValue,
					newItemLabel = _newItemLabel;
			if (defaultValuesMap.contains(_optionKeyValue))
				newItemValue = defaultValuesMap[_optionKeyValue].toString();

			newItemValue = _makeUnique(newItemValue, keyValues);
			newItemLabel = _makeUnique(newItemLabel, keyLabels);
			keyValues.push_back(newItemValue);
			keyLabels.push_back(newItemLabel);

			row[keyValue] = fq(newItemValue);
			if (!keyLabel.empty())
				row[keyLabel] = fq(newItemLabel);

			QMapIterator<QString, QVariant> it(defaultValuesMap);
			while (it.hasNext())
			{
				it.next();
				QString name = it.key();

				if (name != _optionKeyValue)
				{
					QVariant valueVar = it.value();
					switch (valueVar.typeId())
					{
					case QMetaType::Int:		row[fq(name)] = valueVar.toInt();			break;
					case QMetaType::Double:		row[fq(name)] = valueVar.toDouble();		break;
					case QMetaType::Bool:		row[fq(name)] = valueVar.toBool();			break;
					case QMetaType::QString:	row[fq(name)] = fq(valueVar.toString());	break;
					default:
					{
						if (valueVar.canConvert<QString>())	row[fq(name)] = fq(valueVar.toString());
						else Log::log() << "Cannot convert default values with key " << name << " in ComponentList " << this->name() << std::endl;
					}
					}
				}
			}
			result.append(row);
		}
	}

	return result;
}

void ComponentsListBase::resetDefaultValue()
{
	if (hasSource()) return;

	// This slot is called when the component is initialized
	// If the default values are not given by the defaultValues property, then it must be set by the default values of
	// the components self. When the ComponentsList is initialized, the components are created and we can ask them their default values
	Json::Value		defaultJson			= createJson();
	uint			defaultValuesRows	= property("defaultValues").toList().size();

	if (defaultJson.size() > defaultValuesRows)
	{
		const Terms& terms = _termsModel->terms();
		const QMap<TermRowKey, RowControls*>& allRowControls = _termsModel->getAllRowControls();	// row-identity keyed

		for (uint i = defaultValuesRows; i < defaultJson.size(); i++)
		{
			if (terms.size() > i)
			{
				const TermRowKey key = TermRowKey::ofTerm(terms.at(i));
				RowControls* rowControls = allRowControls.value(key);
				if (!rowControls)
				{
					Log::log() << "Cannot find " << key.name() << "@" << key.filterId() << " in row controls!" << std::endl;
					continue;
				}
				const QMap<QString, JASPControl*>& controlMap = rowControls->getJASPControlsMap();
				Json::Value row(Json::objectValue);

				row[fq(_optionKeyValue)] = fq(key.name());
				for (const QString& controlName : controlMap.keys())
				{
					JASPControl* control = controlMap[controlName];
					BoundControl* boundControl = control->boundControl();
					if (boundControl)
						row[fq(controlName)] = boundControl->defaultBoundValue();
				}
				defaultJson[i] = row;
			}
		}
	}
	setDefaultBoundValue(defaultJson);
}



bool ComponentsListBase::isJsonValid(const Json::Value &value) const
{
	return value.isArray();
}

void ComponentsListBase::termsChangedHandler()
{
	JASPListControl::termsChangedHandler();

	setBoundValue(createEngineValue());

	bindOffsets();
	emit controlNameXOffsetMapChanged();
}

Json::Value ComponentsListBase::createEngineValue() const
{
	if (!_termsModel)
		return Json::Value(Json::arrayValue);

	return getJsonFromComponentValues(_termsModel->terms(), _termsModel->getTermsWithComponentValues());
}

Json::Value ComponentsListBase::createFilterIds() const
{
	if (!_control->encodeValue() || !_termsModel)
		return Json::nullValue;

	const int			hostId	= generatedHostFilterId();

	Json::Value ids(Json::arrayValue);
	bool		any				= false;

	for (const Term& term : _termsModel->terms())
	{
		const int id = term.filterId() >= 0 ? term.filterId() : hostId;
		any = any || id >= 0;
		ids.append(id >= 0 ? Json::Value(id) : Json::Value());
	}

	return any ? ids : Json::nullValue;
}

void ComponentsListBase::bindOffsets()
{
	if (_termsModel && _termsModel->rowCount() > 0)
	{
		RowControls* row = _termsModel->getRowControls(TermRowKey::ofTerm(_termsModel->terms().at(0)));	// exact row identity
		if (row)
			for (JASPControl* control : row->getJASPControlsMap().values())
			{
				connect(control, &JASPControl::xChanged,			this, &ComponentsListBase::controlNameXOffsetMapChanged, Qt::UniqueConnection);
				connect(control, &JASPControl::visibleChanged,		this, &ComponentsListBase::controlNameXOffsetMapChanged, Qt::UniqueConnection);
			}
	}
}

QList<QVariant> ComponentsListBase::controlNameXOffsetMap() const
{
	// The headers should be aligned with the controls of the ComponentsList
	// The headerLabels property is an array that can contain 2 kind of values:
	// . if it is just a string, then this is the header label of a ith control.
	// . if it is a map of a string to string, then this is the header label of a control name.
	// e.g.:
	// . headerLabels: ["label 1", "label 2", "label 3"]
	// . headerLabels: [{name2: "label 2", name1: "label 1"]
	// The mapping is used when not all the controls should get a header, or when a control can be invisible.
	// In theory, both kinds can be combined.
	// The first row of controls is used to determine the place (the x offset) of the headers.
	QList<QVariant> result;
	if (!_termsModel || _termsModel->rowCount() == 0)
		return result;

	std::vector<int> xOffsets;
	QMap<QString, int> nameXOffsetMap;
	TermRowKey key = TermRowKey::ofTerm(_termsModel->terms().at(0));	// exact row identity
	auto rowControls = _termsModel->getAllRowControls();
	if (!rowControls.contains(key))
		return result;

	RowControls* row = _termsModel->getRowControls(key);
	QList<JASPControl*> controls = row->getJASPControlsMap().values();

	// By going through the controls of the first row, 2 structures are set:
	// . xOffsets: gives which x offset is used by the ith control (sorted by x ascendent). This is used when the headerLabels are strings
	// . nameXOffsetMap: gives a mapping of control name/x offset. This is used when headerLabels are a name/label mapping.
	for (JASPControl* control : controls)
	{
		if (control->isVisible())
		{
			if (!nameXOffsetMap.contains(control->name()))
			{
				nameXOffsetMap[control->name()] = control->x();
				xOffsets.push_back(control->x());
			}
		}
	}
	if (xOffsets.size() > 0)
	{
		std::sort(xOffsets.begin(), xOffsets.end());
		for (const QVariant& labelVar : _headerLabels)
		{
			if (labelVar.typeId() == QMetaType::QString)
			{
				QString label = labelVar.toString();
				if (result.count() < xOffsets.size())
				{
					QMap<QString, QVariant> item {{"label", label}, {"x", xOffsets[result.count()]}};
					result.push_back(item);
				}
			}
			else if (labelVar.canConvert<QMap<QString, QVariant> >())
			{
				QMap<QString, QVariant> map = labelVar.toMap();
				for (const QString& controlName : map.keys())
				{
					if (nameXOffsetMap.contains(controlName))
					{
						QString label = map[controlName].toString();
						QMap<QString, QVariant> item {{"label", label}, {"x", nameXOffsetMap[controlName]}};
						result.push_back(item);
					}
					else
						Log::log() << "headerLabels property of ComponentsList " << name() << " makes reference of unknown control " << controlName << std::endl;
				}
			}
			else
				Log::log() << "headerLabels property of ComponentsList " << name() << " has wrong format." << std::endl;
		}
	}

	return result;
}

Json::Value ComponentsListBase::getJsonFromComponentValues(const Terms& terms, const Terms::RelatedValuesPerTerm &termsWithComponentValues, bool storageShape) const
{
	// the rows-with-related-values shuffle of the mirror era is
	//deleted - this is the on-demand child aggregation itself, one serialization through
	//Terms::getOptions (the row branch), with the value-part taken out. useValueAndType keeps
	//this list family's `{value, types}` row-entry shape (containsVariables()) exactly as before.
	// storageShape switches to the FILE serialization - the same rows, but the term
	//entry under the optionKey becomes the per-term object {name, filterId?, types} (row children
	//keep today's shape, optionKey kept). The collision that blocked the preview embedding
	//(a positional `filterIds` sibling would parse as a row child) is gone: the provenance rides
	//INSIDE the nested term object, which the applier reads before anything else at that level.
	if (storageShape)
		return terms.getStorageOptions(termsWithComponentValues, fq(_optionKeyValue), fq(_optionKeyLabel), containsInteractions(), true, false)["value"];

	return terms.getOptions(termsWithComponentValues, fq(_optionKeyValue), fq(_optionKeyLabel), containsInteractions(), true, false, containsVariables())["value"];
}

// the file shape for this row-bearing family (see getJsonFromComponentValues).
Json::Value ComponentsListBase::createStorageValue() const
{
	if (!_termsModel)
		return Json::Value(Json::arrayValue);

	return getJsonFromComponentValues(_termsModel->terms(), _termsModel->getTermsWithComponentValues(), true);
}

void ComponentsListBase::addItemHandler()
{
	if (!_sourceItems.empty() && !keepsAddedItems())
	{
		// The source should be called to add an item.
		// If a resetModel was already called, set the _storedCurrentIndex to the new item
		if (_resetCount > 0)
			_storedCurrentIndex = count();
		return;
	}

	Terms newTerms;
	QString newItemValue = _makeUnique(_newItemValue, _termsModel->terms().values());
	QString newItemLabel = _makeUnique(_newItemLabel, _termsModel->terms().labels());
	newTerms.add(Term(newItemValue, newItemLabel));
	Terms::RelatedValuesPerTerm rowValues;

	if (_duplicateWhenAdding)
	{
		QMap<QString, Json::Value> jsonValues;
		
		const Json::Value	&	boundVal		= boundValue();
		int						currentInd	= currentIndex();
		const Terms			&	terms			= _termsModel->terms();
		
		if (boundVal.isArray() && int(terms.size()) >= currentInd)
		{
			std::string keyString = fq(terms.at(size_t(currentInd)).value());
			
			// the row-key entry under optionKeyValue is a plain string in
			//the ENGINE shape, but the control's own value right after a STORAGE bind (file load -
			//BoundControlBase::bindTo parks the raw input until the first regeneration) carries the
			//per-term object {name, filterId?, types}. `.asString()` on a jsoncpp object THROWS, so
			//reading this blindly was an engine-shape assumption; extract the name from either.
			auto rowKeyName = [](const Json::Value & keyVal) -> std::string
			{
				if (keyVal.isString())
					return keyVal.asString();
				if (keyVal.isObject() && keyVal.isMember("name") && keyVal["name"].isString())
					return keyVal["name"].asString();
				return std::string();
			};
			
			for (const Json::Value& jsonVal : boundVal)
			{
				const Json::Value& keyVal = jsonVal.get(fq(_optionKeyValue), Json::nullValue);
				
				if (rowKeyName(keyVal) == keyString)
				{
					for (const std::string& member : jsonVal.getMemberNames())
						jsonValues[tq(member)] = jsonVal.get(member, Json::nullValue);
				}
				
				jsonValues[_optionKeyValue] = fq(newItemValue);
				if (!_optionKeyLabel.isEmpty())
					jsonValues[_optionKeyLabel] = fq(newItemLabel);
			}
		}
		// the new row is fresh and unqualified, key it (name, -1) - the term gets its
		//host stamp at intake and Terms::relatedValuesForTerm() finds these values through that key.
		rowValues[TermRowKey(newItemValue, -1)] = jsonValues;
	}
	_termsModel->addTerms(newTerms, -1, rowValues);
	setCurrentIndex(_termsModel->rowCount() - 1);
}

int ComponentsListBase::currentIndex() const
{
	return property("currentIndex").toInt();
}

void ComponentsListBase::setCurrentIndex(int index)
{
	setProperty("currentIndex", index);
}

void ComponentsListBase::storeCurrentIndex()
{
	if (_resetCount == 0 && _storedCurrentIndex == -1)
		_storedCurrentIndex = currentIndex();
	_resetCount++;
}

void ComponentsListBase::resetCurrentIndex()
{
	if (_resetCount > 0)
		_resetCount--;
	if (_resetCount == 0 && _storedCurrentIndex >= 0)
	{
		setCurrentIndex(_storedCurrentIndex >= count() ? count() - 1 : _storedCurrentIndex);
		_storedCurrentIndex = -1;
	}
}

void ComponentsListBase::removeItemHandler(int index)
{
	if (!_sourceItems.empty() && !(keepsAddedItems() && !_termsModel->isSourceRow(index)))
		return;

	_termsModel->removeTerm(index);
	setCurrentIndex(index >= _termsModel->rowCount() ? index - 1 : index);
}

void ComponentsListBase::keyValueChangedHandler(int index, QString newLabel)
{
	if (!_sourceItems.empty() || index < 0 || index >= _termsModel->rowCount())
		return;

	Term term = _termsModel->terms().at(index);
	if (newLabel.isEmpty())
		newLabel = _newItemLabel;

	newLabel = _makeUnique(newLabel, _termsModel->terms().labels(), index);
	QString newValue = _optionKeyLabel.isEmpty() ? newLabel : term.value();

	// a row rename must not drop the row's provenance - carry the old term's
	//filterId over (ListModelTermsAssigned::changeTerm moves the row maps to the new key).
	Term newTerm(newValue, newLabel);
	newTerm.setFilterId(term.filterId());
	_termsModel->changeTerm(index, newTerm);
}

bool ComponentsListBase::formBindsOptions() const
{
	return form() && form()->bindingOptions();
}

bool ComponentsListBase::isAddedItemKey(const QString &key) const
{
	auto withoutNumber = [](QString val)
	{
		while (!val.isEmpty() && val.back().isDigit())
			val.chop(1);
		return val;
	};

	return withoutNumber(key) == withoutNumber(_newItemValue);
}

QString ComponentsListBase::_changeLastNumber(const QString &val) const
{
	QString result = val;
	
	int index;
	for (index = val.length() - 1; index >= 0 ; index--)
	{
		if (!val.at(index).isDigit())
			break;
	}
	index++;

	int num = -1;
	if (index >= 0 && index < val.length())
	{
		bool ok = false;
		num = val.right(val.length() - index).toInt(&ok);
		if (!ok)
			num = -1;
	}

	if (num >= 0)
		return result.left(index).append(QString::number(num + 1));
	else
		return result.append(QString::number(2));
}

QString ComponentsListBase::_makeUnique(const QString &val, int index) const
{
	return _makeUnique(val, _termsModel->terms().values(), index);
}

QString ComponentsListBase::_makeUnique(const QString &val, const QList<QString> &values, int index) const
{
	QString result = val;

	bool isUnique = true;
	do
	{
		int i = 0;
		isUnique = true;
		for (const QString& value : values)
		{
			if (i != index && value == result)
			{
				isUnique = false;
				result = _changeLastNumber(result);
			}
			i++;
		}
	} while (!isUnique);

	return result;
}
