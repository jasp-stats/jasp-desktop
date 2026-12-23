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

#include "listmodeltermsassigned.h"
#include "listmodeltermsavailable.h"
#include "analysisform.h"
#include "controls/rowcontrols.h"
#include "controls/jasplistcontrol.h"
#include "controls/componentslistbase.h"
#include <QTimer>


using namespace std;

ListModelTermsAssigned::ListModelTermsAssigned(JASPListControl* listView)
	: ListModelAssignedInterface(listView)
{
}

void ListModelTermsAssigned::initTerms(const Terms &terms, const Terms::RelatedValuesPerTerm& allValuesMap)
{
	if (_keepsAddedItems())
	{
		// The options have the rows of the source and the added ones. The source tells which ones are its rows; as long as it
		// has none (it may still have to be filled), these are the rows whose key was not made by addItem.
		Terms	sourceTerms	= getSourceTerms(),
				fromSource,
				added;

		for (const Term& term : terms)
			(static_cast<ComponentsListBase*>(listView())->isAddedItemKey(term.value()) ? added : fromSource).add(term);

		ListModelAssignedInterface::initTerms(_sourceTermsThenAdded(sourceTerms.size() > 0 ? sourceTerms : fromSource, added), allValuesMap);
	}
	else
		ListModelAssignedInterface::initTerms(terms, allValuesMap);

	if (availableModel())
		availableModel()->removeTermsInAssignedList();
}

void ListModelTermsAssigned::availableTermsResetHandler(Terms termsAdded, Terms termsRemoved, int filterIdToUpdate)
{
	// (ORIGIN-AUTHORITATIVE): the pool's provider moved on. References into that
	//provider (stamp == filterIdToUpdate) reconcile here - survivors are REPLACED BY the
	//delivered universe terms (the row maps re-key rename-flow style inside
	//reconcileProviderChange), vanished names die - while foreign stamps and -1 terms are
	//other providers' references and never move. The vanished ones are removed with the same
	//machinery the pool's own removals use.
	Terms vanished;
	if (availableModel())
		vanished = reconcileProviderChange(filterIdToUpdate, availableModel()->allTerms());

	if (vanished.size() > 0)
	{
		beginResetModel();
		_removeTerms(vanished);
		endResetModel();
	}

	if (termsAdded.size() > 0 && listView()->addAvailableVariablesToAssigned())
	{
		beginResetModel();
		_addTerms(termsAdded);
		endResetModel();

		if (availableModel())
			availableModel()->removeTermsInAssignedList();
	}

	if (termsRemoved.size() > 0)
	{
		beginResetModel();
		_removeTerms(termsRemoved);
		endResetModel();
	}
}

bool ListModelTermsAssigned::_keepsAddedItems() const
{
	const ComponentsListBase* componentsList = qobject_cast<const ComponentsListBase*>(listView());
	return componentsList && componentsList->keepsAddedItems();
}

Terms ListModelTermsAssigned::_sourceTermsThenAdded(const Terms &sourceTerms, const Terms &added)
{
	Terms result = sourceTerms;
	for (const Term& term : added)
		if (!sourceTerms.containsValue(term.value()))
			result.add(term);

	_sourceRows = int(sourceTerms.size());
	return result;
}

bool ListModelTermsAssigned::isSourceRow(int row) const
{
	return _keepsAddedItems() ? row < _sourceRows : ListModelAssignedInterface::isSourceRow(row);
}

QVariant ListModelTermsAssigned::data(const QModelIndex &index, int role) const
{
	if (role == ListModel::TypeRole && _keepsAddedItems() && !isSourceRow(index.row()))
		return "deletable";

	return ListModelAssignedInterface::data(index, role);
}

void ListModelTermsAssigned::sourceTermsReset()
{
	if (!_keepsAddedItems())
	{
		ListModelAssignedInterface::sourceTermsReset();
		return;
	}

	Terms added;
	for (int row = _sourceRows; row < rowCount(); row++)
		added.add(terms().at(size_t(row)));

	// The rows that stay keep the current values of their controls: the values they were loaded with are used up.
	if (listView()->form() && !listView()->form()->bindingOptions())
		for (const TermRowKey& key : _rowControlsMap.keys())
		{
			_rowControlsValues.remove(key);
			_rowControlsValues.remove(TermRowKey(key.name(), -1));	// loaded without its filter
		}

	_initTerms(_sourceTermsThenAdded(getSourceTerms(), added), Terms::RelatedValuesPerTerm(), false);
}

Terms ListModelTermsAssigned::canAddTerms(const Terms& terms) const
{
	if (listView()->maxRows() >= 0 && int(terms.size()) > listView()->maxRows())
		return Terms();

	return ListModelDraggable::canAddTerms(terms);
}

Terms ListModelTermsAssigned::addTerms(const Terms& termsToAdd, int dropItemIndex, const Terms::RelatedValuesPerTerm& rowValues)
{
	Terms termsToSendBack;
	int maxRows = listView()->maxRows(); // maxRows == -1 means no maximum

	if (termsToAdd.size() == 0)
		return termsToSendBack;
	else if (maxRows > 0 && dropItemIndex >= maxRows)
		return termsToAdd;


	Terms termsToAddWithRightTypes = termsToAdd;
	for (Term & term : termsToAddWithRightTypes)
	{
		// If the original type is now allowed, change the type back to it: the type the variable has in the list it comes from.
		columnType sourceType = getVariableSourceType(term.value());
		if (sourceType != columnType::unknown && term.type() != sourceType && listView()->isTypeAllowed(sourceType))
			term.setType(sourceType);
	}


	if (dropItemIndex < 0 && maxRows == 1)
		dropItemIndex = 0; // for single row, per default replace old item by new one.

	for (const auto& it : rowValues.toStdMap())
		_rowControlsValues[it.first] = it.second;

	if (dropItemIndex == 0 && maxRows == termsToAdd.size())
	{
		// If we replace all the items, use beginResetModel
		termsToSendBack = terms();

		beginResetModel();
		_setTerms(termsToAddWithRightTypes);
		endResetModel();
	}
	else
	{
		// We try to use beginInsertRows/endInsetRows (and beginRemoveRows/endRemoveRows) to set the values instead of beginResetModel: this is indeed the right way to use QAbstractItemModel
		// By using beginResetModel/endResetModel all QML objects of the list are removed and rebuild again. This should not be a problem, apart from one special case:
		// in a TabView, if the user changes the title of a Tab and clicks direclty the '+' button to add another tab, adding a new tab will be done first, and will add a new
		// term to the model: if the model of the TabView is reset, the TextField controls that handle the titles of the Tabs are destroyed and recreated. As the TextField control
		// that was used to change the title is destroyed, the signal that changes this title is not received, and the title gets back its old value.
		if (dropItemIndex < 0 || dropItemIndex > terms().size())
			dropItemIndex = terms().size();

		beginInsertRows(QModelIndex(), dropItemIndex, dropItemIndex + termsToAdd.size() - 1);
		Terms newTerms = terms();
		if (dropItemIndex < terms().size())
		{
			newTerms.insert(dropItemIndex, termsToAddWithRightTypes);
			_setTerms(newTerms);
		}
		else
		{
			newTerms.add(termsToAddWithRightTypes);
			_addTerms(termsToAddWithRightTypes);
		}

		endInsertRows();

		if (maxRows > 0 && newTerms.size() > maxRows)
		{
			for (size_t i = maxRows; i < newTerms.size(); i++)
				termsToSendBack.add(newTerms.at(i));
			newTerms.remove(maxRows, newTerms.size() - maxRows);

			beginRemoveRows(QModelIndex(), maxRows, maxRows + termsToSendBack.size());
			_setTerms(newTerms);
			endRemoveRows();

			listView()->addControlWarningTemporary(tr("Only %1 variables are allowed").arg(maxRows));
		}
	}

	return termsToSendBack;
}

void ListModelTermsAssigned::removeTerm(int index)
{
	if (index < 0 || index >= rowCount()) return;

	beginRemoveRows(QModelIndex(), index, index);

	const Term& term = terms().at(size_t(index));
	AnalysisForm* form = listView()->form();

	RowControls* controls = _rowControlsMap.value(TermRowKey::ofTerm(term));	// exact row identity
	if (controls)
	{
		for (JASPControl* control : controls->getJASPControlsMap().values())
		{
			control->setHasError(false);
			if (form)
				form->clearControlError(control);
		}

		_rowControlsMap.remove(TermRowKey::ofTerm(term));
	}

	// A row added later may get the same key: it may not start with the values this one was loaded with
	_rowControlsValues.remove(TermRowKey::ofTerm(term));
	_rowControlsValues.remove(TermRowKey(term.value(), -1));	// loaded without its filter

	_removeTerm(term);

	endRemoveRows();
}

void ListModelTermsAssigned::changeTerm(int index, const Term& term)
{
	Term oldTerm = terms().at(index);
	if (oldTerm.value() != term.value())
	{
		// the row maps key on IDENTITY (value + filterId), so the rename moves
		//both entries to the NEW key - and the new key must be exactly what _replaceTerm's
		//intake (_checkTermType -> _setAllowedType) will stamp, or setUpRowControls (run from
		//_replaceTerm before we could move anything afterwards) would find the moved row
		//missing and rebuild it with defaults. _checkTermType is pure, so calling it here
		//computes that very identity. A rename keeps the row's provenance: keyValueChangedHandler
		//carries the old term's filterId onto the new term; a caller that does not gets the
		//host-stamped identity _setAllowedType assigns (unchanged intake semantics).
		const TermRowKey oldKey		= TermRowKey::ofTerm(oldTerm);
		const TermRowKey newKey		= TermRowKey::ofTerm(_checkTermType(term));

		if (newKey != oldKey)
		{
			if (_rowControlsMap.contains(oldKey))
				_rowControlsMap.insert(newKey, _rowControlsMap.take(oldKey));
			if (_rowControlsValues.contains(oldKey))
				_rowControlsValues.insert(newKey, _rowControlsValues.take(oldKey));
		}
	}
	_replaceTerm(index, term);

	QModelIndex modelIndex = ListModelTermsAssigned::index(index, 0);
	emit dataChanged(modelIndex, modelIndex);
	emit keyTermChanged(oldTerm.value(), term.value()); // Change the key term for row component: this must be done after the data change is processed (the bound value must be first set)
}

