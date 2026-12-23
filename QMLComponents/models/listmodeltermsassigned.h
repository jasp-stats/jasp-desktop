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

#ifndef LISTMODELTERMSASSIGNED_H
#define LISTMODELTERMSASSIGNED_H

#include "listmodelassignedinterface.h"


class ListModelTermsAssigned : public ListModelAssignedInterface
{
	Q_OBJECT
	
public:
	ListModelTermsAssigned(JASPListControl* listView);
	
    void			initTerms(const Terms &terms, const Terms::RelatedValuesPerTerm& allValuesMap = {})                                 override;
	Terms			canAddTerms(const Terms& terms)																				const	override;
    Terms			addTerms(const Terms& termsToAdd, int dropItemIndex = -1, const Terms::RelatedValuesPerTerm& rowValues = {})        override;
	void			removeTerm(int index);

	virtual void	changeTerm(int index, const Term& term);

	QVariant		data(const QModelIndex &index, int role = Qt::DisplayRole)													const	override;
	bool			isSourceRow(int row)																						const	override;

public slots:
	void availableTermsResetHandler(Terms termsToAdd, Terms termsToRemove, int filterIdToUpdate)	override;
	void sourceTermsReset()																			override;

private:
	bool			_keepsAddedItems()	const;	// see ComponentsListBase::keepsAddedItems
	Terms			_sourceTermsThenAdded(const Terms& sourceTerms, const Terms& added);

	int				_sourceRows	= 0;			// only used when added rows are kept: they follow the rows of the source
};

#endif // LISTMODELTERMSASSIGNED_H
