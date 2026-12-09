/*
 *  Quackle -- Crossword game artificial intelligence and analysis tool
 *  Copyright (C) 2005-2019 Jason Katz-Brown, John O'Laughlin, and John Fultz.
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 3 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program. If not, see <http://www.gnu.org/licenses/>.
 */

#ifndef QUACKER_WIDGETFACTORY_H
#define QUACKER_WIDGETFACTORY_H

#include "view.h"

class WidgetFactory
{
public:
	virtual ~WidgetFactory() {};
	virtual View *createBoardDisplay() = 0;
	virtual View *createRackDisplay() = 0;
	virtual View *createBagDisplay() = 0;
};

class TextFactory : public WidgetFactory
{
public:
	~TextFactory() override {};
	View *createBoardDisplay() override;
	View *createRackDisplay() override;
	View *createBagDisplay() override;
};

class GraphicalFactory : public WidgetFactory
{
public:
	~GraphicalFactory() override {};
	View *createBoardDisplay() override;
	View *createRackDisplay() override;
	View *createBagDisplay() override;
};

class BoardSetupFactory : public WidgetFactory
{
public:
	~BoardSetupFactory() override {};
	View *createBoardDisplay() override;
	View *createRackDisplay() override;
	View *createBagDisplay() override;
};

#endif
