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

#ifndef QUACKER_BOARDSETUP_H
#define QUACKER_BOARDSETUP_H

#include "graphicalboard.h"

class BoardSetupFrame;

class BoardSetup : public View
{
	Q_OBJECT

public:
	BoardSetup(QWidget *parent = 0);
	~BoardSetup() override {};

	BoardSetupFrame *boardFrame() { return m_boardFrame; }

protected slots:
	virtual void expandToFullWidth();
	void resizeEvent(QResizeEvent *event) override;

private:
	BoardSetupFrame *m_boardFrame;
	QWidget *m_boardWrapper;
	QVBoxLayout *m_vlayout;
};

class BoardSetupFrame : public GraphicalBoardFrame
{
	Q_OBJECT

public:
	BoardSetupFrame(QWidget *parent = 0);
	~BoardSetupFrame() override;
	void setBoard(const Quackle::Board &board);
	void setSymmetry(bool horizontal, bool vertical, bool diagonal);
	void parametersChanged();

public slots:
	void positionChanged(const Quackle::GamePosition * /* position */) override {};

protected slots:
	void tileClicked(const QSize &tileLocation, const QMouseEvent *event) override;

protected:
	void keyPressEvent(QKeyEvent * /* e */) override {};

	bool wantMousePressEvent(const QMouseEvent *event) const override;

private:
	bool horizontalSymmetry;
	bool verticalSymmetry;
	bool diagonalSymmetry;

	void setMultipliers(int row, int col, int word, int letter);
};

#endif
