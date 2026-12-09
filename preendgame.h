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

#ifndef QUACKLE_PREENDGAME_H
#define QUACKLE_PREENDGAME_H

#include "computerplayer.h"

namespace Quackle
{

class Preendgame : public ComputerPlayer
{
public:
	Preendgame();
	~Preendgame() override;

	Move move() override;
	MoveList moves(int nmoves) override;
	ComputerPlayer *clone() override { return new Preendgame; }

	bool isUserVisible() const override;
	bool isSlow() const override;

	static int maximumTilesInBagToEngage();

private:
	int calculateTimeLimit() const;
	int calculateInitialCandidates() const;

	// Warning: this function has many side affects!
	void getInitialMoves(MoveList *moves);

	double calculateFractionAllottedToInitialBogo() const;

	int m_initialCandidates;
	int m_nestednessDenominatorBase;

	bool m_debugPreendgame;
};

inline bool Preendgame::isUserVisible() const
{
	return false;
}

inline bool Preendgame::isSlow() const
{
	return true;
}

}

#endif
