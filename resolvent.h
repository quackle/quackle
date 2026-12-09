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

#ifndef QUACKLE_RESOLVENT_H
#define QUACKLE_RESOLVENT_H

#include "alphabetparameters.h"
#include "computerplayer.h"

namespace Quackle
{

class Resolvent : public ComputerPlayer
{
public:
	Resolvent();
	~Resolvent() override;

	Move move() override;
	MoveList moves(int nmoves) override;
	ComputerPlayer *clone() override { return new Resolvent; }

	bool isSlow() const override;
	bool isUserVisible() const override;
};

inline bool Resolvent::isUserVisible() const
{
	return true;
}

class InferringPlayer : public Resolvent
{
public:
	InferringPlayer();
	~InferringPlayer() override;
	ComputerPlayer *clone() override { return new InferringPlayer; }
};

class TorontoPlayer : public Resolvent
{
public:
	TorontoPlayer();
	~TorontoPlayer() override;
	ComputerPlayer *clone() override { return new TorontoPlayer; }
};

class FiveMinutePlayer : public Resolvent
{
public:
	FiveMinutePlayer();
	~FiveMinutePlayer() override;
	ComputerPlayer *clone() override { return new FiveMinutePlayer; }
};

class TwentySecondPlayer : public Resolvent
{
public:
	TwentySecondPlayer();
	~TwentySecondPlayer() override;
	ComputerPlayer *clone() override { return new TwentySecondPlayer; }
};

}

#endif
