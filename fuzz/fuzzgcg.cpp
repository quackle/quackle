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

// A libFuzzer target for the gcg reader. SECURITY.md has the threat model, the
// flags a campaign wants, and what to do with a finding.

#include <QtCore>

#include <datamanager.h>
#include <game.h>

#include <quackleio/gcgio.h>

// Statics rather than leaked pointers so the exit-time leak check stays quiet,
// and in this order so the DataManager goes first. Its constructor installs the
// built-in English alphabet, board and game parameters, which is everything a
// read touches -- no data directory, and no lexicon, since GCGIO::read does not
// consult one.
extern "C" int LLVMFuzzerInitialize(int *argc, char ***argv)
{
	static QCoreApplication app(*argc, *argv);
	static Quackle::DataManager dataManager;
	return 0;
}

extern "C" int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size)
{
	// Latin-1 keeps every byte string a distinct input, where utf8 would fold
	// the invalid ones together; it is also what the reader decodes with until a
	// #character-encoding line says otherwise.
	const QByteArray bytes(reinterpret_cast<const char *>(data), int(size));
	QString text = QString::fromLatin1(bytes);
	QTextStream stream(&text, QIODevice::ReadOnly);

	QuackleIO::GCGIO io;
	Quackle::Game *game = io.read(stream, QuackleIO::Logania::MaintainBoardPreparation);

	// Walking matters as much as reading: of the first four crashes found here,
	// two fired in the walk and not in the read. Keep this in step with
	// walkGame in test/testharness.cpp.
	for (const auto &position : game->history())
	{
		position.board().toString();
		position.committedMove().toString();
		for (const auto &player : position.players())
		{
			(void)player.score();

			// What Generator::findstaticbest does with a rack before it
			// generates, and the only place the walk indexes by letter value.
			char counts[QUACKLE_FIRST_LETTER + QUACKLE_MAXIMUM_ALPHABET_SIZE];
			Quackle::String::counts(player.rack().tiles(), counts);
		}
		(void)position.currentPlayer().id();
		(void)position.spread();
	}

	delete game;
	return 0;
}
