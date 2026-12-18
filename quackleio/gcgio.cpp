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

#include <QtCore>

#include <datamanager.h>
#include <gameparameters.h>

#include "game.h"
#include "gcgio.h"
#include "util.h"

using namespace QuackleIO;

namespace
{

// A field that fills a LetterString and still has input left over is malformed
// under any reading -- too long, or unencodable past the cap -- so it is
// rejected here rather than silently truncated by Util::encode. A non-empty
// leftover on a shorter field is just the characters this alphabet cannot
// encode, which includes the "_" we write for an unknown rack.
bool encodeGCGField(const QString &field, unsigned int maxLength, Quackle::LetterString *encoded)
{
	UVString leftover;
	*encoded = QUACKLE_ALPHABET_PARAMETERS->encode(Util::qstringToString(field), &leftover);

	if (encoded->length() > maxLength)
		return false;

	return encoded->length() < Quackle::LetterString::maxSize || leftover.empty();
}

unsigned int maximumRackLength()
{
	return (unsigned int)QUACKLE_PARAMETERS->rackSize();
}

// A rack's blanks are undesignated -- gcg spells one "?" -- and a lowercase
// letter means a blank already played as that letter, which only a play's tiles
// can carry. The engine counts a rack by letter value into arrays that stop at
// the alphabet's last letter, so a designated blank in a rack would index past
// them; read it as the blank it is.
bool encodeGCGRack(const QString &field, Quackle::LetterString *encoded)
{
	if (!encodeGCGField(field, maximumRackLength(), encoded))
		return false;

	for (char &letter : *encoded)
		if (QUACKLE_ALPHABET_PARAMETERS->isBlankLetter(letter))
			letter = QUACKLE_BLANK_MARK;

	return true;
}

// Every walk of a position goes through its current player, and a position
// built from an empty player list has none, so a file that names no player is
// refused before any position is made.
bool startGame(Quackle::Game *game, const Quackle::PlayerList &players)
{
	if (players.empty())
		return false;

	game->setPlayers(players);
	return true;
}

// GCG gives a #rack as of the most recently preceding event line, so one read
// before any event line names a rack at the start of the game, and belongs to
// the first position rather than to whatever position the read ends on.
void applyPendingRacks(Quackle::Game *game, QMap<int, Quackle::Rack> *pendingRacks)
{
	for (auto it = pendingRacks->cbegin(); it != pendingRacks->cend(); ++it)
		game->currentPosition().setPlayerRack(it.key(), it.value());

	pendingRacks->clear();
}

}

GCGIO::GCGIO() {}

Quackle::Game *GCGIO::read(const QString &filename, int flags)
{
	QFile file(filename);

	if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
	{
		UVcerr << "Could not open gcg " << QuackleIO::Util::qstringToString(filename) << std::endl;
		return new Quackle::Game;
	}

	QTextStream in(&file);
	Quackle::Game *ret = read(in, flags);
	file.close();

	return ret;
}

Quackle::Game *GCGIO::read(QTextStream &stream, int flags)
{
	Quackle::Game *ret = new Quackle::Game;
	Quackle::PlayerList players;

	Quackle::Rack incompleteRack;
	bool hasIncompleteRack = false;
	QMap<int, Quackle::Rack> pendingRacks;

	const bool canMaintainCrosses = flags & Logania::MaintainBoardPreparation;

	bool gameStarted = false;

	QString line;
#if (QT_VERSION < QT_VERSION_CHECK(6, 0, 0))
	stream.setCodec(QTextCodec::codecForName("ISO-8859-1"));
#else
	stream.setEncoding(QStringConverter::Encoding::Latin1);
#endif
	while (!stream.atEnd())
	{
		line = stream.readLine();
#if (QT_VERSION >= QT_VERSION_CHECK(5, 14, 0))
		QStringList strings = line.split(QRegularExpression("\\s+"), Qt::SkipEmptyParts);
#else
		QStringList strings = line.split(QRegularExpression("\\s+"), QString::SkipEmptyParts);
#endif

		if (line.startsWith("#"))
		{
			if (line.startsWith("#player"))
			{
				QString firstChunk = strings.front();
				int id = firstChunk.right(1).toInt();

				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": no player abbreviation in #player" << std::endl;
					return ret;
				}

				QString abbreviation = strings.front();
				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": no player name in #player" << std::endl;
					return ret;
				}

				QString name = strings.join(" ");

				Quackle::Player newPlayer(Util::qstringToString(name), Quackle::Player::HumanPlayerType);
				newPlayer.setId(id);
				newPlayer.setAbbreviatedName(Util::qstringToString(abbreviation));
				players.push_back(newPlayer);
			}
			else if (line.startsWith("#title"))
				ret->setTitle(Util::qstringToString(line.right(line.length() - 7)));
			else if (line.startsWith("#description"))
				ret->setDescription(Util::qstringToString(line.right(line.length() - 13)));
			else if (line.startsWith("#note") && ret->hasPositions())
				ret->currentPosition().setExplanatoryNote(Util::qstringToString(line.right(line.length() - 6)));
			else if (line.startsWith("#rack"))
			{
				QString firstChunk = strings.front();
				int id = firstChunk.right(1).toInt();

				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": no rack in #rack" << std::endl;
					return ret;
				}

				const QString rackString = strings.front();
				Quackle::LetterString encodedRack;
				if (!encodeGCGRack(rackString, &encodedRack))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": rack too long in #rack" << std::endl;
					return ret;
				}

				if (ret->hasPositions())
					ret->currentPosition().setPlayerRack(/* zero index */ id - 1, Quackle::Rack(encodedRack));
				else
					pendingRacks[/* zero index */ id - 1] = Quackle::Rack(encodedRack);
			}
			else if (line.startsWith("#incomplete"))
			{
				strings.pop_front();

				const QString rackString = strings.isEmpty() ? QString() : strings.front();
				Quackle::LetterString encodedRack;
				if (!encodeGCGRack(rackString, &encodedRack))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": rack too long in #incomplete" << std::endl;
					return ret;
				}
				incompleteRack = Quackle::Rack(encodedRack);
				hasIncompleteRack = true;
			}
			else if (line.startsWith("#character-encoding"))
			{
#if (QT_VERSION < QT_VERSION_CHECK(6, 0, 0))
				QString encoding { line.right(line.length() - 20).trimmed() };
				// codecForName answers null for a name it does not know, and a
				// null codec is not ignored: the next read dereferences it.
				if (QTextCodec *codec = QTextCodec::codecForName(encoding.toLatin1()))
					stream.setCodec(codec);
#else
				QString encodingName { line.right(line.length() - 20).trimmed() };
				std::string encodingNameStr = encodingName.toStdString();
				auto encoding = QStringConverter::encodingForName(encodingNameStr.data());
				if (encoding)
					stream.setEncoding(*encoding);
#endif
			}
		}
		else if (line.startsWith(">"))
		{
			if (!gameStarted)
			{
				if (!startGame(ret, players))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": a play before any #player" << std::endl;
					return ret;
				}
				gameStarted = true;
			}

			UVString currentPlayer = Util::qstringToString(strings.front().mid(1, strings.front().size() - 2));
			strings.pop_front();

			if (strings.isEmpty())
			{
				UVcerr << "GCG error reading " << Util::qstringToString(line) << ": incomplete move" << std::endl;
				return ret;
			}

			const QString rackString = strings.front();
			strings.pop_front();

			if (strings.isEmpty())
			{
				UVcerr << "GCG error reading " << Util::qstringToString(line) << ": incomplete move" << std::endl;
				return ret;
			}

			// end of game unused tiles bonus
			if (rackString.startsWith("(") && rackString.endsWith(")"))
			{
				Quackle::LetterString bonusTiles;
				if (!encodeGCGRack(rackString.mid(1, rackString.size() - 2), &bonusTiles))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": unused tile bonus too long" << std::endl;
					return ret;
				}

				int bonus = 0;
				if (!readSignedInt(strings.front(), &bonus))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": unused tile bonus is not a number" << std::endl;
					return ret;
				}

				// end the game
				if (ret->hasPositions() && !ret->currentPosition().gameOver())
					ret->commitCandidate(canMaintainCrosses);
				else
					ret->addPosition();
				applyPendingRacks(ret, &pendingRacks);
				ret->currentPosition().setTileBonus(currentPlayer, bonusTiles, bonus);
				continue;
			}

			Quackle::LetterString encodedRack;
			if (!encodeGCGRack(rackString, &encodedRack))
			{
				UVcerr << "GCG error reading " << Util::qstringToString(line) << ": rack too long" << std::endl;
				return ret;
			}
			const Quackle::Rack rack(encodedRack);

			Quackle::Move move = Quackle::Move::createNonmove();

			const QString firstMoveBite = strings.front();
			if (firstMoveBite.startsWith("--"))
			{
				if (!ret->hasPositions())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": a challenge before any play" << std::endl;
					return ret;
				}

				Quackle::Move lastMoveMade = ret->currentPosition().moveMade();
				lastMoveMade.setIsChallengedPhoney(true);
				ret->currentPosition().setMoveMade(lastMoveMade);
			}
			else if (firstMoveBite.startsWith("-"))
			{
				const QString exchangedLetters = firstMoveBite.right(firstMoveBite.length() - 1);
				bool isLetterCount = false;
				uint letterCount = exchangedLetters.toUInt(&isLetterCount);

				if (exchangedLetters.isEmpty() || (isLetterCount && letterCount == 0))
					move = Quackle::Move::createPassMove();
				else if (isLetterCount)
				{
					if (letterCount > (uint)QUACKLE_PARAMETERS->rackSize())
					{
						UVcerr << "GCG error reading " << Util::qstringToString(line) << ": exchanged more tiles than a rack holds"
							   << std::endl;
						return ret;
					}

					Quackle::LetterString encodedLetters;

					for (uint i = 0; i < letterCount; ++i)
						encodedLetters.push_back(QUACKLE_BLANK_MARK);
					move = Quackle::Move::createExchangeMove(encodedLetters, true);
				}
				else
				{
					Quackle::LetterString encodedLetters;
					if (!encodeGCGRack(exchangedLetters, &encodedLetters))
					{
						UVcerr << "GCG error reading " << Util::qstringToString(line) << ": exchanged tiles too long" << std::endl;
						return ret;
					}
					move = Quackle::Move::createExchangeMove(encodedLetters, false);
				}
			}
			else if (firstMoveBite.startsWith("(time)"))
			{
				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": incomplete move" << std::endl;
					return ret;
				}
			}
			else if (firstMoveBite.startsWith("(challenge)"))
			{
				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": incomplete move" << std::endl;
					return ret;
				}

				if (!ret->hasPositions())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": a challenge bonus before any play" << std::endl;
					return ret;
				}

				int scoreAddition = 0;
				if (!readSignedInt(strings.front(), &scoreAddition))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": challenge bonus is not a number" << std::endl;
					return ret;
				}

				Quackle::Move move = ret->currentPosition().moveMade();
				move.setScoreAddition(scoreAddition);
				ret->currentPosition().setMoveMade(move);
			}
			else
			{
				const QString positionString = firstMoveBite;

				strings.pop_front();

				if (strings.isEmpty())
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": incomplete move" << std::endl;
					return ret;
				}

				const QString placeTiles = strings.front();
				strings.pop_front();

				// if score is negative, it is rescored later to the proper score
				int score = -1;

				if (!strings.isEmpty() && !readSignedInt(strings.front(), &score))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": score is not a number" << std::endl;
					return ret;
				}

				Quackle::LetterString encodedTiles;
				if (!encodeGCGField(placeTiles, Quackle::LetterString::maxSize, &encodedTiles))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": played tiles too long" << std::endl;
					return ret;
				}

				move = Quackle::Move::createPlaceMove(Util::qstringToString(positionString), encodedTiles);
				move.score = score;
			}

			if (move.isAMove())
			{
				if (ret->hasPositions())
					ret->commitCandidate(canMaintainCrosses);
				else
					ret->addPosition();
				applyPendingRacks(ret, &pendingRacks);

				if (move.action == Quackle::Move::Place && !ret->currentPosition().board().isMoveOnBoard(move))
				{
					UVcerr << "GCG error reading " << Util::qstringToString(line) << ": play does not fit on the board" << std::endl;
					return ret;
				}

				ret->currentPosition().setCurrentPlayerRack(rack);
				ret->currentPosition().ensureMovePrettiness(move);
				ret->currentPosition().ensureMoveTilesDoNotIncludePlayThru(move);

				int correctScore = ret->currentPosition().calculateScore(move);
				if (move.score < 0)
				{
					move.score = correctScore;
				}
				else
				{
					if (correctScore != move.score)
					{
						move.setScoreAddition(move.score - correctScore);
						move.score = correctScore;
					}
				}

				ret->currentPosition().setMoveMade(move);
			}
		}
	}

	if (!gameStarted)
	{
		if (!startGame(ret, players))
		{
			UVcerr << "GCG error: the file names no player" << std::endl;
			return ret;
		}
	}

	if (!ret->hasPositions() || !ret->currentPosition().gameOver())
	{
		if (ret->hasPositions())
			ret->commitCandidate(canMaintainCrosses);
		else
			ret->addPosition();

		if (hasIncompleteRack)
		{
			ret->currentPosition().setCurrentPlayerRack(incompleteRack);
		}

		// after #incomplete, which #rack overrides
		applyPendingRacks(ret, &pendingRacks);
	}

	return ret;
}

bool GCGIO::readSignedInt(const QString &intString, int *value) const
{
	QString bonus = intString;
	int sign = 1;

	if (bonus.startsWith("+"))
	{
		bonus = bonus.right(bonus.length() - 1);
	}
	else if (bonus.startsWith("-"))
	{
		sign = -1;
		bonus = bonus.right(bonus.length() - 1);
	}

	bool isInt = false;
	const int magnitude = bonus.toInt(&isInt);
	if (!isInt)
		return false;

	*value = sign * magnitude;
	return true;
}

bool GCGIO::canRead(QTextStream &stream) const
{
	QString firstChunk;
	stream >> firstChunk;
	if (firstChunk.startsWith("#"))
		return true;

	return false;
}

void GCGIO::write(const Quackle::Game &game, QTextStream &stream)
{
	Quackle::PlayerList players = game.players();
	SET_QTEXTSTREAM_TO_UTF8(stream);
	stream << "#character-encoding UTF-8" << m_endl;
	for (Quackle::PlayerList::iterator it = players.begin(); it != players.end(); ++it)
	{
		stream << "#player" << (*it).id() + 1 << " " << Util::uvStringToQString((*it).abbreviatedName()) << " "
			   << Util::uvStringToQString((*it).name()) << m_endl;
	}

	if (!game.title().empty())
		stream << "#title " << Util::uvStringToQString(game.title()) << m_endl;

	if (!game.description().empty())
		stream << "#description " << Util::uvStringToQString(game.description()) << m_endl;

	const Quackle::PositionList::const_iterator end(game.history().end());
	for (Quackle::PositionList::const_iterator it = game.history().begin(); it != end; ++it)
	{
		Quackle::Move move = (*it).committedMove();
		move.setPrettyTiles((*it).board().prettyTilesOfMove(move));

		if (move.isAMove())
		{
			int outputScore = move.score;
			int outputScoreAddition = move.scoreAddition();

			// special case != 5 score additions;
			// GCG has no way to specify them, so we roll the score addition
			// into the regular score silently
			if (outputScoreAddition != 5)
			{
				outputScore = move.score + move.scoreAddition();
				outputScoreAddition = 0;
			}

			QString rackString = Util::letterStringToQString((*it).currentPlayer().rack().alphaTiles());
			if (move.action == Quackle::Move::UnusedTilesBonusError || rackString.isEmpty())
				rackString = "_";
			stream << ">" << Util::uvStringToQString((*it).currentPlayer().abbreviatedName()) << ": " << rackString << " "
				   << Util::uvStringToQString(move.toString()) << " +" << outputScore << " " << outputScore + (*it).currentPlayer().score()
				   << m_endl;

			if (move.isChallengedPhoney())
			{
				stream << ">" << Util::uvStringToQString((*it).currentPlayer().abbreviatedName()) << ": " << rackString << " --  -"
					   << outputScore << " " << move.effectiveScore() + (*it).currentPlayer().score() << m_endl;
			}

			if (outputScoreAddition != 0)
			{
				QString nextRack = "UNKNOWN";
				bool foundOne = false;
				for (Quackle::PositionList::const_iterator secondIterator = it; secondIterator != end; ++secondIterator)
				{
					if ((*secondIterator).currentPlayer().id() == (*it).currentPlayer().id())
					{
						if (foundOne)
						{
							nextRack = Util::letterStringToQString((*secondIterator).currentPlayer().rack().alphaTiles());
							break;
						}
						else
						{
							foundOne = true;
							continue;
						}
					}
				}

				stream << ">" << Util::uvStringToQString((*it).currentPlayer().abbreviatedName()) << ": " << nextRack << " (challenge) "
					   << ((outputScoreAddition > 0) ? "+" : "") << outputScoreAddition << " "
					   << (outputScoreAddition + outputScore + (*it).currentPlayer().score()) << m_endl;
			}
		}

		if (!(*it).explanatoryNote().empty())
			stream << "#note " << Util::uvStringToQString((*it).explanatoryNote()) << m_endl;
	}

	const Quackle::GamePosition &lastPosition = game.history().lastPosition();

	if (!lastPosition.gameOver())
	{
		QString rackString = Util::letterStringToQString(lastPosition.currentPlayer().rack().alphaTiles());
		stream << "#rack" << lastPosition.currentPlayer().id() + 1 << " " << (rackString.isEmpty() ? "_" : rackString) << m_endl;
	}
}

QString GCGIO::filter() const
{
	return QString("*.gcg");
}
