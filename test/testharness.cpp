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

#include <iostream>
#include <limits>
#include <algorithm>
#include <set>

#include <bogowinplayer.h>
#include <computerplayercollection.h>
#include <resolvent.h>
#include <datamanager.h>
#include <endgameplayer.h>
#include <game.h>
#include <gameparameters.h>
#include <lexiconparameters.h>
#include <strategyparameters.h>
#include <enumerator.h>
#include <reporter.h>
#include <sim.h>

#include <quackleio/dictimplementation.h>
#include <quackleio/flexiblealphabet.h>
#include <quackleio/froggetopt.h>
#include <quackleio/gcgio.h>
#include <quackleio/util.h>

#include "trademarkedboards.h"
#include "testharness.h"

using namespace std;
using namespace Quackle;

static Quackle::ThreadQoS checkThreadQoS(const QString &qos)
{
	if (qos == "efficient")
		return Quackle::ThreadQoS::EnergyEfficient;
	if (qos == "balanced")
		return Quackle::ThreadQoS::Balanced;
	if (qos == "performance")
		return Quackle::ThreadQoS::Performance;

	UVcout << "Thread QoS " << QuackleIO::Util::qstringToString(qos) << " not recognized!" << endl;
	exit(1);
}

// A player that delegates its move hands these down, so setting them on the
// selected player reaches whichever player actually does the simming.
static void applyThreadSettings(ComputerPlayer *player, const QString &threadString, const QString &qosString)
{
	if (!player || (threadString.isNull() && qosString.isNull()))
		return;

	const Quackle::ThreadQoS qos = qosString.isNull() ? player->threadQoS() : checkThreadQoS(qosString);
	const size_t count = threadString.isNull() ? Quackle::Simulator::recommendedThreadCount(qos) : threadString.toULong();

	player->setThreadCount(count, qos);
}

static ComputerPlayer *checkPlayerName(const QString &computer)
{
	bool playerFound = false;
	const Quackle::Player &player = QUACKLE_COMPUTER_PLAYERS.playerForName(QuackleIO::Util::qstringToString(computer), playerFound);
	if (playerFound)
	{
		return player.computerPlayer();
	}
	else
	{
		UVcout << "Computer " << QuackleIO::Util::qstringToString(computer) << " not found!" << endl;
		exit(1);
	}
}

TestHarness::TestHarness()
	: m_computerPlayerToTest(0), m_computerPlayer2ToTest(0), m_quiet(false)
{
	m_gamesDir = "games";
	m_dataManager.setComputerPlayers(Quackle::ComputerPlayerCollection::fullCollection());
}

TestHarness::~TestHarness() {}

const char *usage = "Optional arguments:\n"
					"--computer=; sets the computer player (default 'Speedy Player').\n"
					"--mode=\n"
					"       'positions' (default) runs computer player all positions.\n"
					"       'report' asks computer player for report on all positions.\n"
					"       'htmlreport' asks for html report on all positions.\n"
					"       'selfplay' runs 1000 selfplay games.\n"
					"       'playability' output info for computing playability values.\n"
					"       'enumerate' lists all racks.\n"
					"       'staticleaves' output static leave values of racks in 'racks' file.\n"
					"       'randomracks' spit out random racks (forever?).\n"
					"       'leavecalc' spit out roughish values of leaves in 'leaves' file.\n"
					"       'anagram' anagrams letters supplied in --letters.\n"
					"       'cputopology' dumps detected CPU topology and thread pool sizing.\n"
					"       'sim' checks the simulator's accumulators.\n"
					"       'fixedstring' checks the LetterString capacity invariant.\n"
					"       'lexiconfiles' checks that malformed lexicon files are refused.\n"
					"       'strategyfiles' checks that malformed strategy files are refused.\n"
					"       'gcgfiles' checks that malformed gcg files are refused.\n"
					"       'gcgcorpus' reads every gcg in positions/malformed.\n"
					"--position=game.gcg; this option can be repeated to specify positions\n"
					"                     to test.\n"
					"--lexicon=; sets the lexicon (default 'nwl23').\n"
					"--alphabet=; sets the alphabet (default 'english').\n"
					"--seed=integer; seed the rng for reproducible sessions.\n"
					"--report; generate reports for selfplay games (default false).\n"
					"--letters; letters to anagram.\n"
					"--build; when mode is anagram, do not require that all letters be used.\n"
					"--quiet; print nothing during selfplay games (default false).\n"
					"--repetitions=integer; the number of games for selfplay (default 1000).\n"
					"--threads=integer; simulation worker threads for the computer players.\n"
					"--qos=efficient|balanced|performance; simulation thread priority. Also sets\n"
					"      the thread count this machine advises at that priority, unless\n"
					"      --threads says otherwise.\n";

void TestHarness::executeFromArguments()
{
	GetOpt opts;

	QString mode;
	QString computer;
	QString computer2;
	QString seedString;
	QString repString;
	QString threadString;
	QString qosString;
	bool build;
	QString letters;
	bool help;
	bool report;
	unsigned int seed = numeric_limits<unsigned int>::max();
	unsigned int reps = 1000;

	opts.addOption('c', "computer", &computer);
	opts.addOption('d', "computer2", &computer2);
	opts.addOption('a', "alphabet", &m_alphabet);
	opts.addOption('l', "lexicon", &m_lexicon);
	opts.addOption('m', "mode", &mode);
	opts.addOption('s', "seed", &seedString);
	opts.addOption('r', "repetitions", &repString);
	opts.addOption('t', "letters", &letters);
	opts.addOption('n', "threads", &threadString);
	opts.addOption('q', "qos", &qosString);
	opts.addRepeatableOption("position", &m_positions);

	opts.addSwitch("report", &report);
	opts.addSwitch("build", &build);
	opts.addSwitch("quiet", &m_quiet);
	opts.addSwitch("help", &help);

	if (!opts.parse())
		return;

	if (help)
	{
		UVcout << usage << endl;
		return;
	}

	if (mode.isNull())
		mode = "positions";
	if (computer.isNull())
		computer = "Speedy Player";
	if (computer2.isNull())
		computer2 = computer;
	if (m_lexicon.isNull())
		m_lexicon = "nwl23";
	if (m_alphabet.isNull())
		m_alphabet = "english";
	if (!seedString.isNull())
		seed = seedString.toUInt();
	if (!repString.isNull())
		reps = repString.toUInt();

	m_computerPlayerToTest = checkPlayerName(computer);
	m_computerPlayer2ToTest = checkPlayerName(computer2);

	startUp();

	applyThreadSettings(m_computerPlayerToTest, threadString, qosString);
	if (m_computerPlayer2ToTest != m_computerPlayerToTest)
		applyThreadSettings(m_computerPlayer2ToTest, threadString, qosString);

	// Apply the seed before dispatching to any mode so that every lever --
	// not just selfplay -- produces reproducible results. Tile drawing (used
	// when reading positions with unknown racks, when replaying games for
	// reports, and during selfplay) all pulls from this RNG.
	if (seed != numeric_limits<unsigned int>::max())
	{
		UVcout << "using seed " << seed << endl;
		m_dataManager.seedRandomNumbers(seed);
	}

	if (mode == "positions")
		testPositions();
	else if (mode == "report")
		testReport(false);
	else if (mode == "htmlreport")
		testReport(true);
	else if (mode == "enumerate")
		enumerateAll();
	else if (mode == "staticleaves")
		staticLeaves(QString("racks"));
	else if (mode == "randomracks")
		randomRacks();
	else if (mode == "leavecalc")
		leaveCalc(QString("leaves"));
	else if (mode == "anagram")
		anagram(letters, build);
	else if (mode == "selfplay")
		selfPlayGames(seed, reps, report, false);
	else if (mode == "playability")
		selfPlayGames(seed, reps, report, true);
	else if (mode == "worddump")
		wordDump();
	else if (mode == "bingos")
		bingos();
	else if (mode == "cputopology")
		cpuTopology();
	else if (mode == "sim")
		simulation();
	else if (mode == "fixedstring")
		fixedStringBounds();
	else if (mode == "lexiconfiles")
		lexiconFiles();
	else if (mode == "strategyfiles")
		strategyFiles();
	else if (mode == "gcgfiles")
		gcgFiles();
	else if (mode == "gcgcorpus")
		gcgCorpus();
}

void TestHarness::startUp()
{
	UVcout << "Starting up.";

	m_dataManager.setBackupLexicon("nwl23");
	m_dataManager.setAppDataDirectory("../data");

	QString alphabetFile = QuackleIO::Util::stdStringToQString(
		Quackle::AlphabetParameters::findAlphabetFile(QuackleIO::Util::qstringToStdString(m_alphabet)));
	QuackleIO::FlexibleAlphabetParameters *flexure = new QuackleIO::FlexibleAlphabetParameters;
	if (flexure->load(alphabetFile))
	{
		m_dataManager.setAlphabetParameters(flexure);
	}
	else
	{
		UVcerr << "Couldn't load alphabet " << QuackleIO::Util::qstringToString(m_alphabet) << endl;
		delete flexure;
	}

	m_dataManager.setBoardParameters(new ScrabbleBoard());

	m_dataManager.lexiconParameters()->loadDawg(
		Quackle::LexiconParameters::findDictionaryFile(QuackleIO::Util::qstringToStdString(m_lexicon + ".dawg")));
	UVcout << ".";

	m_dataManager.lexiconParameters()->loadGaddag(
		Quackle::LexiconParameters::findDictionaryFile(QuackleIO::Util::qstringToStdString(m_lexicon + ".gaddag")));
	UVcout << ".";

	if (m_alphabet == "english")
		m_dataManager.setBackupLexicon("default_english");

	m_dataManager.strategyParameters()->initialize(QuackleIO::Util::qstringToStdString(m_lexicon));

	UVcout << endl;

	m_gamesDir = QString("games_PLAYERNAME_%1").arg(QDateTime::currentDateTime().toString("dd.MM_hh.mm.ss"));
}

void TestHarness::testFromFile(const QString &file)
{
	UVcout << "Testing game from " << QuackleIO::Util::qstringToString(file) << endl;
	Quackle::Game *game = createNewGame(file);
	if (game)
	{
		testPosition(game->currentPosition(), computerPlayerToTest());
	}

	delete game;
}

double TestHarness::leaveSim(const Rack &R, int iterations)
{
	double sum = 0.0;

	UVcout << R << endl;
	Bag B;
	B.removeLetters(R.tiles());

	int tilesToLeave = QUACKLE_DATAMANAGER->randomInteger(14, 92);

	for (int i = 0; i < iterations; i++)
	{
		Quackle::Game game;

		Quackle::PlayerList players;

		Quackle::Player compyA(m_computerPlayerToTest->name() + MARK_UV(" A"), Quackle::Player::ComputerPlayerType, 0);
		compyA.setAbbreviatedName(MARK_UV("A"));
		compyA.setComputerPlayer(m_computerPlayerToTest);
		players.push_back(compyA);

		Quackle::Player compyB(m_computerPlayer2ToTest->name() + MARK_UV(" B"), Quackle::Player::ComputerPlayerType, 1);
		compyB.setAbbreviatedName(MARK_UV("B"));
		compyB.setComputerPlayer(m_computerPlayer2ToTest);
		players.push_back(compyB);

		game.setPlayers(players);
		game.associateKnownComputerPlayers();

		game.addPosition();

		game.currentPosition().setCurrentPlayerRack(Rack(""), true);
		game.currentPosition().setOppRack(Rack(""), true);

		Bag startBag = B;
		game.currentPosition().setBag(startBag);

		game.addPosition();

		UVcout << "NEW GAME" << endl;

		while (game.currentPosition().bag().size() > tilesToLeave)
		{
			if (game.currentPosition().gameOver())
			{
				UVcout << "GAME OVER" << endl;
				break;
			}

			const Quackle::Player player(game.currentPosition().currentPlayer());
			Quackle::Move compMove(game.haveComputerPlay());
			UVcout << "with " << player.rack() << ", " << player.name() << " commits to " << compMove << endl;
		}

		game.currentPosition().setCurrentPlayerRack(R, true);
		Quackle::Move compMove(game.haveComputerPlay());
		sum += compMove.equity;
	}

	return sum / iterations;
}

void TestHarness::leaveCalc(const QString &filename)
{
	QuackleIO::GCGIO io;
	QFile file(filename);

	if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
	{
		UVcout << "Could not open file " << QuackleIO::Util::qstringToString(filename) << endl;
		return;
	}

	QTextStream in(&file);

	const int iterations = 10;

	while (!in.atEnd())
	{
		QString line = in.readLine();
		Rack rack(QuackleIO::Util::encode(line));
		double value = leaveSim(rack, iterations);
		UVcout << "leavecalc: " << rack << " " << value << endl;
	}

	file.close();
}

void TestHarness::randomRacks()
{
	for (;;)
	{
		Game game;

		Quackle::PlayerList players;

		Player compyA(m_computerPlayerToTest->name() + MARK_UV(" A"), Quackle::Player::ComputerPlayerType, 0);
		compyA.setAbbreviatedName(MARK_UV("A"));
		compyA.setComputerPlayer(m_computerPlayerToTest);
		players.push_back(compyA);

		game.setPlayers(players);

		game.addPosition();

		UVcout << game.currentPosition().currentPlayer().rack() << endl;
	}
}

void TestHarness::staticLeaves(const QString &filename)
{
	QuackleIO::GCGIO io;
	QFile file(filename);

	if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
	{
		UVcout << "Could not open file " << QuackleIO::Util::qstringToString(filename) << endl;
		return;
	}

	QTextStream in(&file);

	Quackle::Game game;

	Quackle::PlayerList players;

	Quackle::Player compyA(m_computerPlayerToTest->name() + MARK_UV(" A"), Quackle::Player::ComputerPlayerType, 0);
	compyA.setAbbreviatedName(MARK_UV("A"));
	compyA.setComputerPlayer(m_computerPlayerToTest);
	players.push_back(compyA);

	Quackle::Player compyB(m_computerPlayer2ToTest->name() + MARK_UV(" B"), Quackle::Player::ComputerPlayerType, 1);
	compyB.setAbbreviatedName(MARK_UV("B"));
	compyB.setComputerPlayer(m_computerPlayer2ToTest);
	players.push_back(compyB);

	game.setPlayers(players);
	game.associateKnownComputerPlayers();

	game.addPosition();

	while (!in.atEnd())
	{
		QString line = in.readLine();
		Rack rack(QuackleIO::Util::encode(line));
		game.currentPosition().setCurrentPlayerRack(rack);
		Move move = game.currentPosition().staticBestMove();
		// Move scoredExch = game.currentPosition().scoreMove(exchZero);
		// UVcout << rack << " " << scoredExch << endl;
		UVcout << rack << " " << move << endl;
	}

	file.close();
}

void TestHarness::enumerateAll()
{
	Quackle::Bag B;
	Enumerator E(B);
	ProbableRackList racks;
	E.enumerate(&racks);
	for (ProbableRackList::iterator it = racks.begin(); it != racks.end(); ++it)
		UVcout << (*it).rack << " " << (*it).probability << endl;
}

struct PowerRack
{
	PowerRack(ProbableRack &r)
		: rack(r.rack), stemProbability(r.probability), usableTiles(0), power(0)
	{
	}

	Rack rack;
	double stemProbability; /* MSP */
	int usableTiles; /* UT */
	double power; /* MMPR */
};

typedef vector<PowerRack> PowerRackList;

static bool powerSort(const PowerRack &r1, const PowerRack &r2)
{
	return r1.power > r2.power;
}

// Looks for a single letter that acts to pluralize words based on the assumption
// that it will make a very common last letter in the lexicon.
static Letter findPluarlizer()
{
	// generate all the words in the lexicon
	Generator gen;
	int flags = Generator::AnagramRearrange | Generator::AddAnyLetters | Generator::ClearBlanknesses;
	WordList all = gen.anagramLetters("", flags);

	// count the frequency of occurrence of the final letter
	const int allLetters = QUACKLE_FIRST_LETTER + QUACKLE_MAXIMUM_ALPHABET_SIZE;
	int endCounts[allLetters];
	for (int j = 0; j < allLetters; j++)
	{
		endCounts[j] = 0;
	}
	for (WordList::iterator it = all.begin(); it != all.end(); ++it)
	{
		LetterString word = *it;
		Letter last = word[word.length() - 1];
		endCounts[last]++;
	}

	// find the most common and 2nd most common final letters
	int maxEndCnt = 0;
	int maxEndLetter = QUACKLE_NULL_MARK;
	int max2EndCnt = 0;
	int max2EndLetter = QUACKLE_NULL_MARK;
	for (int j = 0; j < allLetters; j++)
	{
		if (endCounts[j] > maxEndCnt)
		{
			max2EndCnt = maxEndCnt;
			max2EndLetter = maxEndLetter;
			maxEndCnt = endCounts[j];
			maxEndLetter = j;
		}
		else if (endCounts[j] > max2EndCnt)
		{
			max2EndCnt = endCounts[j];
			max2EndLetter = j;
		}
	}

	//     UVcout << QUACKLE_ALPHABET_PARAMETERS->userVisible(maxEndLetter)
	// 	   << " " << endCounts[maxEndLetter] << endl;
	//     UVcout << QUACKLE_ALPHABET_PARAMETERS->userVisible(max2EndLetter)
	// 	   << " " << endCounts[max2EndLetter] << endl;

	// We found a pluralizer if it is much more common, otherwise this
	// language doesn't seem to have one.
	if (endCounts[maxEndLetter] > 2 * endCounts[max2EndLetter])
	{
		UVcout << QUACKLE_ALPHABET_PARAMETERS->userVisible(maxEndLetter) << " is the pluralizer" << endl;
		return maxEndLetter;
	}
	return QUACKLE_NULL_MARK;
}

void TestHarness::bingos()
{
	Letter pluralizer = findPluarlizer();

	// enumerate all racks not considering blanks
	Quackle::Bag B;
	int blankCnt = 0;
	while (B.removeLetter(QUACKLE_BLANK_MARK))
	{
		++blankCnt;
	}
	Enumerator E(B);
	ProbableRackList enumRacks;
	E.enumerate(&enumRacks, 6);

	// convert probable racks to power racks for extra fields
	PowerRackList racks;
	for (ProbableRackList::iterator it = enumRacks.begin(); it != enumRacks.end(); ++it)
	{
		racks.push_back(PowerRack(*it));
	}

	// get counts of all non-blank letters
	Letter start = QUACKLE_ALPHABET_PARAMETERS->firstLetter();
	Letter end = QUACKLE_ALPHABET_PARAMETERS->lastLetter();
	char bagCounts[QUACKLE_FIRST_LETTER + QUACKLE_MAXIMUM_ALPHABET_SIZE];
	B.letterCounts(bagCounts);

	Generator gen;
	int cnt = 0;
	for (PowerRackList::iterator it = racks.begin(); it != racks.end(); ++it)
	{
		LetterString letters(it->rack.tiles());

		char rackCounts[QUACKLE_FIRST_LETTER + QUACKLE_MAXIMUM_ALPHABET_SIZE];
		String::counts(letters, rackCounts);

		if (++cnt % 1000 == 0)
		{
			UVcout << "stem: " << QUACKLE_ALPHABET_PARAMETERS->userVisible(letters) << " (" << cnt << " / " << racks.size() << ")" << endl;
		}

		// Count how many tiles combine with rack to make a bingo
		int usableTiles = 0;
		for (Letter c = start; c <= end; ++c)
		{
			if (bagCounts[c] <= rackCounts[c])
			{
				continue; // none left in bag to draw
			}
			int flags = Generator::AnagramRearrange | Generator::SingleMatch;
			WordList anagrams = gen.anagramLetters(letters + c, flags);
			if (anagrams.size() > 0)
			{
				usableTiles += bagCounts[c] - rackCounts[c]; // count all in the bag
			}
		}

		// if we can make anything we can also do so with blanks
		if (usableTiles > 0)
		{
			usableTiles += blankCnt;
		}
		it->usableTiles = usableTiles;
		if (rackCounts[pluralizer])
		{
			// Baron: "However, due to the frequent retention of the S in
			// actual play, its attributed frequency was subsequently increased
			// artificially 50%".  I generalized 'S' to a pluralizer for
			// multi-language support.
			it->stemProbability *= 1.5;
		}
		it->power = it->stemProbability * usableTiles;
	}

	sort(racks.begin(), racks.end(), powerSort);

	// Normalize max MSP to 1 (or 1.5 if it contains pluralizer) and MMPR
	double scale = 1 / racks.begin()->stemProbability;
	if (racks.begin()->rack.contains(LetterString(1, pluralizer)))
	{
		scale *= 1.5;
	}
	for (PowerRackList::iterator it = racks.begin(); it != racks.end(); ++it)
	{
		it->stemProbability *= scale;
		it->power *= scale;
	}

	// dump results
	for (PowerRackList::iterator it = racks.begin(); it != racks.end(); ++it)
	{
		UVcout << it->rack << " " << it->stemProbability << " " << it->usableTiles << " " << it->power << endl;
	}
}

void TestHarness::testPosition(const Quackle::GamePosition &position, Quackle::ComputerPlayer *player)
{
	player->setPosition(position);

	ProbableRackList racks;
	Quackle::Bag unseenBag = position.unseenBag();

	if (unseenBag.size() <= QUACKLE_PARAMETERS->rackSize() + 3)
	{
		Enumerator enumerator(unseenBag);
		enumerator.enumerate(&racks);
		UVcout << racks.size() << " enumerations: " << endl;
		for (ProbableRackList::iterator it = racks.begin(); it != racks.end(); ++it)
			UVcout << (*it).rack << " " << (*it).probability << endl;
	}

	const int movesToShow = 10;
	UVcout << "Testing " << computerPlayerToTest()->name() << " on:" << endl;
	UVcout << position << endl;
	UVcout << "Generating moves..." << endl;

	MoveList moves = computerPlayerToTest()->moves(movesToShow);

	for (Quackle::MoveList::const_iterator it = moves.begin(); it != moves.end(); ++it)
	{
		UVcout << *it << endl;
	}
}

void TestHarness::anagram(const QString &letters, bool build)
{
	QuackleIO::DictImplementation dict;
	Dict::WordList list = dict.query(letters, build ? Dict::Querier::NoRequireAllLetters : Dict::Querier::None);

	for (Dict::WordList::Iterator it = list.begin(); it != list.end(); ++it)
	{
		UVcout << QuackleIO::Util::qstringToString((*it).word);
		if ((*it).british)
			UVcout << "#";
		UVcout << endl;
	}
}

Quackle::Game *TestHarness::createNewGame(const QString &filename)
{
	QuackleIO::GCGIO io;
	QFile file(filename);

	if (!file.open(QIODevice::ReadOnly | QIODevice::Text))
	{
		UVcout << "Could not open gcg " << QuackleIO::Util::qstringToString(filename) << endl;
		return 0;
	}

	QTextStream in(&file);
	Quackle::Game *game = io.read(in, QuackleIO::Logania::MaintainBoardPreparation);
	file.close();

	return game;
}

void TestHarness::testPositions()
{
	UVcout << "Testing " << m_positions.size() << " positions with " << m_computerPlayerToTest->name() << "." << endl;
	for (QStringList::iterator it = m_positions.begin(); it != m_positions.end(); ++it)
		testFromFile(*it);
}

void TestHarness::testReport(bool html)
{
	UVcout << "Reporting on " << m_positions.size() << " positions with " << m_computerPlayerToTest->name() << "." << endl;
	for (QStringList::iterator it = m_positions.begin(); it != m_positions.end(); ++it)
	{
		Quackle::Game *game = createNewGame(*it);
		if (game)
		{
			if (html)
			{
				UVcout << game->currentPosition().board().htmlBoard(45) << endl;
			}
			else
			{
				UVString report;
				Quackle::Reporter::reportGame(*game, m_computerPlayerToTest, &report);
				UVcout << report << endl;
			}
		}

		delete game;
	}
}

void TestHarness::selfPlayGames(unsigned int seed, unsigned int reps, bool reports, bool playability)
{
	// Seeding is handled centrally in executeFromArguments() so that every
	// mode is reproducible; seed is unused here.
	(void)seed;

	for (unsigned int i = 0; i < reps; i++)
		selfPlayGame(i, reports, playability);
}

void TestHarness::selfPlayGame(unsigned int gameNumber, bool reports, bool playability)
{
	Quackle::Game game;

	Quackle::PlayerList players;

	Quackle::Player compyA(m_computerPlayerToTest->name() + MARK_UV(" A"), Quackle::Player::ComputerPlayerType, 0);
	compyA.setAbbreviatedName(MARK_UV("A"));
	compyA.setComputerPlayer(m_computerPlayerToTest);
	players.push_back(compyA);

	Quackle::Player compyB(m_computerPlayer2ToTest->name() + MARK_UV(" B"), Quackle::Player::ComputerPlayerType, 1);
	compyB.setAbbreviatedName(MARK_UV("B"));
	compyB.setComputerPlayer(m_computerPlayer2ToTest);
	players.push_back(compyB);

	game.setPlayers(players);
	game.associateKnownComputerPlayers();

	game.addPosition();

	if (!playability)
		UVcout << "NEW GAME (#" << gameNumber << ")" << endl;

	QElapsedTimer time;
	time.start();

	const int playahead = 50;
	int i;
	for (i = 0; i < playahead; ++i)
	{
		if (game.currentPosition().gameOver())
		{
			if (!m_quiet && !playability)
			{
				UVcout << "GAME OVER ";
				GamePosition &pos = game.currentPosition();
				const PlayerList players = pos.endgameAdjustedScores();
				for (PlayerList::const_iterator it = players.begin(); it != players.end(); ++it)
				{
					UVcout << it->name() << " : " << it->score() << " ";
				}
				UVcout << endl;
			}
			break;
		}

		const Quackle::Player player(game.currentPosition().currentPlayer());

		if (!m_quiet)
		{
			if (playability)
			{
				game.currentPosition().kibitz(100);
				Quackle::MoveList moves = game.currentPosition().moves();
				float bestEquity = moves.front().equity - 0.0001f;
				Quackle::MoveList tops;
				for (MoveList::iterator it = moves.begin(); it != moves.end(); ++it)
				{
					if ((*it).equity >= bestEquity)
					{
						tops.push_back(*it);
					}
				}
				std::set<UVString> playabilityWords; // max one hit per word per MoveList
				size_t numTops = tops.size();
				for (const auto &move : tops)
				{
					if (move.action != Move::Place)
						continue;
					MoveList words = game.currentPosition().allWordsFormedBy(move);
					for (const auto &word : words)
						playabilityWords.insert(QUACKLE_ALPHABET_PARAMETERS->userVisible(word.wordTiles()));
				}
				for (const auto &word : playabilityWords)
					UVcout << word << endl;
				int toPlay = QUACKLE_DATAMANAGER->randomInteger(0, (int)numTops - 1);
				game.commitMove(tops[toPlay]);
			}
			else
			{
				Quackle::Move compMove(game.haveComputerPlay());
				UVcout << "with " << player.rack() << ", " << player.name() << " commits to " << compMove << endl;
			}
		}
	}

	int secondsElapsed = static_cast<int>(time.elapsed() / 1000);
	if (!m_quiet && !playability)
	{
		UVcout << "Game " << gameNumber << " played in " << secondsElapsed << " seconds with " << i << " moves" << endl;
	}

	if (!reports)
	{
		return;
	}

	Quackle::StaticPlayer playah;
	UVString report;
	Quackle::Reporter::reportGame(game, &playah, &report);
	if (!m_quiet)
	{
		UVcout << report << endl;
	}

	QString gamesDir = m_gamesDir;
	gamesDir.replace("PLAYERNAME", QuackleIO::Util::uvStringToQString(m_computerPlayerToTest->name()));
	gamesDir.replace(" ", "_");
	QDir::current().mkdir(gamesDir);

	QString joinedCompyName = QuackleIO::Util::uvStringToQString(m_computerPlayer2ToTest->name());
	joinedCompyName.replace(" ", "_");
	QFile outFile(QString("%1/%2-game-%3.gcg").arg(gamesDir).arg(joinedCompyName).arg(gameNumber));

	if (!outFile.open(QIODevice::WriteOnly | QIODevice::Text))
	{
		UVcout << "Could not open gcg output file" << endl;
		return;
	}

	QuackleIO::GCGIO io;
	QTextStream out(&outFile);
	io.write(game, out);

	QFile outFileReport(QString("%1/%2-game-%3.report").arg(gamesDir).arg(joinedCompyName).arg(gameNumber));

	if (!outFileReport.open(QIODevice::WriteOnly | QIODevice::Text))
	{
		UVcout << "Could not open report output file" << endl;
		return;
	}
	QTextStream outReport(&outFileReport);
	outReport << QuackleIO::Util::uvStringToQString(report);
	outReport << "Game played in " << secondsElapsed << " seconds." << Qt::endl;

	outFile.close();
	outFileReport.close();
}

static void dumpGaddag(const GaddagNode *node, const LetterString &prefix)
{
	for (const GaddagNode *child = node->firstChild(); child; child = child->nextSibling())
	{
		Letter childLetter = child->letter();
		LetterString newPrefix(prefix);
		newPrefix += childLetter;

		if (child->isTerminal())
		{
			UVcout << "wordDump: " << QUACKLE_ALPHABET_PARAMETERS->userVisible(newPrefix) << endl;
		}
		if (child->firstChild())
		{
			dumpGaddag(child, newPrefix);
		}
	}
}

void TestHarness::wordDump()
{
	if (QUACKLE_LEXICON_PARAMETERS->hasGaddag())
	{
		dumpGaddag(QUACKLE_LEXICON_PARAMETERS->gaddagRoot(), LetterString());
	}
	else if (QUACKLE_LEXICON_PARAMETERS->hasSomething())
	{
		// Enumerate straight from the dawg so the full word list is available
		// even when no gaddag has been built yet -- e.g. to feed makegaddag.
		Generator gen;
		int flags = Generator::AnagramRearrange | Generator::AddAnyLetters | Generator::ClearBlanknesses;
		WordList all = gen.anagramLetters("", flags);
		for (WordList::const_iterator it = all.begin(); it != all.end(); ++it)
			UVcout << "wordDump: " << QUACKLE_ALPHABET_PARAMETERS->userVisible(*it) << endl;
	}
	else
	{
		UVcout << "wordDump: no lexicon" << endl;
	}
}

void TestHarness::cpuTopology()
{
	const Quackle::CPUTopology &topology = m_dataManager.cpuTopology();

	if (topology.usedGenericFallback())
	{
		UVcout << "WARNING: generic fallback used -- no platform-specific CPU probe was available, "
			   << "or the one for this platform failed. Only the logical core count is known." << endl;
	}

	UVcout << topology.description();
}

namespace
{

int simFailures = 0;

// Pinned so the goldens do not depend on the recording machine's core count.
// Chunk size follows the thread count, and so does how much of a batch an
// abort can still interrupt.
const size_t simThreadCount = 2;

void check(bool condition, const char *what)
{
	UVcout << (condition ? "PASS" : "FAIL") << " " << what << endl;
	if (!condition)
		++simFailures;
}

Quackle::AveragedValue sampled(std::initializer_list<double> values)
{
	Quackle::AveragedValue value;
	for (double v : values)
		value.incorporateValue(v);
	return value;
}

Quackle::Level leveled(std::initializer_list<std::initializer_list<double>> statistics)
{
	Quackle::Level level;
	for (const auto &samples : statistics)
	{
		Quackle::PositionStatistics position;
		position.score = sampled(samples);
		level.statistics.push_back(position);
	}
	return level;
}

void checkLevelListIncorporation()
{
	Quackle::LevelList tall;
	tall.push_back(leveled({ { 20 }, { 30 } }));
	tall.push_back(leveled({ { 40 } }));
	tall.push_back(leveled({}));

	Quackle::LevelList shallow;
	shallow.push_back(leveled({ { 10 } }));

	Quackle::LevelList grown(shallow);
	grown.incorporate(tall);

	check(grown.size() == 3, "merging a taller list grows the level count");
	check(grown[0].statistics.size() == 2, "merging a wider level grows the statistic count");
	check(grown[0].statistics[0].score.incorporatedValues() == 2, "overlapping statistics sum their sample counts");
	check(grown[0].statistics[0].score.valueSum() == 30, "overlapping statistics sum their values");
	check(grown[0].statistics[1].score.incorporatedValues() == 1, "statistics past the destination's width are added");
	check(grown[1].statistics[0].score.valueSum() == 40, "levels past the destination's depth are added");
	check(grown[2].statistics.empty(), "an empty source level adds nothing");

	Quackle::LevelList kept(tall);
	kept.incorporate(shallow);

	check(kept.size() == 3, "merging a shallower list does not truncate");
	check(kept[1].statistics[0].score.valueSum() == 40, "merging a shallower list leaves deeper levels intact");
	check(kept[0].statistics[0].score.incorporatedValues() == 2, "a shallower source still merges where it overlaps");
}

void checkAccumulators(const Quackle::GamePosition &position)
{
	Quackle::Simulator simulator;
	simulator.setThreadCount(simThreadCount);
	simulator.setPosition(position);

	const int plies = 2;
	const int iterations = 8;
	simulator.simulate(plies, iterations);

	check(simulator.iterations() == iterations, "the simulator counts the iterations it ran");

	// Every candidate must come out of a batch with the same number of
	// samples everywhere, or calculateEquity() compares unlike averages.
	bool evenlySampled = !simulator.simmedMoves().empty();
	bool candidateSampled = evenlySampled;
	for (const auto &it : simulator.simmedMoves())
	{
		if (it.residual.incorporatedValues() != iterations || it.gameSpread.incorporatedValues() != iterations
			|| it.wins.incorporatedValues() != iterations)
			evenlySampled = false;

		// level one, player one is the candidate itself; always played
		if (it.levels.empty() || it.levels[0].statistics.empty() || it.levels[0].statistics[0].score.incorporatedValues() != iterations
			|| it.levels[0].statistics[0].bingos.incorporatedValues() != iterations)
			candidateSampled = false;
	}

	check(evenlySampled, "every candidate accumulates one residual, spread and win per iteration");
	check(candidateSampled, "every candidate accumulates one level statistic sample per iteration");

	simulator.resetNumbers();

	bool reset = simulator.iterations() == 0;
	for (const auto &it : simulator.simmedMoves())
		if (it.residual.hasValues() || it.gameSpread.hasValues() || it.wins.hasValues() || !it.levels.empty())
			reset = false;

	check(reset, "resetNumbers clears every accumulator");
}

void checkChunkSizing()
{
	check(Quackle::Simulator::iterationsPerChunk(8, 1, 100) > 1, "a lone candidate batches iterations to fill the pool");
	check(Quackle::Simulator::iterationsPerChunk(8, 200, 100) == 1, "a candidate list wider than the pool batches one iteration");
	check(Quackle::Simulator::iterationsPerChunk(8, 1, 3) == 3, "a chunk never exceeds the iterations remaining");
	check(Quackle::Simulator::iterationsPerChunk(0, 4, 10) == 1, "a chunk is at least one iteration");
	check(Quackle::Simulator::iterationsPerChunk(8, 0, 10) == 1, "an empty candidate list still yields a chunk");
}

struct LogShape
{
	bool readable = false;
	bool wellFormed = false;
	bool nested = false;
	QList<int> indices;
	QList<int> playaheads;

	bool indicesRunTo(int iterations) const
	{
		if (indices.size() != iterations)
			return false;
		for (int i = 0; i < indices.size(); ++i)
			if (indices[i] != i + 1)
				return false;
		return true;
	}

	bool everyIterationHas(int candidates) const
	{
		if (playaheads.isEmpty() || candidates <= 0)
			return false;
		for (int count : playaheads)
			if (count != candidates)
				return false;
		return true;
	}
};

LogShape readLogShape(const QString &path)
{
	LogShape shape;

	QFile file(path);
	if (!file.open(QIODevice::ReadOnly))
		return shape;

	shape.readable = true;
	shape.nested = true;

	QXmlStreamReader xml(&file);
	QStringList open;

	while (!xml.atEnd())
	{
		xml.readNext();

		if (xml.isStartElement())
		{
			const QString name = xml.name().toString();
			const QString parent = open.isEmpty() ? QString() : open.last();

			if (name == "iteration")
			{
				shape.nested = shape.nested && parent == "simulation";
				shape.indices.append(xml.attributes().value("index").toInt());
				shape.playaheads.append(0);
			}
			else if (name == "playahead")
			{
				shape.nested = shape.nested && parent == "iteration";
				if (!shape.playaheads.isEmpty())
					++shape.playaheads.last();
			}
			else if (name == "ply")
			{
				shape.nested = shape.nested && parent == "playahead";
			}

			open.append(name);
		}
		else if (xml.isEndElement() && !open.isEmpty())
		{
			open.removeLast();
		}
	}

	shape.wellFormed = !xml.hasError();

	file.close();
	QFile::remove(path);

	return shape;
}

// The log embeds playahead values, which the workers' unseeded rngs make
// nondeterministic, so only its structure can be asserted.
void checkLog(const Quackle::GamePosition &position)
{
	const QString logPath("sim.log");
	QFile::remove(logPath);

	const int iterations = 3;
	int candidates = 0;

	{
		Quackle::Simulator simulator;
		simulator.setThreadCount(simThreadCount);
		simulator.setLogfile(logPath.toStdString(), false);
		simulator.setPosition(position);

		for (const auto &it : simulator.simmedMoves())
			if (it.includeInSimulation())
				++candidates;

		simulator.simulate(2, iterations);
		simulator.closeLogfile();
	}

	const LogShape shape = readLogShape(logPath);

	check(shape.readable, "the simulation log was written");
	check(shape.wellFormed, "the simulation log is well-formed xml");
	check(shape.nested, "plies nest in playaheads nest in iterations");
	check(shape.indices.size() == iterations, "the log holds one iteration element per iteration");
	check(shape.indicesRunTo(iterations), "iteration indices run 1..n in order");
	check(shape.everyIterationHas(candidates), "every iteration logs one playahead per candidate");
}

int narrowToOneCandidate(Quackle::Simulator &simulator)
{
	Quackle::MoveList one;
	if (!simulator.simmedMoves().empty())
		one.push_back(simulator.simmedMoves().front().move);
	simulator.setIncludedMoves(one);

	int included = 0;
	for (const auto &it : simulator.simmedMoves())
		if (it.includeInSimulation())
			++included;
	return included;
}

bool sampledExactly(const Quackle::Simulator &simulator, int iterations)
{
	bool any = false;
	for (const auto &it : simulator.simmedMoves())
	{
		if (!it.includeInSimulation())
			continue;
		any = true;

		if (it.residual.incorporatedValues() != iterations || it.gameSpread.incorporatedValues() != iterations
			|| it.wins.incorporatedValues() != iterations)
			return false;

		if (iterations > 0
			&& (it.levels.empty() || it.levels[0].statistics.empty()
				|| it.levels[0].statistics[0].score.incorporatedValues() != iterations))
			return false;
	}
	return any;
}

// SmartBogowin's shape: one candidate, many iterations. Nothing else in this
// mode leaves the pool with so little to chew on per iteration.
void checkSingleCandidateBatch(const Quackle::GamePosition &position)
{
	const QString logPath("sim.log");
	QFile::remove(logPath);

	// deliberately not a round number, so a batch that rounds its work up or
	// down runs a different count than asked
	const int iterations = 21;
	int included = 0;

	{
		Quackle::Simulator simulator;
		simulator.setThreadCount(simThreadCount);
		simulator.setLogfile(logPath.toStdString(), false);
		simulator.setPosition(position);
		included = narrowToOneCandidate(simulator);

		// otherwise this runs one iteration at a time and proves nothing
		check(Quackle::Simulator::iterationsPerChunk(simulator.threadCount(), included, iterations) > 1,
			"one candidate puts more than one iteration in flight");

		simulator.simulate(2, iterations);

		check(included == 1, "the batch narrowed to a single candidate");
		check(simulator.iterations() == iterations, "a single-candidate batch runs exactly the iterations asked");
		check(sampledExactly(simulator, iterations), "a single-candidate batch samples every iteration");

		simulator.closeLogfile();
	}

	const LogShape shape = readLogShape(logPath);

	check(shape.wellFormed, "the single-candidate log is well-formed xml");
	check(shape.indicesRunTo(iterations), "the single-candidate log holds every iteration in order");
	check(shape.everyIterationHas(included), "the single-candidate log holds one playahead per iteration");
}

class AbortAfter : public Quackle::ComputerDispatch
{
public:
	explicit AbortAfter(int calls)
		: m_remaining(calls)
	{
	}

	bool shouldAbort() override { return m_remaining-- <= 0; }
	void signalFractionDone(double) override {}

private:
	int m_remaining;
};

void checkAbort(const Quackle::GamePosition &position)
{
	const int iterations = 20;

	{
		Quackle::Simulator simulator;
		simulator.setThreadCount(simThreadCount);
		simulator.setPosition(position);
		AbortAfter immediately(0);
		simulator.setDispatch(&immediately);
		simulator.simulate(2, iterations);

		check(simulator.iterations() == 0, "aborting before the first iteration runs none");
		check(sampledExactly(simulator, 0), "aborting before the first iteration accumulates nothing");
	}

	Quackle::Simulator simulator;
	simulator.setThreadCount(simThreadCount);
	simulator.setPosition(position);
	AbortAfter partway(1);
	simulator.setDispatch(&partway);
	simulator.simulate(2, iterations);

	const int ran = simulator.iterations();
	check(ran > 0 && ran < iterations, "aborting partway stops short of the requested iterations");
	// An abort must not leave candidates at different sample counts, or
	// calculateEquity() compares averages over unlike populations.
	check(sampledExactly(simulator, ran), "an aborted batch leaves every candidate evenly sampled");

	// Returning with replies still in flight would let this next batch pop
	// them and count another iteration's samples as its own.
	simulator.setDispatch(0);
	simulator.resetNumbers();
	const int after = 4;
	simulator.simulate(2, after);

	check(simulator.iterations() == after, "a batch after an abort runs its own iterations");
	check(sampledExactly(simulator, after), "an abort leaves no replies behind for the next batch");
}
}

void TestHarness::simulation()
{
	checkLevelListIncorporation();
	checkChunkSizing();

	Quackle::Game game;
	Quackle::PlayerList players;

	Quackle::Player compyA(m_computerPlayerToTest->name() + MARK_UV(" A"), Quackle::Player::ComputerPlayerType, 0);
	compyA.setAbbreviatedName(MARK_UV("A"));
	compyA.setComputerPlayer(m_computerPlayerToTest);
	players.push_back(compyA);

	Quackle::Player compyB(m_computerPlayer2ToTest->name() + MARK_UV(" B"), Quackle::Player::ComputerPlayerType, 1);
	compyB.setAbbreviatedName(MARK_UV("B"));
	compyB.setComputerPlayer(m_computerPlayer2ToTest);
	players.push_back(compyB);

	game.setPlayers(players);
	game.associateKnownComputerPlayers();
	game.addPosition();
	game.currentPosition().kibitz(4);

	checkAccumulators(game.currentPosition());
	checkLog(game.currentPosition());
	checkSingleCandidateBatch(game.currentPosition());
	checkAbort(game.currentPosition());

	if (simFailures > 0)
	{
		UVcout << simFailures << " simulator check(s) failed" << endl;
		exit(1);
	}

	UVcout << "all simulator checks passed" << endl;
}

namespace
{

int boundFailures = 0;

void boundCheck(bool condition, const char *what)
{
	UVcout << (condition ? "PASS" : "FAIL") << " " << what << endl;
	if (!condition)
		++boundFailures;
}

UVString repeatedLetters(unsigned int count)
{
	UVString ret;
	for (unsigned int i = 0; i < count; ++i)
		ret += MARK_UV('A');
	return ret;
}

// A move spanning a full row of a maximum-size board, alternating played-thru
// and new tiles: the shape whose marked-up rendering is nearly twice as long as
// the move itself.
Quackle::Move alternatingFullRowMove(Quackle::Board *board)
{
	const Quackle::Letter letter = (Quackle::Letter)QUACKLE_FIRST_LETTER;
	const int width = board->width();

	Quackle::LetterString tiles;
	for (int col = 0; col < width; ++col)
	{
		if (col % 2 == 0)
		{
			Quackle::LetterString single;
			single += letter;
			board->makeMove(Quackle::Move::createPlaceMove(0, col, true, single));
			tiles += QUACKLE_PLAYED_THRU_MARK;
		}
		else
		{
			tiles += letter;
		}
	}

	Quackle::Move move = Quackle::Move::createPlaceMove(0, 0, true, tiles);
	move.setPrettyTiles(board->prettyTilesOfMove(move));
	return move;
}

bool laidNoTiles(const Quackle::Game &game)
{
	return !game.hasPositions() || game.currentPosition().board().isEmpty();
}

bool readLaidNoTiles(const QString &gcg)
{
	QString text(gcg);
	QTextStream stream(&text, QIODevice::ReadOnly);
	QuackleIO::GCGIO io;
	Quackle::Game *game = io.read(stream, QuackleIO::Logania::MaintainBoardPreparation);
	const bool ret = laidNoTiles(*game);
	delete game;
	return ret;
}

const char *gcgPrologue = "#character-encoding UTF-8\n#player1 a Alice\n#player2 b Bob\n";

}

void TestHarness::fixedStringBounds()
{
	typedef Quackle::LetterString LetterString;

	boundCheck(LetterString::maxSize == QUACKLE_MAXIMUM_BOARD_SIZE + 1, "capacity holds a gaddagized full-row word");

	LetterString full;
	while (full.length() < LetterString::maxSize)
		full += (char)QUACKLE_FIRST_LETTER;
	boundCheck(full.length() == LetterString::maxSize, "fills to capacity");
	boundCheck(full.substr(0, LetterString::maxSize).length() == LetterString::maxSize, "substr spans the whole string");
	boundCheck(full.substr(LetterString::maxSize, 0).empty(), "substr at the end is empty");
	boundCheck(Quackle::String::alphabetize(full).length() == LetterString::maxSize, "alphabetize keeps the length");

	LetterString erased(full);
	erased.erase(erased.end() - 1);
	erased.erase(erased.begin());
	boundCheck(erased.length() == LetterString::maxSize - 2, "erase at both ends");

	UVString leftover;
	const LetterString exact = QUACKLE_ALPHABET_PARAMETERS->encode(repeatedLetters(LetterString::maxSize), &leftover);
	boundCheck(exact.length() == LetterString::maxSize && leftover.empty(), "encode accepts a word of exactly capacity");

	const LetterString overlong = QUACKLE_ALPHABET_PARAMETERS->encode(repeatedLetters(LetterString::maxSize + 5), &leftover);
	boundCheck(overlong.length() == LetterString::maxSize && !leftover.empty(), "encode reports an over-long word as leftover");

	const int boardWidth = QUACKLE_BOARD_PARAMETERS->width();
	const int boardHeight = QUACKLE_BOARD_PARAMETERS->height();
	QUACKLE_BOARD_PARAMETERS->setWidth(QUACKLE_MAXIMUM_BOARD_SIZE);
	QUACKLE_BOARD_PARAMETERS->setHeight(QUACKLE_MAXIMUM_BOARD_SIZE);
	Quackle::Board wide;
	wide.prepareEmptyBoard();
	const Quackle::Move spanning = alternatingFullRowMove(&wide);
	boundCheck(spanning.prettyTiles().length() == (unsigned int)QUACKLE_MAXIMUM_BOARD_SIZE, "filled-in tiles stay within capacity");
	boundCheck(spanning.displayTiles().length() > LetterString::maxSize, "marked-up tiles outgrow a LetterString");
	QUACKLE_BOARD_PARAMETERS->setWidth(boardWidth);
	QUACKLE_BOARD_PARAMETERS->setHeight(boardHeight);

	boundCheck(!readLaidNoTiles(QString(gcgPrologue) + ">a: AEINRST 8D RETINAS +64 64\n"), "a well-formed play is read");
	boundCheck(
		readLaidNoTiles(QString(gcgPrologue) + ">a: " + QString(60, 'A') + " 8D RETINAS +64 64\n"), "an over-long GCG rack is refused");
	boundCheck(readLaidNoTiles(QString(gcgPrologue) + ">a: AEINRST -4000000 +0 0\n"), "an over-large GCG exchange count is refused");
	boundCheck(readLaidNoTiles(QString(gcgPrologue) + ">a: AEINRST 8A " + QString(30, 'A') + " +10 10\n"),
		"a GCG play running off the board is refused");

	if (boundFailures > 0)
	{
		UVcout << boundFailures << " bound check(s) failed" << endl;
		exit(1);
	}

	UVcout << "all bound checks passed" << endl;
}

namespace
{

int lexiconFailures = 0;

void lexiconCheck(bool condition, const char *what)
{
	UVcout << (condition ? "PASS" : "FAIL") << " " << what << endl;
	if (!condition)
		++lexiconFailures;
}

// A v1 dawg header: version byte, 16-byte lexicon hash, 3-byte word count, the
// alphabet's size, then that many space-terminated utf8 letters.
string dawgHeader(char hashByte, int alphabetSize)
{
	string header(1, (char)1);
	header.append(16, hashByte);
	header.append(3, (char)0);
	header += (char)alphabetSize;
	for (int i = 0; i < alphabetSize; ++i)
	{
		header += (char)('A' + i % 26);
		header += ' ';
	}
	return header;
}

string dawgNode(unsigned int pointer, unsigned char letterBits, bool lastchild, unsigned int playability)
{
	string node;
	node += (char)((pointer >> 16) & 0xFF);
	node += (char)((pointer >> 8) & 0xFF);
	node += (char)(pointer & 0xFF);
	node += (char)(letterBits | (lastchild ? 64 : 0));
	node += (char)((playability >> 16) & 0xFF);
	node += (char)((playability >> 8) & 0xFF);
	node += (char)(playability & 0xFF);
	return node;
}

// What DawgFactory writes for node 0: the blank mark biased below the first
// letter, which is why the loader's letter check has to skip this one node.
string dawgRootNode()
{
	return dawgNode(1, (unsigned char)((QUACKLE_BLANK_MARK - QUACKLE_FIRST_LETTER) & 0x3F), true, 0);
}

// A two-node dawg holding the single word "A". In the v1 format a nonzero
// playability is what marks a node as a word terminator.
string wellFormedDawg(char hashByte)
{
	return dawgHeader(hashByte, 26) + dawgRootNode() + dawgNode(0, 0, true, 1);
}

// A v1 gaddag header: version byte then the 16-byte lexicon hash.
string gaddagHeader(char hashByte)
{
	return string(1, (char)1) + string(16, hashByte);
}

string gaddagNode(unsigned int offset, Quackle::Letter letter, bool terminal, bool lastSibling)
{
	string node;
	node += (char)((offset >> 16) & 0xFF);
	node += (char)((offset >> 8) & 0xFF);
	node += (char)(offset & 0xFF);
	node += (char)(letter | (terminal ? 0x40 : 0) | (lastSibling ? 0x80 : 0));
	return node;
}

// The gaddag counterpart of wellFormedDawg: a root whose one child is "A".
// Child pointers here are offsets from the node holding them.
string wellFormedGaddag(char hashByte)
{
	return gaddagHeader(hashByte) + gaddagNode(1, QUACKLE_GADDAG_SEPARATOR, false, true) + gaddagNode(0, QUACKLE_FIRST_LETTER, true, true);
}

string writeTestFile(const QString &path, const string &contents)
{
	const string filename = QuackleIO::Util::qstringToStdString(path);
	ofstream out(filename.c_str(), ios::out | ios::binary);
	out.write(contents.data(), (streamsize)contents.size());
	out.close();
	return filename;
}

bool dawgLoads(Quackle::LexiconParameters *lexicon, const QString &dir, const string &contents)
{
	lexicon->loadDawg(writeTestFile(dir + "/candidate.dawg", contents));
	return lexicon->hasDawg();
}

bool gaddagLoads(Quackle::LexiconParameters *lexicon, const QString &dir, const string &contents)
{
	lexicon->loadGaddag(writeTestFile(dir + "/candidate.gaddag", contents));
	return lexicon->hasGaddag();
}

}

void TestHarness::lexiconFiles()
{
	Quackle::LexiconParameters *lexicon = m_dataManager.lexiconParameters();
	const bool startedWithLexicon = lexicon->hasDawg();

	QTemporaryDir temp;
	if (!temp.isValid())
	{
		UVcout << "FAIL could not create a temp directory for the test files" << endl;
		exit(1);
	}
	const QString dir = temp.path();

	const char hashByte = 0x5A;
	const string dawg = wellFormedDawg(hashByte);
	const string header = dawgHeader(hashByte, 26);

	lexiconCheck(!dawgLoads(lexicon, dir, string()), "an empty dawg is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, string(1, (char)9) + dawg.substr(1)), "a dawg of an unknown version is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header.substr(0, 10)), "a dawg with a truncated header is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, dawgHeader(hashByte, 0)), "a dawg claiming an empty alphabet is refused");
	lexiconCheck(
		!dawgLoads(lexicon, dir, header.substr(0, 20) + string(1, (char)0xFF)), "a dawg claiming an over-large alphabet is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header), "a dawg with no nodes is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header + dawgRootNode()), "a dawg with nothing but a root node is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, dawg.substr(0, dawg.size() - 3)), "a dawg cut short of a node boundary is refused");
	lexiconCheck(
		!dawgLoads(lexicon, dir, header + dawgRootNode() + dawgNode(99, 0, true, 1)), "a dawg pointing past its last node is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header + dawgRootNode() + dawgNode(0, 0, false, 1)),
		"a dawg ending in the middle of a sibling list is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header + dawgRootNode() + dawgNode(0, 60, true, 1)),
		"a dawg holding a letter off the alphabet is refused");
	lexiconCheck(!dawgLoads(lexicon, dir, header + dawgRootNode() + dawgNode(2, 0, true, 1) + dawgNode(1, 1, true, 1)),
		"a dawg whose nodes form a cycle is refused");

	lexiconCheck(dawgLoads(lexicon, dir, dawg), "a well-formed dawg is accepted");
	lexiconCheck(lexicon->dawgNodeCount() == 2, "the dawg's node count is recorded at load");

	const string gaddag = wellFormedGaddag(hashByte);

	lexiconCheck(!gaddagLoads(lexicon, dir, string()), "an empty gaddag is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir, gaddagHeader(hashByte)), "a gaddag with no nodes is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir, gaddag.substr(0, gaddag.size() - 2)), "a gaddag cut short of a node boundary is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir, wellFormedGaddag(0x2D)), "a gaddag built from another lexicon is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir,
					 gaddagHeader(hashByte) + gaddagNode(99, QUACKLE_GADDAG_SEPARATOR, false, true)
						 + gaddagNode(0, QUACKLE_FIRST_LETTER, true, true)),
		"a gaddag pointing past its last node is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir,
					 gaddagHeader(hashByte) + gaddagNode(1, QUACKLE_GADDAG_SEPARATOR, false, true)
						 + gaddagNode(0, QUACKLE_FIRST_LETTER, true, false)),
		"a gaddag ending in the middle of a sibling list is refused");
	lexiconCheck(!gaddagLoads(lexicon, dir,
					 gaddagHeader(hashByte) + gaddagNode(1, QUACKLE_GADDAG_SEPARATOR, false, true) + gaddagNode(0, 63, true, true)),
		"a gaddag holding a letter off the alphabet is refused");

	lexiconCheck(gaddagLoads(lexicon, dir, gaddag), "a well-formed gaddag is accepted");
	lexiconCheck(lexicon->gaddagNodeCount() == 2, "the gaddag's node count is recorded at load");

	lexicon->unloadDawg();
	lexiconCheck(!gaddagLoads(lexicon, dir, gaddag), "a gaddag with no dawg to check it against is refused");

	lexicon->unloadAll();
	lexiconCheck(!lexicon->hasSomething(), "the lexicon unloads");
	lexiconCheck(!readLaidNoTiles(QString(gcgPrologue) + ">a: AEINRST 8D RETINAS +64 64\n"), "a gcg is read with no lexicon loaded");

	if (startedWithLexicon)
	{
		lexicon->loadDawg(Quackle::LexiconParameters::findDictionaryFile(QuackleIO::Util::qstringToStdString(m_lexicon + ".dawg")));
		lexiconCheck(lexicon->hasDawg(), "the real lexicon loads again after all of that");
	}

	if (lexiconFailures > 0)
	{
		UVcout << lexiconFailures << " lexicon file check(s) failed" << endl;
		exit(1);
	}

	UVcout << "all lexicon file checks passed" << endl;
}

namespace
{

int strategyFailures = 0;

void strategyCheck(bool condition, const char *what)
{
	UVcout << (condition ? "PASS" : "FAIL") << " " << what << endl;
	if (!condition)
		++strategyFailures;
}

// One superleaves record: the leave's length, its letters, then its value as a
// fraction byte and an integer byte, which the loader reads as
// (integer * 256 + fraction) / 256 - 128.
string superleavesRecord(unsigned char length, const string &letters, unsigned char valueInteger)
{
	string record(1, (char)length);
	record += letters;
	record += (char)0;
	record += (char)valueInteger;
	return record;
}

// Writes one file of a candidate lexicon's strategy directory and loads from it,
// clearing what an earlier check left so each one stands alone. The files not
// written fall back to the shipped lexicon's, so a check asserts only on the
// file it wrote.
void loadStrategy(Quackle::StrategyParameters *strategy, const QString &dir, const QString &file, const string &contents)
{
	const QString candidate = dir + "/strategy/candidate";
	for (const QString &stale : QDir(candidate).entryList(QDir::Files))
		QFile::remove(candidate + "/" + stale);

	writeTestFile(candidate + "/" + file, contents);
	strategy->initialize("candidate");
}

}

void TestHarness::strategyFiles()
{
	Quackle::StrategyParameters *strategy = m_dataManager.strategyParameters();

	QTemporaryDir temp;
	if (!temp.isValid() || !QDir().mkpath(temp.path() + "/strategy/candidate"))
	{
		UVcout << "FAIL could not create a temp directory for the test files" << endl;
		exit(1);
	}
	const QString dir = temp.path();

	const string realUserDataDirectory = m_dataManager.userDataDirectory();
	m_dataManager.setUserDataDirectory(QuackleIO::Util::qstringToStdString(dir));

	const Quackle::Letter a = QUACKLE_FIRST_LETTER;
	const Quackle::Letter b = QUACKLE_FIRST_LETTER + 1;

	Quackle::LetterString leaveA;
	leaveA += a;

	loadStrategy(strategy, dir, "superleaves", superleavesRecord(1, string(1, (char)a), 130));
	strategyCheck(strategy->hasSuperleaves() && strategy->superleave(leaveA) == 2.0, "a well-formed superleaves file is accepted");
	loadStrategy(strategy, dir, "superleaves",
		superleavesRecord((unsigned char)Quackle::LetterString::maxSize, string(Quackle::LetterString::maxSize, (char)a), 130));
	strategyCheck(strategy->hasSuperleaves(), "a leave that fills a LetterString is accepted");
	loadStrategy(strategy, dir, "superleaves", superleavesRecord(0xFF, string(0xFF, (char)a), 130));
	strategyCheck(!strategy->hasSuperleaves(), "a superleaves file whose leave outgrows a LetterString is refused");

	loadStrategy(strategy, dir, "bogowin", "0 1 0.5\n");
	strategyCheck(strategy->hasBogowin() && strategy->bogowin(0, 1, 0) == 0.5, "a well-formed bogowin file is accepted");
	loadStrategy(strategy, dir, "bogowin", "0 94 0.5\n");
	strategyCheck(!strategy->hasBogowin(), "a bogowin file naming more unseen tiles than its table holds is refused");
	loadStrategy(strategy, dir, "bogowin", "99999 1 0.5\n");
	strategyCheck(!strategy->hasBogowin(), "a bogowin file naming a lead past its table is refused");
	loadStrategy(strategy, dir, "bogowin", "-2147483648 1 0.5\n");
	strategyCheck(!strategy->hasBogowin(), "a bogowin file naming a lead that would overflow the row is refused");

	loadStrategy(strategy, dir, "worths", "A 1\nB 3\n");
	strategyCheck(strategy->tileWorth(a) == 1 && strategy->tileWorth(b) == 3, "a well-formed worths file is accepted");
	loadStrategy(strategy, dir, "worths", "? 5\n");
	strategyCheck(strategy->tileWorth(QUACKLE_BLANK_MARK) == 5, "a worths file naming the blank is accepted");
	loadStrategy(strategy, dir, "worths", "A 1\na 2\nB 3\n");
	strategyCheck(strategy->tileWorth(a) == 1 && strategy->tileWorth(b) == 0, "a worths file naming a played blank stops the read");

	loadStrategy(strategy, dir, "syn2", "AB 1\nBB 3\n");
	strategyCheck(strategy->syn2(a, b) == 1 && strategy->syn2(b, b) == 3, "a well-formed syn2 file is accepted");
	loadStrategy(strategy, dir, "syn2", "?? -1\n");
	strategyCheck(strategy->syn2(QUACKLE_BLANK_MARK, QUACKLE_BLANK_MARK) == -1, "a syn2 file naming two blanks is accepted");
	loadStrategy(strategy, dir, "syn2", "AB 1\naB 2\nBB 3\n");
	strategyCheck(strategy->syn2(a, b) == 1 && strategy->syn2(b, b) == 0, "a syn2 file naming a played blank stops the read");

	m_dataManager.setUserDataDirectory(realUserDataDirectory);
	strategy->initialize(QuackleIO::Util::qstringToStdString(m_lexicon));
	strategyCheck(strategy->hasSuperleaves(), "the real strategy files load again after all of that");

	if (strategyFailures > 0)
	{
		UVcout << strategyFailures << " strategy file check(s) failed" << endl;
		exit(1);
	}

	UVcout << "all strategy file checks passed" << endl;
}

namespace
{

int gcgFailures = 0;

void gcgCheck(bool condition, const char *what)
{
	UVcout << (condition ? "PASS" : "FAIL") << " " << what << endl;
	if (!condition)
		++gcgFailures;
}

// Uses a game the way a caller does, since a malformed file tends to come apart
// in the walk rather than in the read. Mirrored in fuzz/fuzzgcg.cpp.
void walkGame(const Quackle::Game &game)
{
	for (const auto &position : game.history())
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
}

// Reads a gcg and walks the result. Returns the number of positions read, which
// is zero when the file was refused outright and one when the read stopped at
// the first bad line of a longer file.
int positionsRead(const QString &gcg)
{
	QString text(gcg);
	QTextStream stream(&text, QIODevice::ReadOnly);
	QuackleIO::GCGIO io;
	Quackle::Game *game = io.read(stream, QuackleIO::Logania::MaintainBoardPreparation);

	walkGame(*game);

	const int ret = (int)game->history().size();
	delete game;
	return ret;
}

// The rack a player holds in one position of the game read from gcg, spelled as
// a gcg spells it; empty if the file was refused. A negative positionIndex
// counts back from the last position.
QString rackRead(const QString &gcg, int playerID, int positionIndex)
{
	QString text(gcg);
	QTextStream stream(&text, QIODevice::ReadOnly);
	QuackleIO::GCGIO io;
	Quackle::Game *game = io.read(stream, QuackleIO::Logania::MaintainBoardPreparation);

	const Quackle::History &history = game->history();
	const int index = positionIndex < 0 ? (int)history.size() + positionIndex : positionIndex;

	QString ret;
	if (index >= 0 && index < (int)history.size())
		for (const auto &player : history[index].players())
			if (player.id() == playerID)
				ret = QuackleIO::Util::letterStringToQString(player.rack().alphaTiles());

	delete game;
	return ret;
}

}

void TestHarness::gcgFiles()
{
	const QString prologue(gcgPrologue);
	const QString play(">a: AEINRST 8D RETINAS +64 64\n");
	const QString overFull(QUACKLE_PARAMETERS->rackSize() + 1, 'A');

	gcgCheck(positionsRead(prologue + play) == 2, "a well-formed game is read");

	gcgCheck(positionsRead("") == 0, "an empty file is refused");
	gcgCheck(positionsRead("#title nobody here\n") == 0, "a file naming no player is refused");
	gcgCheck(positionsRead(play) == 0, "a play by a player the file never named is refused");
	gcgCheck(positionsRead("#player1 a Alice\n#player2 b Bob\n") == 1, "a file naming players and no plays opens a game");

	gcgCheck(positionsRead(prologue + ">a: AEINRST --\n") == 0, "a challenge before any play is refused");
	gcgCheck(positionsRead(prologue + ">a: AEINRST (challenge) +5\n") == 0, "a challenge bonus before any play is refused");
	gcgCheck(positionsRead(prologue + ">a: (AB)\n") == 0, "an unused-tile bonus with no score is refused");
	gcgCheck(positionsRead(prologue + ">a: AEINRST 8D\n") == 0, "a play with no tiles is refused");
	gcgCheck(positionsRead(prologue + ">a: AEINRST 8D RETINAS\n") == 2, "a play with no score field is scored by us");

	gcgCheck(
		positionsRead(prologue + ">a: " + overFull + " 8D RETINAS +64 64\n") == 0, "a rack of more tiles than a rack holds is refused");
	gcgCheck(
		positionsRead(prologue + ">a: AEINRST -" + overFull + " +0 0\n") == 0, "an exchange of more tiles than a rack holds is refused");
	gcgCheck(positionsRead(prologue + ">a: (" + overFull + ") +40 40\n") == 0, "an unused-tile bonus of more than a rack holds is refused");
	gcgCheck(positionsRead(prologue + "#incomplete " + overFull + "\n") == 0, "an over-full #incomplete is refused");
	gcgCheck(positionsRead(prologue + play + "#rack1 " + overFull + "\n") == 1, "an over-full #rack stops the read");
	gcgCheck(positionsRead(prologue + "#rack1 " + overFull + "\n") == 0, "an over-full #rack before any play is refused");

	gcgCheck(rackRead(prologue + "#rack1 AEINRST\n", 0, 0) == "AEINRST", "a #rack in a file with no plays is read");
	gcgCheck(rackRead(prologue + "#rack2 BCDFGHJ\n" + play, 1, 0) == "BCDFGHJ", "a #rack before the first play lands on it");
	gcgCheck(rackRead(prologue + play + "#rack2 BCDFGHJ\n", 1, -1) == "BCDFGHJ", "a #rack after a play lands on the next turn");
	gcgCheck(rackRead(prologue + "#rack1 AEINRST\n#incomplete BCDFGHJ\n", 0, 0) == "AEINRST", "a #rack overrides an #incomplete");
	gcgCheck(
		rackRead(prologue + "#rack1 aEINRST\n", 0, 0) == "?EINRST", "a blank written into a #rack as a played letter reads as a blank");
	gcgCheck(
		rackRead(prologue + ">a: aEINRST 8D RETINAS +64 64\n", 0, 0) == "?EINRST", "a blank written into a play's rack reads as a blank");

	gcgCheck(positionsRead(prologue + ">a: AEINRST 8D RETINAS +sixtyfour 64\n") == 0, "a play whose score is not a number is refused");
	gcgCheck(positionsRead(prologue + ">a: AEINRST 8D RETINAS +99999999999 64\n") == 0, "a play whose score outgrows an int is refused");
	gcgCheck(positionsRead(prologue + ">a: (AB) +two 2\n") == 0, "an unused-tile bonus that is not a number is refused");
	gcgCheck(positionsRead(prologue + play + ">a: AEINRST (challenge) +five 69\n") == 1,
		"a challenge bonus that is not a number stops the read");

	gcgCheck(positionsRead(prologue + ">a: AEINRST ZZ99 RETINAS +64 64\n") == 1, "a play at a position off the board stops the read");
	gcgCheck(positionsRead(prologue + ">a: AEINRST " + QChar(0x00e9) + "8 RETINAS +64 64\n") == 1,
		"a play at a position past ascii stops the read");
	gcgCheck(positionsRead(prologue + "#rackZ AB\n" + play) == 2, "a #rack naming no player is ignored");
	gcgCheck(positionsRead(prologue + "#character-encoding not-an-encoding\n" + play) == 2, "an unknown character encoding is ignored");
	gcgCheck(positionsRead("#playerZ a Alice\n#player2 b Bob\n" + play) == 2, "a #player naming no number is read");

	// Enough players to drain the bag, so the first play ends the game and the
	// unused tiles of every other player are gathered into one LetterString.
	Quackle::Bag fullBag;
	fullBag.prepareFullBag();
	QString crowd;
	for (int i = 1; i <= fullBag.fullBagTileCount() / QUACKLE_PARAMETERS->rackSize() + 1; ++i)
		crowd += QString("#player%1 p%1 Player%1\n").arg(i);
	gcgCheck(positionsRead(crowd + ">p1: AEINRST 8D RETINAS +64 64\n") == 2, "a game of more players than the bag can seat is read");

	if (gcgFailures > 0)
	{
		UVcout << gcgFailures << " gcg file check(s) failed" << endl;
		exit(1);
	}

	UVcout << "all gcg file checks passed" << endl;
}

void TestHarness::gcgCorpus()
{
	const QString dir("positions/malformed");
	const QStringList files = QDir(dir).entryList(QStringList("*.gcg"), QDir::Files, QDir::Name);

	if (files.isEmpty())
	{
		// On stdout, where the regression golden will catch it: a corpus that
		// failed to stage must not pass as a run with nothing to say.
		UVcout << "no gcg files in " << QuackleIO::Util::qstringToString(dir) << endl;
		exit(1);
	}

	for (const QString &file : files)
	{
		// stderr, which the golden does not capture, so a file can be added to
		// the corpus without re-recording anything.
		UVcerr << "reading " << QuackleIO::Util::qstringToString(file) << endl;

		QuackleIO::GCGIO io;
		Quackle::Game *game = io.read(dir + "/" + file, QuackleIO::Logania::MaintainBoardPreparation);
		walkGame(*game);
		delete game;
	}

	// The only line on stdout, and the whole assertion: reaching it means every
	// file was read and walked without taking the process down. Fixed text, so
	// the golden does not move when the corpus grows.
	UVcout << "the malformed gcg corpus reads" << endl;
}
