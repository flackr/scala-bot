package tests.hgroup.level6

import scala_bot.basics._
import scala_bot.test.{fullyKnown, hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.{FStatus, HGroup}

import cats.effect.unsafe.implicits.global
import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class General extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("understands a tccm"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "r2", "g4", "r5", "b4"),
			Vector("g1", "b3", "r2", "y3", "p3")
		))
		.pipe(takeTurn("Alice clues red to Bob"))
		.pipe(takeTurn("Bob plays r1", "y5"))
		.pipe(takeTurn("Cathy clues 2 to Bob"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)

	test("understands a tccm on self"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g2", "y5", "g4", "r5", "b4"),
			Vector("g1", "b3", "r2", "y3", "p3")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 1,2)"))
		.pipe(takeTurn("Alice plays r1 (slot 1)"))
		.pipe(takeTurn("Bob clues 2 to Alice (slot 2)"))

		hasStatus(game, Alice, 5, CardStatus.ChopMoved)

	test("recognizes a tempo clue stall"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "g2", "r4", "y3"),
			Vector("b5", "y5", "g5", "r5"),
			Vector("b4", "p3", "g1", "g1")
		),
			starting = Donald
		)
		.pipe(takeTurn("Donald clues 5 to Cathy"))
		.pipe(takeTurn("Alice clues green to Bob"))
		.pipe(takeTurn("Bob plays g1 (slot 1)", "y2"))
		.pipe(takeTurn("Cathy clues 2 to Bob"))

		hasStatus(game, Bob, 4, CardStatus.None)

	test("doesn't tccm if getting a chop moved card"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "g2", "r1", "y2"),
			Vector("b5", "y5", "g5", "r5"),
			Vector("b4", "p3", "g1", "g4")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 1, 1, 1, 1))
		)
		.pipe(takeTurn("Donald clues 1 to Bob"))
		.pipe(takeTurn("Alice clues yellow to Bob"))

		hasStatus(game, Bob, 2, CardStatus.None)

	test("doesn't tccm if getting a playable in other hand"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p1", "p2", "r1", "y1"),
			Vector("b2", "y5", "g3", "y3"),
			Vector("b4", "p4", "g1", "g1")
		),
			starting = Cathy,
			playStacks = Some(Vector(2, 2, 2, 2, 0)),
			discarded = Vector("y3")
		)
		.pipe(takeTurn("Cathy clues purple to Bob"))
		.pipe(takeTurn("Donald clues 3 to Cathy"))
		.pipe(takeTurn("Alice clues 2 to Bob"))		// p2 play unlocks Cathy's touched g3

		hasStatus(game, Bob, 4, CardStatus.None)

	test("doesn't tccm if the card was already playing symmetrically"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b2", "r3", "r1", "y1"),
			Vector("p1", "y5", "g3", "y3"),
			Vector("b4", "p4", "g1", "g1")
		),
		)
		.pipe(takeTurn("Alice clues purple to Cathy"))
		.pipe(takeTurn("Bob clues purple to Cathy"))

		hasStatus(game, Cathy, 4, CardStatus.None)

	test("tccms if a card was already playing but unknown"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r1", "y1", "r4", "r4", "y4"),
			Vector("g4", "g4", "b4", "b4", "y2")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 2 to Cathy"))
		.pipe(takeTurn("Cathy clues 1 to Bob"))
		.pipe(takeTurn("Alice clues yellow to Cathy"))

		hasStatus(game, Cathy, 4, CardStatus.ChopMoved)

	// test("doesn't tccm if the card was already playing asymmetrically 1"):
	// 	val game = setup(HGroup.atLevel(6), Vector(
	// 		Vector("xx", "xx", "xx", "xx"),
	// 		Vector("b2", "r5", "p4", "p3"),
	// 		Vector("p5", "y5", "g3", "y3"),
	// 		Vector("b4", "p4", "g1", "g1")
	// 	),
	// 		starting = Cathy,
	// 		playStacks = Some(Vector(0, 0, 0, 0, 2))
	// 	)
	// 	.pipe(takeTurn("Cathy clues purple to Bob"))
	// 	.pipe(takeTurn("Donald clues 5 to Alice (slot 4)"))
	// 	.pipe(takeTurn("Alice clues 4 to Bob"))

	// 	hasStatus(game, Bob, 2, CardStatus.None)

	test("prefers interpreting a tccm over tcm"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b4", "b4", "g4", "r5", "r4"),
			Vector("g3", "y4", "y1", "y5", "b3")
		),
			starting = Cathy,
			playStacks = Some(Vector(4, 0, 0, 0, 0)),
			init = preClue[HGroup](Alice, 5, Vector("5"))
		)
		.pipe(takeTurn("Cathy clues red to Alice (slots 2,5)"))

		// Slot 4 should be chop moved, but not slot 3.
		hasStatus(game, Alice, 4, CardStatus.ChopMoved)
		hasStatus(game, Alice, 3, CardStatus.None)

class FocusShifting extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("interprets a simple focus shift"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4", "p4"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues blue to Alice (slots 2,3)"))
		.pipe(takeTurn("Cathy clues blue to Alice (slots 2,3)"))

		// Note that this also causes a tempo clue chop move.
		hasInfs(game, None, Alice, 2, Vector("b1"))
		hasInfs(game, None, Alice, 3, Vector("b2"))

	test("interprets a focus shift when touching a finessed card"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r4", "y4", "g4", "b4"),
			Vector("r4", "y4", "g4", "b4"),
			Vector("r2", "p4", "p4", "y3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Donald"))
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("r1"))
		.pipe(takeTurn("Cathy clues red to Alice (slots 1,3)"))

		hasInfs(game, None, Alice, 3, Vector("r3"))

	test("doesn't stomp on an unconfirmed finessed card with a focus-shifted play clue"):
		// Adapted from https://hanab.live/shared-replay/2094023#40
		// Donald clues 4 to Cathy (r4), finessing Bob's r2 and Cathy's chop-moved r3, while k4 is playable.
		// Cathy needs to see Bob blind-play r2 to distinguish r4 from k4, so Alice must not clue red to Bob
		// (which touches unclued r2 alongside clued r5 and would look like an explicit play of r2 if Cathy had k4).
		val unconfirmed = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r2", "y4", "b4", "r5"),
			Vector("r4", "g1", "g3", "r3"),
			Vector("y3", "g5", "r1", "b5")
		),
			starting = Donald,
			variant = TestVariant.Black5,
			playStacks = Some(Vector(1, 1, 2, 4, 3)),
			clueTokens = 3,
			init =
				preClue[HGroup](Bob, 4, Seq("5")) andThen
				((g: HGroup) => g.withMeta(g.state.hands(Cathy.ordinal)(3))(_.copy(status = CardStatus.ChopMoved)))
		)
		.pipe(takeTurn("Donald clues 4 to Cathy"))

		val stomped = takeTurn("Alice clues red to Bob")(unconfirmed)
		assertEquals(stomped.lastMove, Some(ClueInterp.Mistake))
		assert(unconfirmed.takeAction.unsafeRunSync() != PerformAction.Colour(Bob.ordinal, 0))

		// When the focus of the finesse IS playable right after the stomped card plays (e.g. r2 -> r3 with k3 playable),
		// stomping r2 won't cause Cathy to play the wrong card, so focus-shifting past r2 onto r4 is not a mistake.
		val playableAfter = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r2", "y4", "b4", "r4"),
			Vector("r3", "g1", "g3", "y3"),
			Vector("r2", "g5", "r1", "b5")
		),
			starting = Donald,
			variant = TestVariant.Black5,
			playStacks = Some(Vector(1, 1, 2, 4, 2)),
			clueTokens = 3,
			init = preClue[HGroup](Bob, 4, Seq("4"))
		)
		.pipe(takeTurn("Donald clues 3 to Cathy"))
		.pipe(takeTurn("Alice clues red to Bob"))

		assertEquals(playableAfter.lastMove, Some(ClueInterp.Play))
		hasInfs(playableAfter, None, Bob, 4, Vector("r4"))

		// When the target does NOT infer the focus may be playable (no 4 is playable after r2 plays; Cathy thinks
		// slot 1 is either r4 finesse or g4 connecting through Donald's known g3), Cathy won't misplay slot 1
		// as a direct play, so focus-shifting past Bob's unconfirmed finessed r2 onto r5 is not a mistake.
		val nonePlayable = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r2", "y4", "b4", "r5"),
			Vector("r4", "g1", "y1", "r3"),
			Vector("g3", "r2", "r3", "b5")
		),
			starting = Donald,
			variant = TestVariant.Black5,
			playStacks = Some(Vector(1, 1, 2, 4, 2)),
			clueTokens = 3,
			init =
				fullyKnown[HGroup](Donald, 1, "g3") andThen
				preClue[HGroup](Cathy, 2, Seq("1")) andThen
				preClue[HGroup](Cathy, 3, Seq("1")) andThen
				((g: HGroup) => g
					.withMeta(g.state.hands(Cathy.ordinal)(3))(_.copy(status = CardStatus.ChopMoved))
					.withMeta(g.state.hands(Bob.ordinal)(3))(_.copy(status = CardStatus.ChopMoved)))
		)
		.pipe(takeTurn("Donald clues 4 to Cathy"))
		.tap: g =>
			assert(g.xmeta(g.state.hands(Bob.ordinal)(0)).fStatus.contains(FStatus.PossiblyOn(Cathy.ordinal)))
		.pipe(takeTurn("Alice clues red to Bob"))

		assertEquals(nonePlayable.lastMove, Some(ClueInterp.Play))
		hasInfs(nonePlayable, None, Bob, 4, Vector("r5"))

		// When the finesse IS confirmed (Cathy already knows slot 1 is r3 and both r2s are visible so Bob's r2 is guaranteed finessed),
		// focus-shifting past Bob's finessed r2 onto r4 is valid.
		val confirmed = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r2", "y4", "b4", "r4"),
			Vector("r3", "g1", "g3", "y3"),
			Vector("r2", "g5", "r1", "b5")
		),
			starting = Donald,
			variant = TestVariant.Black5,
			playStacks = Some(Vector(1, 1, 2, 4, 3)),
			clueTokens = 3,
			init =
				preClue[HGroup](Bob, 4, Seq("4")) andThen
				preClue[HGroup](Cathy, 1, Seq("3"))
		)
		.pipe(takeTurn("Donald clues red to Cathy"))
		.pipe(takeTurn("Alice clues red to Bob"))

		assertEquals(confirmed.lastMove, Some(ClueInterp.Play))
		hasInfs(confirmed, None, Bob, 4, Vector("r4"))

		// From the receiver's perspective (Alice as Cathy), if someone gives the stomping clue anyway,
		// seeing the stomped card play does not confirm the unconfirmed finesse (k4 remains possible).
		val receiverStomped = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y3", "g5", "r1", "b5"),
			Vector("b3", "y4", "g4", "k5"),
			Vector("r2", "y4", "b4", "r5")
		),
			starting = Bob,
			variant = TestVariant.Black5,
			playStacks = Some(Vector(1, 1, 2, 4, 3)),
			clueTokens = 3,
			init =
				preClue[HGroup](Alice, 2, Seq("1")) andThen
				preClue[HGroup](Alice, 3, Seq("4")) andThen
				((g: HGroup) => g
					.withMeta(g.state.hands(Alice.ordinal)(3))(_.copy(status = CardStatus.ChopMoved))
					.withMeta(g.state.hands(Donald.ordinal)(3))(_.copy(status = CardStatus.ChopMoved)))
		)
		.pipe(takeTurn("Bob clues 4 to Alice (slots 1,3)"))
		.pipe(takeTurn("Cathy clues red to Donald"))
		.pipe(takeTurn("Donald plays r2", "g1"))

		hasInfs(receiverStomped, None, Alice, 1, Vector("r4", "k4"))

	// Adapted from https://hanab.live/shared-replay/2083283#42
	test("understands focus shifted finesse"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("y5", "b3", "b4", "r4"),
			Vector("b1", "b1", "y3", "b4"),
			Vector("r3", "r1", "r1", "g3")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 2, 2, 2, 5)),
			discarded = Vector("g4", "r4")
		)
		.pipe(takeTurn("Donald clues 4 to Bob")) // 4 save
		.pipe(takeTurn("Alice clues blue to Bob")) // b3, b4 play.
		.tap: g =>
			hasInfs(g, None, Bob, 2, Vector("b3"))
			hasInfs(g, None, Bob, 3, Vector("b4"))
		.pipe(takeTurn("Bob plays b3", "r2"))
		.pipe(takeTurn("Cathy clues 4 to Bob")) // focus shift finesses r4.

		// No 4's are playable so this must be a finesse.
		hasStatus(game, Bob, 1, CardStatus.Finessed)
		hasInfs(game, None, Bob, 1, Vector("r2"))
		hasStatus(game, Donald, 1, CardStatus.Finessed)
		hasInfs(game, None, Donald, 1, Vector("r3"))
		hasInfs(game, None, Bob, 4, Vector("r4", "g4"))

	test("receives a focus shifted finesse"):
		val game = setup(HGroup.atLevel(6), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "b1", "y3", "b4"),
			Vector("r3", "r1", "r1", "g3"),
			Vector("y4", "p1", "p2", "p3")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 2, 2, 2, 5)),
			discarded = Vector("g4", "r4")
		)
		.pipe(takeTurn("Cathy clues 4 to Alice (slots 3,4)")) // 4 save on slot 4
		.pipe(takeTurn("Donald clues blue to Alice (slots 2,3)")) // b3, b4 play
		.tap: g =>
			hasInfs(g, None, Alice, 2, Vector("b3"))
			hasInfs(g, None, Alice, 3, Vector("b4"))
		.pipe(takeTurn("Alice plays b3 (slot 2)"))
		.pipe(takeTurn("Bob clues 4 to Alice (slots 3,4)")) // focus shifts off known playable b4 to slot 4

		// Both r4 (self-finesse r2 -> Cathy r3 -> r4) and g4 (self-finesse g3 -> g4) finesse slot 1.
		hasStatus(game, Alice, 1, CardStatus.Finessed)
		hasInfs(game, None, Alice, 1, Vector("r2", "g3"))
		hasStatus(game, Cathy, 1, CardStatus.Finessed)
		hasInfs(game, None, Cathy, 1, Vector("r3"))
		hasInfs(game, None, Alice, 4, Vector("r4", "g4"))
