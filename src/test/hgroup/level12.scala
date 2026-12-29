package tests.hgroup.level12

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class FocusInversion extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("understands focus inversion"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "p3"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slot 5)"))
		.pipe(takeTurn("Alice plays r1 (slot 5)"))
		.pipe(takeTurn("Bob clues yellow to Alice (slots 1,5)"))

		hasInfs(game, None, Alice, 1, Vector("y1"))
		hasInfs(game, None, Alice, 5, Vector("y2", "y3", "y4", "y5"))

class Stale1s extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("interprets a TCM from a stale 1"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "p3"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Bob discards p3", "r5"))
		.pipe(takeTurn("Cathy clues 1 to Alice (slot 4)"))

		// This is a Trash Chop Move.
		assert(game.meta(game.state.hands(Alice.ordinal)(3)).trash)
		assert(game.common.thinksPlayables(game, Alice.ordinal).isEmpty)
		assertEquals(game.common.thinksTrash(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))
		hasStatus(game, Alice, 5, CardStatus.ChopMoved)

	test("doesn't randomly skip a 1"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "p3"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 3,4)"))

		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(2), game.state.hands(Alice.ordinal)(3)))
		assertEquals(game.common.thinksTrash(game, Alice.ordinal), Vector.empty)

	test("skips a stale 1"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "p3"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Bob discards p3", "r5"))
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 2,3,4)"))
		.tap: g =>
			// This focuses slot 3, and slot 4 is kt.
			assert(g.meta(g.state.hands(Alice.ordinal)(3)).trash)
			assertEquals(g.common.thinksPlayables(g, Alice.ordinal), Vector(g.state.hands(Alice.ordinal)(1), g.state.hands(Alice.ordinal)(2)))
			assertEquals(g.common.thinksTrash(g, Alice.ordinal), Vector(g.state.hands(Alice.ordinal)(3)))
			hasInfs(g, None, Alice, 2, Vector("b1", "p1"))
		.pipe(takeTurn("Alice plays b1 (slot 3)"))

		// This is not an OCM on Bob.
		hasStatus(game, Bob, 5, CardStatus.PermissionToDiscard)
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(2)))
		assertEquals(game.common.thinksTrash(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))

	test("gives a stale 1's chop move"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "r1", "p3"),
			Vector("r4", "y4", "g4", "b4", "p4")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Cathy discards p4", "b4"))
		.tap: g =>
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Rank(Bob.ordinal, 1))
		.pipe(takeTurn("Alice clues 1 to Bob"))

		hasStatus(game, Bob, 5, CardStatus.ChopMoved)
		assert(game.meta(game.state.hands(Bob.ordinal)(3)).trash)

	test("understands stale 1's in pink"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3", "i3"),
			Vector("r4", "y4", "g4", "b4", "i4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4,
			variant = TestVariant.Pink5
		)
		.pipe(takeTurn("Bob discards i3", "r5"))
		.pipe(takeTurn("Cathy clues 1 to Alice (slots 2,3,4)"))
		.tap: g =>
			// This focuses slot 3, and slot 4 is some pink.
			assertEquals(g.common.thinksPlayables(g, Alice.ordinal), Vector(g.state.hands(Alice.ordinal)(2)))
			assertEquals(g.common.thinksTrash(g, Alice.ordinal), Vector.empty)
		.pipe(takeTurn("Alice plays b1 (slot 3)"))

		// This is not an OCM on Bob.
		hasStatus(game, Bob, 5, CardStatus.PermissionToDiscard)
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(2)))
		assertEquals(game.common.thinksTrash(game, Alice.ordinal), Vector.empty)

	test("understands blockers in stale 1's"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "r1", "p3"),
			Vector("r4", "y4", "g4", "g1", "p4")
		),
			playStacks = Some(Vector(1, 1, 1, 0, 0)),
			clueTokens = 4
		)
		.pipe(takeTurn("Alice discards y1 (slot 5)"))
		.pipe(takeTurn("Bob clues 1 to Cathy"))
		.tap: g =>
			// This is a TCM, because Cathy's 1 was not blocked.
			hasStatus(g, Cathy, 5, CardStatus.ChopMoved)
		.pipe(takeTurn("Cathy clues 1 to Alice (slot 4)"))

		// Alice's y1 was blocking, so this is a play clue.
		hasStatus(game, Alice, 5, CardStatus.None)
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(3)))

	test("clears staleness when a player later discards a blocking 1"):
		val game = setup(HGroup.atLevel(12), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "y3", "g3", "b3"),
			Vector("r4", "y4", "g4", "b4"),
			Vector("r4", "y4", "g4", "p4")
		),
			starting = Cathy,
			playStacks = Some(Vector(0, 0, 1, 0, 1)),
			clueTokens = 4
		)
		.pipe(takeTurn("Cathy discards b4", "p3"))				// ends early game; Alice is NOT previous player, so Alice is stale
		.tap: g =>
			assert(g.meta(g.state.hands(Alice.ordinal)(2)).staleIds.nonEmpty)
		.pipe(takeTurn("Donald clues 4 to Cathy"))
		.pipe(takeTurn("Alice discards r1 (slot 4)"))			// r1 could have blocked a 1 clue to Alice during early game
		.tap: g =>
			assert(g.meta(g.state.hands(Alice.ordinal)(3)).staleIds.isEmpty)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 3,4)"))

		// Discarding r1 cleared staleness on Alice's remaining starting-hand cards.
		assertEquals(game.common.thinksPlayables(game, Alice.ordinal), Vector(game.state.hands(Alice.ordinal)(2), game.state.hands(Alice.ordinal)(3)))
		assertEquals(game.common.thinksTrash(game, Alice.ordinal), Vector.empty)

class PromptContext extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("doesn't confirm a prompt when the played card could be known playable via our hand"):
		// Adapted from https://hanab.live/shared-replay/2094258#44
		// Bob holds y3 clued yellow (inferred [y3, y5], since y4 is visible/out of infs).
		// Cathy clues 4 to Alice's chop (saving critical r4, which Alice also reads as a y4 prompt on Bob's y3).
		// When Bob plays y3, Alice could be holding the single missing y5, so Alice must not narrow slot 4 to y4.
		def buildGame(level: Int, bobOldInfs: Vector[String]) =
			setup(HGroup.atLevel(level), Vector(
				Vector("xx", "xx", "xx", "xx"),
				Vector("p4", "g4", "y3", "g3"),
				Vector("r1", "b5", "r2", "r5"),
				Vector("p1", "y4", "g1", "r3")
			),
				starting = Cathy,
				playStacks = Some(Vector(0, 2, 5, 2, 5)),
				discarded = Vector("r4"),
				clueTokens = 3,
				init =
					preClue[HGroup](Bob, 3, Seq("yellow")) andThen
					((g: HGroup) => g.withThought(g.state.hands(Bob.ordinal)(2)): t =>
						val infs = IdentitySet.from(bobOldInfs.map(g.state.expandShort))
						t.copy(inferred = infs, infoLock = infs.toOpt)
					)
			)
			.pipe(takeTurn("Cathy clues 4 to Alice (slot 4)"))
			.pipe(takeTurn("Donald discards g1", "b3"))
			.pipe(takeTurn("Alice discards b2 (slot 1)"))
			.pipe(takeTurn("Bob plays y3", "p3"))

		val lv12 = buildGame(12, Vector("y3", "y5"))
		hasInfs(lv12, Some(Alice), Alice, 4, Vector("r4", "y4"))

		// Below level 12, the prompt is still confirmed as usual.
		val lv11 = buildGame(11, Vector("y3", "y5"))
		hasInfs(lv11, Some(Alice), Alice, 4, Vector("y4"))

		// When more than 1 blocking card copy is missing (e.g. both y4 and y5 could block), confirm the prompt.
		val multiBlock = buildGame(12, Vector("y3", "y4", "y5"))
		hasInfs(multiBlock, Some(Alice), Alice, 4, Vector("y4"))

	test("doesn't confirm a prompt when the blocking identity could be eliminated by good touch"):
		def buildGame(
			bobOldInfs: Vector[String],
			donaldHand: Vector[String],
			cathyClue: String
		) =
			setup(HGroup.atLevel(12), Vector(
				Vector("xx", "xx", "xx", "xx"),
				Vector("p4", "g4", "y3", "g3"),
				Vector("r1", "b5", "r2", "r5"),
				donaldHand
			),
				starting = Cathy,
				playStacks = Some(Vector(0, 2, 5, 2, 5)),
				discarded = Vector("r4"),
				clueTokens = 3,
				init =
					preClue[HGroup](Bob, 3, Seq("yellow")) andThen
					((g: HGroup) => g.withThought(g.state.hands(Bob.ordinal)(2)): t =>
						val infs = IdentitySet.from(bobOldInfs.map(g.state.expandShort))
						t.copy(inferred = infs, infoLock = infs.toOpt)
					)
			)
			.pipe(takeTurn(cathyClue))
			.pipe(takeTurn("Donald discards g1", "b3"))
			.pipe(takeTurn("Alice discards b2 (slot 1)"))
			.pipe(takeTurn("Bob plays y3", "p3"))

		// If Donald has a clued y4 (blocking Bob's y2 with infs [y2, y4, y5]), Bob eliminates y4 by
		// good touch even with 2 copies of y4 left, leaving only y5 (1 copy) unaccounted for.
		// Contrast with Donald's y4 being unclued, where both y4 (2nd copy) and y5 are missing.
		def buildOtherHandGame(clueDonaldY4: Boolean) =
			setup(HGroup.atLevel(12), Vector(
				Vector("xx", "xx", "xx", "xx"),
				Vector("p4", "g4", "y2", "g3"),
				Vector("r1", "b5", "r2", "r5"),
				Vector("p1", "y4", "g1", "r4")
			),
				starting = Cathy,
				playStacks = Some(Vector(0, 1, 5, 0, 5)),
				discarded = Vector("r3"),
				clueTokens = 3,
				init =
					preClue[HGroup](Bob, 3, Seq("yellow")) andThen
					((g: HGroup) => g.withThought(g.state.hands(Bob.ordinal)(2)): t =>
						val infs = IdentitySet.from(Vector("y2", "y4", "y5").map(g.state.expandShort))
						t.copy(inferred = infs, infoLock = infs.toOpt)
					) andThen
					(if clueDonaldY4 then preClue[HGroup](Donald, 2, Seq("4")) else identity[HGroup])
			)
			.pipe(takeTurn("Cathy clues 3 to Alice (slot 4)"))
			.pipe(takeTurn("Donald discards g1", "b3"))
			.pipe(takeTurn("Alice discards b2 (slot 1)"))
			.pipe(takeTurn("Bob plays y2", "p3"))

		hasInfs(buildOtherHandGame(clueDonaldY4 = true), Some(Alice), Alice, 4, Vector("r3", "y3"))
		hasInfs(buildOtherHandGame(clueDonaldY4 = false), Some(Alice), Alice, 4, Vector("y3"))

		// If Cathy's 4 save also touches an ancillary 4 in Alice's hand (slot 3), Bob could see y4 there
		// and eliminate y4 by good touch even though 2 copies of y4 remain unaccounted for.
		val cluedInOurHand = buildGame(
			bobOldInfs = Vector("y3", "y4"),
			donaldHand = Vector("p1", "b1", "g1", "r3"),
			cathyClue = "Cathy clues 4 to Alice (slots 3,4)"
		)
		hasInfs(cluedInOurHand, Some(Alice), Alice, 4, Vector("r4", "y4"))

		// Without an ancillary touched 4 (only the prompt focus in slot 4 is touched) and 2 copies of y4 left,
		// good touch does not explain Bob's play independently, so Alice confirms the prompt.
		val onlyFocusClued = buildGame(
			bobOldInfs = Vector("y3", "y4"),
			donaldHand = Vector("p1", "b1", "g1", "r3"),
			cathyClue = "Cathy clues 4 to Alice (slot 4)"
		)
		hasInfs(onlyFocusClued, Some(Alice), Alice, 4, Vector("y4"))
