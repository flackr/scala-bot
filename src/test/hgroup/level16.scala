package tests.hgroup.level16

import cats.effect.unsafe.implicits.global

import scala_bot.basics._
import scala_bot.test.{fullyKnown, hasInfs, hasStatus, Player, preClue, setup, takeTurn, TestVariant}, Player._
import scala_bot.hgroup.HGroup

import scala_bot.utils.{pipe, tap}
import scala_bot.logger.{Logger, LogLevel}

class FiveColorEjection extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("gives and resolves a 5 color ejection (guide example)"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "b1", "y4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		))
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Bob, 1, CardStatus.None)
			hasStatus(g, Bob, 2, CardStatus.Bluffed)
			hasInfs(g, None, Cathy, 1, Vector("r1", "r5"))
		.pipe(takeTurn("Bob plays b1", "p2"))

		hasInfs(game, None, Cathy, 1, Vector("r5"))

	test("blind-plays 2FP into a 5 color ejection"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r5", "g4", "y3", "p4", "b3"),
			Vector("g3", "y4", "p3", "b4", "g4")
		),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues red to Bob"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Alice, 1, CardStatus.None)
			hasStatus(g, Alice, 2, CardStatus.Bluffed)
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Play(g.state.hands(Alice.ordinal)(1)))
		.pipe(takeTurn("Alice plays b1 (slot 2)"))

		hasInfs(game, None, Bob, 1, Vector("r5"))

	test("receives a 5 color ejection and disambiguates 2FP play, 1FP play, and discard"):
		val afterClue = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "y4", "p3", "b4", "g4"),
			Vector("y1", "b1", "p4", "b3", "y3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 1)"))
		.tap: g =>
			hasInfs(g, None, Alice, 1, Vector("r1", "r2", "r3", "r5"))

		// Case 1: Cathy blind-plays 2FP -> 5 Color Ejection (r5)
		val after2fp = afterClue.pipe(takeTurn("Cathy plays b1", "g2"))
		hasInfs(after2fp, None, Alice, 1, Vector("r5"))

		// Case 2: Cathy blind-plays 1FP -> normal 1FP Bluff (r2) or Self Double Bluff (r3)
		val after1fp = afterClue.pipe(takeTurn("Cathy plays y1", "g2"))
		hasInfs(after1fp, None, Alice, 1, Vector("r2", "r3"))

		// Case 3: Cathy discards -> direct play (r1)
		val afterDc = afterClue.pipe(takeTurn("Cathy discards y3", "g2"))
		hasInfs(afterDc, None, Alice, 1, Vector("r1"))

	test("takes precedence over a 2-blind-play normal finesse on Bob"):
		// Even when Bob holds r3 in slot 1, cluing red to Cathy's r5 (with r2 on stack) must be 5CE on Bob's 2FP.
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "b1", "r4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Bob, 1, CardStatus.None)
			hasStatus(g, Bob, 2, CardStatus.Bluffed)
		.pipe(takeTurn("Bob plays b1", "p2"))

		hasInfs(game, None, Cathy, 1, Vector("r5"))

	test("marks mistake when Bob holds r3, r4 in slots 1, 2 (2FP is unplayable)"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "r4", "y4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("takes precedence over level 15 color double bluff on unclued 5"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b1", "g3", "p3", "r3"),
			Vector("y1", "b3", "g4", "p4"),
			Vector("b4", "r4", "y4", "g5")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Donald"))
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy plays y1", "b2"))

		// At Level 16, r5 would have used 5CE on Bob's 2FP rather than Double Bluff across Bob + Cathy.
		hasInfs(game, None, Donald, 2, Vector("r4"))

	test("does not trigger when Bob only needs 1 blind-play"):
		// Subcase A: r3 is already on stack, so Bob only needs r4 (1 blind-play).
		val oneAway = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "b1", "y4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(3, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(oneAway.lastMove, Some(ClueInterp.Play))
		hasStatus(oneAway, Bob, 1, CardStatus.Finessed)
		hasStatus(oneAway, Bob, 2, CardStatus.None)

		// Subcase B: 4-player split finesse where Bob holds r3 (1 blind-play) and Cathy holds r4 (1 blind-play).
		val splitFinesse = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "b1", "y4", "p3"),
			Vector("r4", "g4", "y3", "p4"),
			Vector("r5", "b3", "g3", "b4")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Donald"))

		assertEquals(splitFinesse.lastMove, Some(ClueInterp.Play))
		hasStatus(splitFinesse, Bob, 1, CardStatus.Finessed)
		hasStatus(splitFinesse, Bob, 2, CardStatus.None)
		hasStatus(splitFinesse, Cathy, 1, CardStatus.Finessed)

	test("prompts in Bob's hand do not count toward the 2 blind-plays"):
		// 1 prompt (r3) + 1 blind-play (r4) on Bob -> NOT 5CE.
		val promptPlusOne = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r4", "b1", "r3", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			init = preClue(Bob, 3, Seq("red"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(promptPlusOne.lastMove, Some(ClueInterp.Play))
		hasStatus(promptPlusOne, Bob, 1, CardStatus.Finessed)
		hasStatus(promptPlusOne, Bob, 2, CardStatus.None)

		// 1 prompt (r2) + 2 blind-plays (r3, r4) needed from Bob -> DOES trigger 5CE on 2FP!
		val promptPlusTwo = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "b1", "r2", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			init = preClue(Bob, 3, Seq("red"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(promptPlusTwo.lastMove, Some(ClueInterp.Play))
		hasStatus(promptPlusTwo, Bob, 1, CardStatus.None)
		hasStatus(promptPlusTwo, Bob, 2, CardStatus.Bluffed)

	test("re-clued 5 signals full finesse instead of 5CE, while chop-moved unclued 5 still triggers 5CE"):
		val reclued = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r3", "r4", "y4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(2, 0, 0, 0, 0)),
			init = preClue(Cathy, 1, Seq("5"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(reclued.lastMove, Some(ClueInterp.Play))
		hasStatus(reclued, Bob, 1, CardStatus.Finessed)
		hasStatus(reclued, Bob, 2, CardStatus.Finessed)

		val chopMoved5 = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "b1", "y4", "p3", "b4"),
			Vector("g4", "y3", "p4", "b3", "r5")
		),
			init = g => g.withMeta(g.state.hands(Cathy.ordinal)(4))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(chopMoved5.lastMove, Some(ClueInterp.Play))
		hasStatus(chopMoved5, Bob, 2, CardStatus.Bluffed)

	test("skips clued cards (but not chop-moved cards) in Bob's hand when locating 2FP"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y3", "p3", "b1", "g3", "b4"),
			Vector("r5", "g4", "y4", "p4", "b3")
		),
			init = g =>
				val g1 = preClue(Bob, 1, Seq("yellow"))(g)
				g1.withMeta(g1.state.hands(Bob.ordinal)(1))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(game.lastMove, Some(ClueInterp.Play))
		hasStatus(game, Bob, 2, CardStatus.ChopMoved)
		hasStatus(game, Bob, 3, CardStatus.Bluffed)

		val ejectCm = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y3", "p3", "b1", "g3", "b4"),
			Vector("r5", "g4", "y4", "p4", "b3")
		),
			init = g =>
				val g1 = preClue(Bob, 1, Seq("yellow"))(g)
				g1.withMeta(g1.state.hands(Bob.ordinal)(2))(_.copy(status = CardStatus.ChopMoved))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(ejectCm.lastMove, Some(ClueInterp.Play))
		hasStatus(ejectCm, Bob, 3, CardStatus.Bluffed)

	test("doesn't assume 5CE for duplicate playable"):
		// Receiving: Donald's 2FP (r1) duplicates Alice's finessed r1, so it cannot be a 5CE.
		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p4", "g5", "y3", "r4"),
			Vector("r3", "r2", "r2", "y5"),
			Vector("y4", "r1", "r4", "g2")
		),
			starting = Bob,
			playStacks = Some(Vector(0, 0, 4, 0, 2))
		)
		.pipe(takeTurn("Bob clues 3 to Cathy")) // r1 (Alice) > r2 (Cathy) > r3 (Cathy)
		.pipe(takeTurn("Cathy clues blue to Alice (slot 3)"))

		hasStatus(recv, Donald, 2, CardStatus.None)
		hasInfs(recv, None, Alice, 3, Vector("b1"))

		// Giving: Bob's 2FP (b1) duplicates Donald's clued b1, so cluing Cathy's r5 is a mistake.
		val give = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "b1", "y4", "p3"),
			Vector("r5", "g4", "y3", "p4"),
			Vector("b1", "y2", "g2", "p2")
		),
			init = preClue(Donald, 1, Seq("blue", "1"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(give.lastMove, Some(ClueInterp.Mistake))

	test("recognizes ignored 5CE"):
		// Case 1: Direct play exists; Cathy clues instead of playing 2FP.
		val direct = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "y4", "p3", "b4", "g4"),
			Vector("g2", "b1", "p4", "b3", "y3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 1)"))
		.tap: g =>
			hasStatus(g, Cathy, 2, CardStatus.Bluffed)
			hasInfs(g, None, Alice, 1, Vector("r1", "r5"))
		.pipe(takeTurn("Cathy clues 4 to Bob"))

		hasStatus(direct, Cathy, 2, CardStatus.None)
		hasInfs(direct, None, Alice, 1, Vector("r1"))

		// Case 2: 4-player with finesse on Donald (r1 -> r2) and possible 5CE on Cathy (2FP b1); ignoring 5CE keeps r2 + Donald's finesse.
		val finesseFallback = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "y4", "p3", "b4"),
			Vector("g2", "b1", "p4", "b3"),
			Vector("r1", "y2", "g4", "p2")
		),
			clueTokens = 7,
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 1)"))
		.tap: g =>
			hasStatus(g, Cathy, 2, CardStatus.Bluffed)
			hasStatus(g, Donald, 1, CardStatus.Finessed)
			hasInfs(g, None, Alice, 1, Vector("r1", "r2", "r5"))
		.pipe(takeTurn("Cathy discards b3", "p3"))

		hasStatus(finesseFallback, Cathy, 3, CardStatus.None)
		hasStatus(finesseFallback, Donald, 1, CardStatus.Finessed)
		hasInfs(finesseFallback, None, Alice, 1, Vector("r1", "r2"))

		val afterDonaldIgnores = finesseFallback.pipe(takeTurn("Donald discards p2", "y3"))
		hasStatus(afterDonaldIgnores, Donald, 2, CardStatus.None)
		hasInfs(afterDonaldIgnores, None, Alice, 1, Vector("r1"))


class UnknownTrashDischarge extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("disallows 1FP trash bluff when empathy has unplayable useful cards (guide illegal-trash-bluff)"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "g3", "p4", "y4", "b4"),
			Vector("g4", "r1", "y3", "p3", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("gives and resolves 1-for-1 UTD without chop-moving right of focus (guide unknown-trash-discharge)"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("g4", "r1", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Bob, 1, CardStatus.None)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			assert(g.meta(g.state.hands(Cathy.ordinal)(1)).trash)
			hasStatus(g, Cathy, 3, CardStatus.None)
			hasStatus(g, Cathy, 4, CardStatus.None)
			hasStatus(g, Cathy, 5, CardStatus.None)
		.pipe(takeTurn("Bob plays b1", "p2"))

		hasInfs(game, None, Cathy, 2, Vector("r1"))
		assert(game.meta(game.state.hands(Cathy.ordinal)(1)).trash)

	test("blind-plays 3FP into an unknown trash discharge"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "r1", "y3", "p4", "b3"),
			Vector("g3", "p3", "y4", "b4", "g4")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			starting = Cathy
		)
		.pipe(takeTurn("Cathy clues red to Bob"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Alice, 3, CardStatus.Bluffed)
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Play(g.state.hands(Alice.ordinal)(2)))
		.pipe(takeTurn("Alice plays b1 (slot 3)"))

		hasInfs(game, None, Bob, 2, Vector("r1"))
		assert(game.meta(game.state.hands(Bob.ordinal)(1)).trash)

	test("receives 1-for-1 UTD, marks focus trash without chop-moving, and discards focus"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slot 2)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))

		hasInfs(game, None, Alice, 2, Vector("r1"))
		assert(game.meta(game.state.hands(Alice.ordinal)(1)).trash)
		hasStatus(game, Alice, 3, CardStatus.None)
		hasStatus(game, Alice, 4, CardStatus.None)
		hasStatus(game, Alice, 5, CardStatus.None)
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Discard(game.state.hands(Alice.ordinal)(1)))

	test("uses 1FP trash bluff instead of 3FP UTD when all useful possibilities are playable"):
		// r3 on stack with r5 known in Bob's hand: only useful red card is r4 (2 copies left), which is immediately playable -> Level 14 1FP Trash Bluff applies.
		val r3Stack = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "g3", "p4", "y4", "r5"),
			Vector("g4", "r2", "y3", "p3", "b3")
		),
			playStacks = Some(Vector(3, 0, 0, 0, 0)),
			init = fullyKnown[HGroup](Bob, 5, "r5")
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(r3Stack.lastMove, Some(ClueInterp.Play))
		hasStatus(r3Stack, Bob, 1, CardStatus.Bluffed)
		hasStatus(r3Stack, Bob, 3, CardStatus.None)
		hasStatus(r3Stack, Cathy, 3, CardStatus.ChopMoved)
		hasStatus(r3Stack, Cathy, 4, CardStatus.ChopMoved)
		hasStatus(r3Stack, Cathy, 5, CardStatus.ChopMoved)

		// Single-card rank 1 clue: all useful 1s are playable -> 1FP Trash Bluff, so unplayable 1FP is a Mistake even if 3FP is playable!
		val bad1TrashBluff = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("g4", "r1", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues 1 to Cathy"))

		assertEquals(bad1TrashBluff.lastMove, Some(ClueInterp.Mistake))

	test("uses 1FP trash bluff when the only unplayable useful card is visible in a 4th player's hand"):
		// p3 on stack, Donald holds p5 (clued 5, not known purple): Alice (giver), Bob, and Cathy all see p5 in Donald's hand,
		// so only p4 (playable) remains useful -> Level 14 1FP Trash Bluff on Bob, not Level 16 3FP UTD.
		val asGiver = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "y5", "p4", "p4"),
			Vector("g3", "r3", "r4", "p2"),
			Vector("r2", "y3", "g4", "p5")
		),
			playStacks = Some(Vector(1, 0, 0, 1, 3)),
			discarded = Vector("p1", "p1"),
			init = preClue[HGroup](Donald, 4, Seq("5"))
		)
		.pipe(takeTurn("Alice clues purple to Cathy"))

		assertEquals(asGiver.lastMove, Some(ClueInterp.Play))
		hasStatus(asGiver, Bob, 1, CardStatus.Bluffed)
		hasStatus(asGiver, Bob, 3, CardStatus.None)
		assert(asGiver.meta(asGiver.state.hands(Cathy.ordinal)(3)).trash)

		// As Bob (reacting player): sees p5 in Cathy's hand (4th player), so blind-plays slot 1 (1FP Trash Bluff), not slot 3.
		val asBob = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "r3", "r4", "p2"),
			Vector("r2", "y3", "g4", "p5"),
			Vector("r5", "b3", "y4", "g4")
		),
			starting = Donald,
			playStacks = Some(Vector(1, 0, 0, 1, 3)),
			discarded = Vector("p1", "p1"),
			init = preClue[HGroup](Cathy, 4, Seq("5"))
		)
		.pipe(takeTurn("Donald clues purple to Bob"))

		assertEquals(asBob.lastMove, Some(ClueInterp.Play))
		hasStatus(asBob, Alice, 1, CardStatus.Bluffed)
		hasStatus(asBob, Alice, 3, CardStatus.None)
		assertEquals(asBob.takeAction.unsafeRunSync(), PerformAction.Play(asBob.state.hands(Alice.ordinal)(0)))

		// As 4th player holding p5 (clued 5): entertains both 1FP Trash Bluff and 3FP UTD, resolving cleanly on either play.
		val asObserverBase = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r5", "b3", "y4", "g4"),
			Vector("g1", "y5", "p4", "p4"),
			Vector("g3", "r3", "p2", "r4")
		),
			starting = Bob,
			playStacks = Some(Vector(1, 0, 0, 1, 3)),
			discarded = Vector("p1", "p1"),
			init = preClue[HGroup](Alice, 4, Seq("5"))
		)
		.pipe(takeTurn("Bob clues purple to Donald"))

		// Branch 1: Cathy plays 1FP (g1) -> Trash Bluff confirmed, Donald's p2 stays trash and slot 4 stays chop moved.
		val after1fp = asObserverBase.pipe(takeTurn("Cathy plays g1", "b4"))
		assert(after1fp.meta(after1fp.state.hands(Donald.ordinal)(2)).trash)
		hasStatus(after1fp, Donald, 4, CardStatus.ChopMoved)

		// Branch 2: Cathy plays 3FP (p4) -> UTD confirmed, Donald's p2 is trash and slot 4 is NOT chop moved.
		val after3fp = asObserverBase.pipe(takeTurn("Cathy plays p4 (slot 3)", "b4"))
		assert(after3fp.meta(after3fp.state.hands(Donald.ordinal)(2)).trash)
		hasStatus(after3fp, Donald, 4, CardStatus.None)

	test("still uses 3FP UTD when the unplayable useful card is unknown in Bob's own hand"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("b1", "g3", "g1", "y4", "r5"),
			Vector("g4", "r2", "y3", "p3", "b3")
		),
			playStacks = Some(Vector(3, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		// Bob cannot see his own unclued r5, so Bob will read this as a 3FP UTD (not a 1FP Trash Bluff).
		assertEquals(game.lastMove, Some(ClueInterp.Play))
		hasStatus(game, Bob, 1, CardStatus.None)
		hasStatus(game, Bob, 3, CardStatus.Bluffed)

	test("handles 2-for-1 color UTD touching trash focus + useful non-focus (guide unknown-trash-discharge-two-for-one)"):
		// Observing as giver: symmetrically could be 2-for-1 UTD (r1) or 2-card UDD (r2/r3/r4), so focus is CalledToDiscard
		val obs = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r1", "r5", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			assertEquals(g.waiting.length, 1)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			hasStatus(g, Cathy, 1, CardStatus.CalledToDiscard)
			assert(g.common.orderTrash(g, g.state.hands(Cathy.ordinal)(0)))
			assert(!g.common.orderTrash(g, g.state.hands(Cathy.ordinal)(1)))
			hasInfs(g, None, Cathy, 2, Vector("r2", "r3", "r4", "r5"))
			hasStatus(g, Cathy, 3, CardStatus.None)
			hasStatus(g, Cathy, 4, CardStatus.None)
			hasStatus(g, Cathy, 5, CardStatus.None)
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards r1", "g2"))

		// Slot 2 (formerly slot 2, after drawing into slot 1) remains a good red card with no Sarcastic link to r1
		assert(!obs.common.orderTrash(obs, obs.state.hands(Cathy.ordinal)(1)))
		hasInfs(obs, None, Cathy, 2, Vector("r2", "r3", "r4", "r5"))

		// Receiving as Alice
		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))
		.tap: g =>
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Discard(g.state.hands(Alice.ordinal)(0)))
		.pipe(takeTurn("Alice discards r1 (slot 1)"))

		assert(!recv.common.orderTrash(recv, recv.state.hands(Alice.ordinal)(1)))
		hasInfs(recv, None, Alice, 2, Vector("r2", "r3", "r4", "r5"))
		hasStatus(recv, Alice, 3, CardStatus.None)
		hasStatus(recv, Alice, 4, CardStatus.None)
		hasStatus(recv, Alice, 5, CardStatus.None)

	test("handles 2-for-1 rank 1 UTD overriding level 14 trash bluff (guide unknown-trash-discharge-two-for-one-2)"):
		// Observing as giver: g1 on stack, Cathy has [r1, g1, ...] in starting hand (slot 2 g1 is rightmost starting-hand 1 = focus!)
		val obs = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("y1", "p3", "b1", "y4", "b4"),
			Vector("r1", "g1", "y3", "p4", "b3")
		),
			playStacks = Some(Vector(0, 0, 1, 0, 0)),
			clueTokens = 7
		)
		.pipe(takeTurn("Alice clues 1 to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			hasStatus(g, Bob, 1, CardStatus.None)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			hasStatus(g, Cathy, 2, CardStatus.CalledToDiscard)
			assert(!g.common.orderTrash(g, g.state.hands(Cathy.ordinal)(0)))
			hasInfs(g, None, Cathy, 1, Vector("r1", "y1", "b1", "p1"))
			hasStatus(g, Cathy, 3, CardStatus.None)
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards g1 (slot 2)", "p2"))

		// Cathy's remaining 1 (now in slot 2 after drawing into slot 1) is known playable [r1, y1, p1]!
		hasInfs(obs, None, Cathy, 2, Vector("r1", "y1", "p1"))

		// Receiving as Alice with a fresh 1 in slot 1 (drawn after turn 1) and starting-hand 1 in slot 3!
		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("y1", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(0, 0, 1, 0, 0)),
			clueTokens = 7
		)
		.pipe(takeTurn("Alice discards y2 (slot 5)"))
		.pipe(takeTurn("Bob clues 1 to Alice (slots 1,3)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))
		.pipe(takeTurn("Alice discards g1 (slot 1)"))

		assert(!recv.common.orderTrash(recv, recv.state.hands(Alice.ordinal)(2)))
		hasInfs(recv, None, Alice, 3, Vector("r1", "y1", "p1"))
		hasStatus(recv, Alice, 4, CardStatus.None)
		hasStatus(recv, Alice, 5, CardStatus.None)

	// From https://hanab.live/shared-replay/2083304#13
	test("doesn't assume UTD for duplicate playable"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p4", "g5", "y3", "r4"),
			Vector("r3", "r2", "r2", "y5"),
			Vector("y4", "r4", "r1", "g2")
		),
			starting = Bob,
			playStacks = Some(Vector(0, 0, 4, 0, 2))
		)
		.pipe(takeTurn("Bob clues 3 to Cathy")) // r1 (Alice) > r2 (Bob) > r3 (Bob)
		.tap:g =>
			hasInfs(g, None, Alice, 1, Vector("r1"))
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 3)"))

		// Donald's r1 would duplicate the r1 we've been finessed for,
		// this should not be considered a possible UTD.
		hasStatus(game, Donald, 3, CardStatus.None)
		hasInfs(game, None, Alice, 3, Vector("p3"))

	// Adapted from previous with other playable:
	test("recognizes ignored UTD"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p4", "g5", "y3", "r4"),
			Vector("r3", "r2", "r2", "y5"),
			Vector("y4", "r4", "y1", "g2")
		),
			starting = Bob,
			playStacks = Some(Vector(0, 0, 4, 0, 2))
		)
		.pipe(takeTurn("Bob clues 3 to Cathy")) // r1 (Alice) > r2 (Bob) > r3 (Bob)
		.tap:g =>
			hasInfs(g, None, Alice, 1, Vector("r1"))
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 3)"))
		.tap:g =>
			// This could be a UTD on Donald
			hasStatus(g, Donald, 3, CardStatus.Bluffed)
		.pipe(takeTurn("Donald clues 4 to Bob"))

		// After Donald doesn't play, we should assume it was a direct play.
		hasStatus(game, Donald, 3, CardStatus.None)
		hasInfs(game, None, Alice, 3, Vector("p3"))

	test("falls back to simplest self-finesse when UTD is ignored and no direct play exists"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p4", "g5", "y3", "b4"),
			Vector("r4", "r2", "p4", "y5"),
			Vector("y4", "r4", "y1", "g2")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 0, 4, 0, 0))
		)
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 3)"))
		.tap: g =>
			hasStatus(g, Donald, 3, CardStatus.Bluffed)
			hasStatus(g, Alice, 1, CardStatus.None)
		.pipe(takeTurn("Donald clues 4 to Bob"))

		// After Donald doesn't play, Alice falls back to the 1-card self-finesse r2 -> r3 (not 2-card y3/b3/p3).
		hasStatus(game, Donald, 3, CardStatus.None)
		assert(!game.meta(game.state.hands(Alice.ordinal)(2)).trash)
		hasStatus(game, Alice, 1, CardStatus.Finessed)
		hasInfs(game, None, Alice, 1, Vector("r2"))
		hasInfs(game, None, Alice, 3, Vector("r3"))

	test("recognizes a UTD on a chop moved slot"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "b3", "g4", "p3"),
			Vector("y3", "r1", "p3", "b4"),
			Vector("r5", "g1", "g4", "r4")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 1, 2, 1, 0)),
			discarded = Vector("y4", "b4"),
			init =
				preClue[HGroup](Alice, 4, Seq("green"))
		)
		.pipe(takeTurn("Cathy clues 3 to Alice (slot 4)"))
		.tap: g =>
			hasStatus(g, Alice, 3, CardStatus.ChopMoved)
		.pipe(takeTurn("Donald clues red to Cathy"))

		// Unknown trash discharge on slot 3.
		hasStatus(game, Alice, 3, CardStatus.Bluffed)

class UnknownDupeDischarge extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("gives and resolves 3-card color UDD with sarcastic link after discard (guide unknown-dupe-discharge)"):
		// Observing as giver
		val obs = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r2", "r2", "r4", "p3", "b3")
		))
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			assertEquals(g.waiting.length, 1)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			hasStatus(g, Cathy, 1, CardStatus.CalledToDiscard)
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards r2 (slot 1)", "g2"))
		.pipe(takeTurn("Alice clues 4 to Cathy"))

		// After Cathy discarded slot 1 and drew g2 into slot 1, former slots 2,3 are now slots 2,3!
		hasInfs(obs, None, Cathy, 3, Vector("r4"))
		hasInfs(obs, None, Cathy, 2, Vector("r2"))

		// Receiving as Alice at 8 clues: Alice cannot see her own hand (which could contain an alternative clue
		// visible to Cathy), so playable r1 remains a UDD candidate once Cathy blind-plays 3FP.
		val recv8 = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2,3)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))

		hasInfs(recv8, None, Alice, 1, Vector("r1", "r2", "r3", "r4"))
		hasStatus(recv8, Alice, 1, CardStatus.CalledToDiscard)

		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			clueTokens = 7,
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2,3)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))
		.tap: g =>
			hasStatus(g, Alice, 1, CardStatus.CalledToDiscard)
			hasInfs(g, None, Alice, 1, Vector("r1", "r2", "r3", "r4"))
			assertEquals(g.takeAction.unsafeRunSync(), PerformAction.Discard(g.state.hands(Alice.ordinal)(0)))
		.pipe(takeTurn("Alice discards r2 (slot 1)"))
		.pipe(takeTurn("Bob clues 4 to Alice (slot 3)"))

		hasInfs(recv, None, Alice, 3, Vector("r4"))
		hasInfs(recv, None, Alice, 2, Vector("r2"))

	test("handles rank-initiated UDD and UDD duplicating an already-clued card in target's hand"):
		val rankUdd = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r2", "r2", "g4", "p4", "b3")
		))
		.pipe(takeTurn("Alice clues 2 to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			assertEquals(g.waiting.length, 1)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			hasStatus(g, Cathy, 1, CardStatus.CalledToDiscard)
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards r2 (slot 1)", "g2"))

		hasInfs(rankUdd, None, Cathy, 2, Vector("r2"))

		val existingCluedUdd = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r2", "g4", "r2", "p4", "b3")
		),
			init = preClue(Cathy, 3, Seq("red"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.tap: g =>
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			assertEquals(g.waiting.length, 1)
			hasStatus(g, Bob, 3, CardStatus.Bluffed)
			hasStatus(g, Cathy, 1, CardStatus.CalledToDiscard)
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards r2 (slot 1)", "g2"))

		hasInfs(existingCluedUdd, None, Cathy, 3, Vector("r2"))

	test("marks mistake when duplicating a touched card in another player's hand"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4"),
			Vector("r2", "g4", "p4", "b3"),
			Vector("r2", "y3", "b4", "g5")
		),
			init = preClue(Donald, 1, Seq("red", "2"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(game.lastMove, Some(ClueInterp.Mistake))

	test("does not trigger UDD on playable duplicates at 8 clues or in endgame"):
		// At 8 clues, touching two playable r1s in Cathy's hand is NOT a 3FP UDD.
		val eightClues = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r1", "r1", "g4", "p4", "b3")
		),
			clueTokens = 8,
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		hasStatus(eightClues, Bob, 3, CardStatus.None)

		// In endgame (pace < numPlayers), touching two r4s in Cathy's hand is NOT a 3FP UDD.
		val endgame = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g5", "p5", "b4", "y5", "b5"),
			Vector("r4", "r4", "r5", "p4", "b4")
		),
			playStacks = Some(Vector(3, 4, 4, 3, 4)),
			discarded = Vector("r1", "r1", "y1", "y1", "g1", "g1", "b1", "b1", "p1", "p1", "r2", "y2", "g2"),
			clueTokens = 7,
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assert(endgame.inEndgamePace)
		hasStatus(endgame, Bob, 3, CardStatus.None)

	test("still triggers UDD at 8 clues when other clues available"):
		val eightClues = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g1", "g1", "g4", "y1"),
			Vector("r5", "g5", "y2", "y5"),
			Vector("b1", "r3", "p3", "b3")
		),
			starting = Donald,
			clueTokens = 8,
		)
		.pipe(takeTurn("Donald clues green to Bob"))
		.tap: g =>
			// With plenty of other clues available,
			// this is still treated as an UDD.
			assertEquals(g.lastMove, Some(ClueInterp.Play))
			assertEquals(g.waiting.length, 1)
			hasStatus(g, Alice, 3, CardStatus.Bluffed)
			hasStatus(g, Bob, 1, CardStatus.CalledToDiscard)
		.pipe(takeTurn("Alice plays r1 (slot 3)"))

		hasStatus(eightClues, Bob, 1, CardStatus.CalledToDiscard)

	test("target and observers entertain playable-dupe UDD at 8 clues when 3FP blind-plays"):
		// Receiving as target (Alice) at 8 clues: Bob clues 1 to Alice (slots 2,4).
		// Even though Alice sees no non-self alternative clue visible to Cathy (only Cathy's g1),
		// Cathy could see an alternative in Alice's hand, and Cathy's 3FP blind-play proves the UDD.
		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("r3", "r3", "p1", "b1"),
			Vector("b4", "p3", "g1", "r4"),
			Vector("g2", "p4", "y3", "y4")
		),
			starting = Bob,
			clueTokens = 8
		)
		.pipe(takeTurn("Bob clues 1 to Alice (slots 2,4)"))
		.tap: g =>
			// Before Cathy acts, Cathy is not assumed bluffed and Alice's focus is not yet CalledToDiscard.
			hasStatus(g, Cathy, 3, CardStatus.None)
			hasStatus(g, Alice, 4, CardStatus.None)

		// If Cathy blind-plays 3FP (g1), Alice confirms the UDD and marks slot 4 (focus) as CalledToDiscard.
		val confirmed = recv.pipe(takeTurn("Cathy plays g1", "y1"))
		hasStatus(confirmed, Alice, 4, CardStatus.CalledToDiscard)
		assertEquals(confirmed.xmeta(confirmed.state.hands(Alice.ordinal)(3)).discharged, Some(1))

		// If Cathy does not blind-play 3FP, Alice falls back to normal playable 1s.
		val declined = recv.pipe(takeTurn("Cathy clues 1 to Bob"))
		hasStatus(declined, Alice, 4, CardStatus.None)
		hasInfs(declined, None, Alice, 4, Vector("r1", "y1", "g1", "b1", "p1"))

		// Observing as Donald (not the reacting player) at 8 clues: Bob is not forced to blind-play,
		// but if Bob does blind-play 3FP, Donald stays in sync and confirms the UDD.
		val obs = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p2", "r1", "p2", "r1"),
			Vector("r3", "r3", "p1", "b1"),
			Vector("b4", "p3", "g1", "r4")
		),
			starting = Cathy,
			clueTokens = 8
		)
		.pipe(takeTurn("Cathy clues 1 to Bob"))
		.tap: g =>
			hasStatus(g, Donald, 3, CardStatus.None)
			hasStatus(g, Bob, 4, CardStatus.None)
		.pipe(takeTurn("Donald plays g1", "y1"))

		hasStatus(obs, Bob, 4, CardStatus.CalledToDiscard)

		// Reacting player (Alice = 3FP) still requires seeing an alternative clue at 8 clues.
		val reacting = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g2", "p4", "y3", "y4"),
			Vector("p2", "r1", "p2", "r1"),
			Vector("r3", "r3", "p1", "b1")
		),
			starting = Donald,
			clueTokens = 8
		)
		.pipe(takeTurn("Donald clues 1 to Cathy"))

		hasStatus(reacting, Alice, 3, CardStatus.None)
		hasStatus(reacting, Cathy, 4, CardStatus.None)

	test("discards focused chop card first ahead of left clued trash in UDD"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g4", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(0, 0, 1, 0, 0)),
			clueTokens = 1,
			starting = Bob,
			init = g =>
				val g1 = preClue(Alice, 2, Seq("red"))(g).copy(inEarlyGame = false)
				fullyKnown(Alice, 3, "g1")(g1)
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 2,5)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))

		hasStatus(game, Alice, 5, CardStatus.CalledToDiscard)
		// Alice must discard the discharged focus (slot 5) ahead of known clued trash g1 (slot 3)!
		assertEquals(game.takeAction.unsafeRunSync(), PerformAction.Discard(game.state.hands(Alice.ordinal)(4)))

	test("handles 2-card UDD TOCM when non-focused partner is discarded instead of focus"):
		// Observing Cathy discard slot 2 instead of slot 1 -> chop-moves Alice's chop (slot 5) and keeps Cathy's slot 1 as r2!
		val obs = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r2", "r2", "g4", "p4", "b3")
		),
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Alice clues red to Cathy"))
		.pipe(takeTurn("Bob plays b1", "p2"))
		.pipe(takeTurn("Cathy discards r2 (slot 2)", "g2"))

		hasStatus(obs, Alice, 5, CardStatus.ChopMoved)
		hasStatus(obs, Cathy, 2, CardStatus.None)
		hasInfs(obs, None, Cathy, 2, Vector("r2"))

		// Performing 2-card UDD TOCM as Alice to save Bob's r5 on chop!
		val perf = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "r5"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			clueTokens = 1,
			starting = Bob,
			init = _.copy(inEarlyGame = false)
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2)"))
		.pipe(takeTurn("Cathy plays b1", "p4"))

		// Alice has 0 clue tokens and Bob has critical r5 on chop -> Alice discards slot 2 (partner) instead of slot 1 (focus) to TOCM Bob!
		assertEquals(perf.takeAction.unsafeRunSync(), PerformAction.Discard(perf.state.hands(Alice.ordinal)(1)))
		val afterPerf = perf.pipe(takeTurn("Alice discards r2 (slot 2)"))
		hasStatus(afterPerf, Bob, 5, CardStatus.ChopMoved)
		hasStatus(afterPerf, Alice, 2, CardStatus.None)
		hasInfs(afterPerf, None, Alice, 2, Vector("r2"))

	test("falls back to direct play when 3FP does not blind-play on potential UTD/UDD"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			clueTokens = 7,
			starting = Bob
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2)"))
		.pipe(takeTurn("Cathy discards b3", "p4"))

		hasStatus(game, Alice, 1, CardStatus.None)
		assert(!game.meta(game.state.hands(Alice.ordinal)(0)).trash)
		hasInfs(game, None, Alice, 1, Vector("r2"))

	test("doesn't assume UDD for duplicate playable"):
		// Receiving: Donald's 3FP (r1) duplicates Alice's finessed r1, so it cannot be a UDD.
		val recv = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("p4", "g5", "y3", "r4"),
			Vector("r3", "r2", "r2", "y5"),
			Vector("y4", "r4", "r1", "g2")
		),
			starting = Bob,
			clueTokens = 7,
			playStacks = Some(Vector(0, 1, 4, 0, 0))
		)
		.pipe(takeTurn("Bob clues 3 to Cathy")) // r1 (Alice) > r2 (Cathy) > r3 (Cathy)
		.pipe(takeTurn("Cathy clues 2 to Alice (slots 2,3)"))

		hasStatus(recv, Donald, 3, CardStatus.None)
		hasInfs(recv, None, Alice, 2, Vector("y2"))

		// Giving: Bob's 3FP (b1) duplicates Donald's clued b1, so UDD on Cathy's r2, r2 is a mistake.
		val give = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4"),
			Vector("r2", "r2", "g4", "p4"),
			Vector("b1", "y3", "g2", "p2")
		),
			clueTokens = 7,
			init = preClue(Donald, 1, Seq("blue", "1"))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(give.lastMove, Some(ClueInterp.Mistake))

	test("recognizes ignored rank UDD, known-connection UDD, and self-finesse fallback"):
		// Case 1: Rank UDD with direct play r2; ignoring UDD keeps r2 instead of promoting ambiguous self-finesses.
		val rankDirect = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			playStacks = Some(Vector(1, 0, 0, 0, 0)),
			clueTokens = 7,
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 2 to Alice (slots 1,2)"))
		.tap: g =>
			hasStatus(g, Cathy, 3, CardStatus.Bluffed)
		.pipe(takeTurn("Cathy discards b3", "p4"))

		hasStatus(rankDirect, Cathy, 4, CardStatus.None)
		hasStatus(rankDirect, Alice, 1, CardStatus.None)
		hasStatus(rankDirect, Alice, 3, CardStatus.None)
		hasInfs(rankDirect, None, Alice, 1, Vector("r2"))

		// Case 2: Known-connection play (r2 off Donald's known r1); ignoring UDD preserves r2.
		val knownConn = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4"),
			Vector("g2", "p2", "b1", "y3"),
			Vector("r1", "y2", "g4", "p4")
		),
			clueTokens = 7,
			starting = Bob,
			init = fullyKnown[HGroup](Donald, 1, "r1")
		)
		.pipe(takeTurn("Bob clues red to Alice (slots 1,2)"))
		.tap: g =>
			hasStatus(g, Cathy, 3, CardStatus.Bluffed)
		.pipe(takeTurn("Cathy discards y3", "b3"))

		hasStatus(knownConn, Cathy, 4, CardStatus.None)
		hasStatus(knownConn, Alice, 1, CardStatus.None)
		hasInfs(knownConn, None, Alice, 1, Vector("r2"))

		// Case 3: No direct play; ignoring rank UDD falls back to self-finesse on slot 3.
		val selfFinesse = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "y4", "b4", "g4"),
			Vector("g2", "p2", "b1", "y3", "b3")
		),
			clueTokens = 7,
			starting = Bob
		)
		.pipe(takeTurn("Bob clues 2 to Alice (slots 1,2)"))
		.tap: g =>
			hasStatus(g, Cathy, 3, CardStatus.Bluffed)
			hasStatus(g, Alice, 3, CardStatus.None)
		.pipe(takeTurn("Cathy discards b3", "p4"))

		hasStatus(selfFinesse, Cathy, 4, CardStatus.None)
		hasStatus(selfFinesse, Alice, 1, CardStatus.None)
		hasStatus(selfFinesse, Alice, 3, CardStatus.Finessed)
		hasInfs(selfFinesse, None, Alice, 1, Vector("r2", "y2", "g2", "b2", "p2"))

	test("does not trigger 5CE, UTD, or UDD when cluing Bob directly or at level 15"):
		// Cluing Bob directly (bob == target) cannot eject or discharge Bob's own hand.
		val clueBob5 = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r5", "b1", "y4", "p3", "b4"),
			Vector("g3", "g4", "y3", "p4", "b3")
		))
		.pipe(takeTurn("Alice clues red to Bob"))

		assertEquals(clueBob5.lastMove, Some(ClueInterp.Mistake))

		val clueBobUdd = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("r2", "r2", "b1", "p3", "b4"),
			Vector("g3", "g4", "y3", "p4", "b3")
		))
		.pipe(takeTurn("Alice clues red to Bob"))

		assertEquals(clueBobUdd.lastMove, Some(ClueInterp.Mistake))

		// At Level 15, 5CE does not exist.
		val lvl15 = setup(HGroup.atLevel(15), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "b1", "y4", "p3", "b4"),
			Vector("r5", "g4", "y3", "p4", "b3")
		))
		.pipe(takeTurn("Alice clues red to Cathy"))

		assertEquals(lvl15.lastMove, Some(ClueInterp.Mistake))

	test("does not trigger UDD on playable duplicates under DDA"):
		val ddaGame = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g3", "p3", "b1", "y4", "b4"),
			Vector("r1", "r1", "g4", "p4", "b3")
		),
			discarded = Vector("y3"),
			clueTokens = 7,
			init = _.copy(inEarlyGame = false, dda = Some(Identity(1, 3)))
		)
		.pipe(takeTurn("Alice clues red to Cathy"))

		hasStatus(ddaGame, Bob, 3, CardStatus.None)

	test("bot can choose 5CE, UTD, and UDD clues via takeAction"):
		// Give 5CE: Cathy holds r5 and Bob's 2FP is playable b1 (2-for-1 beats 1-for-1 direct clue on b1!)
		val give5ce = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "b1", "y4", "p3", "b4"),
			Vector("r5", "p4", "g3", "y3", "b3")
		),
			clueTokens = 8,
			init = _.copy(inEarlyGame = false)
		)
		assertEquals(give5ce.takeAction.unsafeRunSync(), PerformAction.Colour(Cathy.ordinal, 0))

		// Give 2-for-1 UTD: direct clues to Bob's b2 either bad-touch trash b1 (blue) or focus unplayable chop y2 (2)
		val giveUtd = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "p4", "b2", "b1", "y2"),
			Vector("r1", "r5", "g3", "p3", "y4")
		),
			playStacks = Some(Vector(1, 0, 0, 1, 0)),
			clueTokens = 7,
			init = _.copy(inEarlyGame = false)
		)
		assertEquals(giveUtd.takeAction.unsafeRunSync(), PerformAction.Colour(Cathy.ordinal, 0))

		// Give UDD: Cathy holds two r3s and Bob's 3FP is playable b2 (while blue/2 to Bob bad-touches b1 or focuses chop y2)
		val giveUdd = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx", "xx"),
			Vector("g4", "p4", "b2", "b1", "y2"),
			Vector("r3", "r3", "g3", "y4", "b4")
		),
			playStacks = Some(Vector(0, 0, 0, 1, 0)),
			clueTokens = 7,
			init = _.copy(inEarlyGame = false)
		)
		val uddAction = giveUdd.takeAction.unsafeRunSync()
		assert(
			uddAction == PerformAction.Colour(Cathy.ordinal, 0) ||
			uddAction == PerformAction.Rank(Cathy.ordinal, 3),
			s"Expected UDD clue (red or 3 to Cathy), got $uddAction"
		)

class Ambiguity extends munit.FunSuite:
	override def beforeAll() = Logger.setLevel(LogLevel.Off)

	test("identifies inference based on the responding play"):
		val game = setup(HGroup.atLevel(16), Vector(
			Vector("xx", "xx", "xx", "xx"),
			Vector("b2", "p3", "y4", "g4"),
			Vector("g5", "y5", "p1", "r1"),
			Vector("p2", "y1", "g1", "g3")
		),
			starting = Cathy,
			playStacks = Some(Vector(1, 0, 0, 0, 1)),
			discarded = Vector("r4")
		)
		.pipe(takeTurn("Cathy clues red to Alice (slot 3)"))
		hasInfs(game, None, Alice, 3, Vector("r1", "r2", "r3", "r4", "r5"))

		// If Donald discards, this must be a direct play clue.
		val discard = takeTurn("Donald discards g3", "b4")(game)
		hasInfs(discard, None, Alice, 3, Vector("r2"))

		// If Donald plays his first slot, it must be a bluff (1-away r3 or critical r4).
		val bluff = takeTurn("Donald plays p2", "b4")(game)
		hasInfs(bluff, None, Alice, 3, Vector("r3", "r4"))

		// If Donald plays his second slot, it must be a 5 ejection.
		val ejection = takeTurn("Donald plays y1", "b4")(game)
		hasInfs(ejection, None, Alice, 3, Vector("r5"))

		// If Donald plays his third slot, it must be unknown trash.
		val utd = takeTurn("Donald plays g1", "b4")(game)
		hasInfs(utd, None, Alice, 3, Vector("r1"))
