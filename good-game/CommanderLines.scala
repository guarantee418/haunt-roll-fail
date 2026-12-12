package hrf.gg

// COMPANY OF HEROES COMMANDER LINES (2026-12-12, asked for: "a library of Discord pings for commanders"): each Commander's own lines for
// its player's turn pings, written around the card's abilities (haunt-roll-fail/tactics/commanders.scala). The ping's reason names the
// seat's Commander after the colon, "US:Airborne_Company" (TurnReasons.side in tactics/online.scala, letters, digits and '_' only), so the
// lines are found by the name's letters and digits, lowercased (key below): "Devils_Brigade" finds "Devil's Brigade".
//
// Two sets, the owner's pick:
//   roast     the Assault Specialist's jabs for Roast Me members (Heckler.ping): on their own turn, half the time, in place of the
//             faction's or the general lines; they mock the play, never the person
//   friendly  a second line under every other player's own-turn ping from The Major (the plain ping), never mocking
// Names shared by several factions (StuG Assault Doctrine for the Wehrmacht, OKW and Afrikakorps, Special Operations, Intel Disruption,
// Tank Buster, Assault Support) have one entry whose lines fit any of them. A Commander missing here (one added later) gets none: the
// ping goes out as before. Lines may hold {name}, the player's mention (roast only; the plain ping already starts with it).
object CommanderLines {
    def key(name : String) : String = name.filter(_.isLetterOrDigit).toLowerCase

    // the Commander in a reason's side, "US:Airborne_Company" -> "airbornecompany"
    def of(side : String) : Option[String] = side.split(":", 2).lift(1).map(key).filter(_.nonEmpty)

    private case class Lines(name : String, roast : List[String], friendly : List[String])

    def roastFor(side : String) : Option[List[String]] = of(side).flatMap(byKey.get).map(_.roast)

    private val lastFriendly = new java.util.concurrent.ConcurrentHashMap[String, String]

    // a friendly line for a plain own-turn ping, not the one this player got last time
    def friendlyFor(side : String, uid : String) : Option[String] = of(side).flatMap(byKey.get).map(_.friendly).filter(_.nonEmpty).map { options =>
        val l = options.filterNot(o => Option(lastFriendly.get(uid)).contains(o)) match { case Nil => options ; case l => l }
        val r = l(scala.util.Random.nextInt(l.size))
        lastFriendly.put(uid, r)
        r
    }

    private def c(name : String)(roast : String*)(friendly : String*) = Lines(name, roast.toList, friendly.toList)

    private val all : List[Lines] = List(
        // US FORCES
        c("Recon Support Company")(
            "{name}, Recon Support. You can see the whole map. Shame about what you do with it.",
            "Your turn, {name}. The Recon Sweep found the enemy. Now go and do something rude to them.",
            "{name}, the Priest is loaded and the LMGs are mounted. The excuses are not.")(
            "Recon Support Company: eyes open, Priest loaded.",
            "Recon Support Company: the sweep is out, the map is yours.",
            "Recon Support Company: spot them, then let the Priest speak."),
        c("Ranger Company")(
            "{name}, Rangers lead the way. Four CP a round, and you still walked them into the open.",
            "Your turn, {name}. West Point keeps sending Majors. It's not a reward, it's a replacement scheme.",
            "{name}, the Rangers took Defensive Stance. So did your whole strategy, apparently.")(
            "Ranger Company: Rangers lead the way.",
            "Ranger Company: the Major has arrived, fresh from West Point.",
            "Ranger Company: four CP a round and the cliffs ahead."),
        c("Armor Company")(
            "{name}, Armor Company. The Easy Eight is polished. The tactics, less so.",
            "Your turn, {name}. Smoke is for hiding tanks, not for hiding from decisions.",
            "{name}, the Assault Engineers are standing by the Shermans with spanners. They're expecting the worst.")(
            "Armor Company: the Easy Eight is warmed up and waiting.",
            "Armor Company: Shermans rolling, engineers close behind.",
            "Armor Company: armor forward, smoke at the ready."),
        c("Mechanized Company")(
            "{name}, Mechanized Company. The jeeps have .50 cals now. Try driving them toward the enemy.",
            "Your turn, {name}. Veteran Wolverines, veteran Greyhounds, rookie general.",
            "{name}, fast vehicles exist to get somewhere. Pick a somewhere.")(
            "Mechanized Company: wheels turning, .50 cals loaded.",
            "Mechanized Company: the Greyhounds are off the leash.",
            "Mechanized Company: Wolverines hunting today."),
        c("Airborne Company")(
            "Your turn, {name}. Currahee! Now land somewhere that isn't an MG's lap.",
            "{name}, the P-47s are circling. Point them at the enemy this time, not the Riflemen.",
            "{name}, the chutes are packed, the drop zone is 'visible', and the pilot is guessing. Jump.")(
            "Airborne Company: Currahee! The chutes are packed.",
            "Airborne Company: green light over the drop zone.",
            "Airborne Company: the P-47s are on station."),
        c("Mobile Support Company")(
            "{name}, Mobile Support. Every Infantry gets a free move. Every Infantry is still waiting for an order.",
            "Your turn, {name}. The 57mm crew are elite. They'd like a general to match.",
            "{name}, the Priest is rolling and the Breakthrough is paid for. Break through something.")(
            "Mobile Support Company: the whole line moves up.",
            "Mobile Support Company: 57mm crews dug in, Priests rolling.",
            "Mobile Support Company: combat groups, advance!"),
        c("Light Cavalry Company")(
            "{name}, Light Cavalry. The Stuarts are fast, light and terribly brave. Don't make them prove the brave part.",
            "Your turn, {name}. Strategic Maneuvers, they said. Not strategic milling about.",
            "{name}, the .50 cal is mounted. The hesitation is mounted too.")(
            "Light Cavalry Company: Stuarts saddled up.",
            "Light Cavalry Company: light, fast and over the next hill.",
            "Light Cavalry Company: the Browning M2 is ready."),
        c("Heavy Cavalry Company")(
            "{name}, the Pershing is here. It cost a fortune. Try not to park it in front of a Pak.",
            "Your turn, {name}. The Requisition Officer has requisitioned you a plan. You lost it.",
            "{name}, Combined Arms means the arms work together. Yours are mostly arguing.")(
            "Heavy Cavalry Company: the Pershing has arrived.",
            "Heavy Cavalry Company: combined arms, one heavy fist.",
            "Heavy Cavalry Company: the Requisition Officer has the papers in order."),
        c("Tactical Support Company")(
            "{name}, Tactical Support. A bunker, a Calliope and P-47s. And still no idea where the enemy is.",
            "Your turn, {name}. The Calliope plays one song: everything nearby explodes. Choose the venue carefully.",
            "{name}, the MG bunker is lovely. It's also not moving, much like this game.")(
            "Tactical Support Company: the Calliope is tuned up.",
            "Tactical Support Company: P-47s strafing on request.",
            "Tactical Support Company: bunkers built, Stuarts on call."),
        c("Motor Pool")(
            "{name}, the Motor Pool. Pershings, Calliopes, and a traffic jam of indecision.",
            "Your turn, {name}. You have every vehicle in the catalogue. Drive one.",
            "{name}, Outmaneuver only works if you maneuver. That's in the name.")(
            "Motor Pool: engines running, keys in the ignition.",
            "Motor Pool: Pershings and Calliopes ready to roll.",
            "Motor Pool: time to outmaneuver."),
        c("Pathfinder Company")(
            "{name}, the Pathfinders found the path. You're refusing to take it.",
            "Your turn, {name}. The Airdrop Beacon is blinking. So is the enemy, in disbelief.",
            "{name}, 81mm mortars and a whole combat group from the sky. No pressure.")(
            "Pathfinder Company: beacons lit, the drop is coming.",
            "Pathfinder Company: the 81mm mortars are ranged in.",
            "Pathfinder Company: the path is marked."),
        c("Devil's Brigade")(
            "{name}, the Devil's Brigade. The enemy calls them black devils. Your opponents call you 'a relief'.",
            "Your turn, {name}. Ambush, Demolition, Sherman 76s. A whole toolbox, and you're holding it upside down.",
            "{name}, the Brigade blacked up their faces for the night raid. You're still in the briefing.")(
            "Devil's Brigade: faces blacked, demolitions packed.",
            "Devil's Brigade: the ambush is set.",
            "Devil's Brigade: the black devils are moving."),
        c("Cavalry Rifle Company")(
            "{name}, Step on it! It's an ability, and also a request.",
            "Your turn, {name}. The Dozer clears obstacles. It can't clear the one between your ears.",
            "{name}, Cavalry Riflemen, an Easy Eight and a 105mm Dozer. Charge, or at least trot.")(
            "Cavalry Rifle Company: step on it!",
            "Cavalry Rifle Company: Cavalry Riflemen mounting up.",
            "Cavalry Rifle Company: the Dozer clears the way."),
        c("Urban Assault Company")(
            "{name}, Urban Assault. The town is full of Buildings. The plan is full of holes.",
            "Your turn, {name}. The howitzers are ready to flatten the block. Make sure it's their block.",
            "{name}, the Dozer knocks down walls. Not, sadly, your opponent's patience.")(
            "Urban Assault Company: street by street, house by house.",
            "Urban Assault Company: the howitzers are ranged on the town.",
            "Urban Assault Company: the Jackson covers the advance."),
        c("Engineer Assault Company")(
            "{name}, the Assault Engineers can build anything. Except a winning position, so far.",
            "Your turn, {name}. Support Jeeps, a Dozer and a Jackson. Somebody hand the engineers a direction.",
            "{name}, the engineers fixed the bridge. Now cross it.")(
            "Engineer Assault Company: wrenches out, flamers lit.",
            "Engineer Assault Company: the Dozer leads the way.",
            "Engineer Assault Company: Support Jeeps on the move."),
        c("Engineering Corps")(
            "{name}, the Engineering Corps. Fast Deploy, they promised. Fast, they said.",
            "Your turn, {name}. The M3 Lee has a gun on top and a gun on the side. Point at least one of them forward.",
            "{name}, the Field Engineers built you a fine position. You'll need it, by the look of things.")(
            "Engineering Corps: deploy fast, build faster.",
            "Engineering Corps: the M3 Lee rolls out.",
            "Engineering Corps: field engineers at work."),
        c("Field Ordnance")(
            "{name}, Field Ordnance. There's a Medical Station now. Judging by your last turn, book a bed.",
            "Your turn, {name}. The Artillery Observer is watching. He's taking notes. They're not flattering.",
            "{name}, Fieldcraft means using the ground. Not lying on it waiting.")(
            "Field Ordnance: the observer has eyes on target.",
            "Field Ordnance: the medical station is open.",
            "Field Ordnance: fieldcraft and firepower."),
        c("Cavalry Support")(
            "{name}, Cavalry Support. The M3 Lee and the observer are ready. The commander is buffering.",
            "Your turn, {name}. Ranger Endurance Training, and you've still exhausted everyone's patience.",
            "{name}, the artillery is waiting for coordinates. Any coordinates. Please.")(
            "Cavalry Support: the M3 Lee is up.",
            "Cavalry Support: the artillery observer is calling it in.",
            "Cavalry Support: endurance training pays off today."),
        // WEHRMACHT
        c("Jaeger Infantry Doctrine")(
            "{name}, Jaeger Infantry. Camouflage is for hiding from the enemy, not from your turn.",
            "Your turn, {name}. The Panzerwerfer has one barrage. Aim it somewhere with people in it.",
            "{name}, Hull Down: sandbag the tank, by all means. Then maybe use it.")(
            "Jaeger Infantry Doctrine: camouflaged and waiting.",
            "Jaeger Infantry Doctrine: the Panzerwerfer is loaded.",
            "Jaeger Infantry Doctrine: the Ostwinds are on watch."),
        c("Spearhead Doctrine")(
            "{name}, Spearhead Doctrine. A spearhead goes forward. That's the entire concept.",
            "Your turn, {name}. The Tiger is here. It's terrifying, and somehow still behind your own lines.",
            "{name}, incendiary mortars ready. Try not to set fire to the plan again.")(
            "Spearhead Doctrine: the Tiger leads the spear.",
            "Spearhead Doctrine: recon in force, then strike.",
            "Spearhead Doctrine: the bombers are loaded."),
        c("Mechanized Doctrine")(
            "{name}, Mechanized Doctrine. Everyone has a Speed Die and nowhere to go.",
            "Your turn, {name}. The 222s surge forward. Somebody tell them where.",
            "{name}, smoke canisters ready. A smokescreen won't hide this plan, but it might help.")(
            "Mechanized Doctrine: armored cars surging forward.",
            "Mechanized Doctrine: grenadiers mounted and moving.",
            "Mechanized Doctrine: smoke canisters ready."),
        c("Festung Armor Doctrine")(
            "Your turn, {name}. Bunkers, a Pak 43, and absolutely no intention of leaving the house.",
            "{name}, Festung means fortress. It doesn't mean nap.",
            "{name}, the Tiger has been called in to guard the bunkers. The bunkers feel very safe. The Control Points feel abandoned.")(
            "Festung Armor Doctrine: the fortress holds.",
            "Festung Armor Doctrine: the Pak 43 covers the approach.",
            "Festung Armor Doctrine: the Tiger guards the line."),
        c("Panzerkorps Doctrine")(
            "{name}, Panzerkorps. German Industry built you tanks. It didn't build you a plan.",
            "Your turn, {name}. Armor Blitzkrieg: the blitz part is important.",
            "{name}, the Elite Sturmpanzer is very elite. Please let it do something elite.")(
            "Panzerkorps Doctrine: German industry delivers.",
            "Panzerkorps Doctrine: armor blitzkrieg!",
            "Panzerkorps Doctrine: the Sturmpanzer rolls out."),
        c("Elite Troops Doctrine")(
            "{name}, Elite Troops. Stormtroopers, G43s, veterans. Elite everything except the decisions.",
            "Your turn, {name}. The Panzer Grenadiers are veterans. They've seen this mistake before.",
            "{name}, LMG-42s on every squad. The enemy is shaking. With laughter, so far.")(
            "Elite Troops Doctrine: the Stormtroopers are ready.",
            "Elite Troops Doctrine: veterans in the line.",
            "Elite Troops Doctrine: G43s and LMG-42s loaded."),
        c("Terror Doctrine")(
            "{name}, the King Tiger is terrifying. Mostly to your own Fuel.",
            "Your turn, {name}. The Stukas are screaming. So is your logistics officer.",
            "{name}, Terror Doctrine. The only terror so far is how long this is taking.")(
            "Terror Doctrine: the King Tiger is coming.",
            "Terror Doctrine: the Stukas are in the air.",
            "Terror Doctrine: break through!"),
        c("Tank Destroyer Doctrine")(
            "{name}, Tank Destroyer Doctrine. The Jagdpanther destroys tanks. Find one.",
            "Your turn, {name}. You've marked the target. Now hit it. That's the second half of the process.",
            "{name}, the Jaeger Sniper is patient. Everyone else has run out.")(
            "Tank Destroyer Doctrine: the Jagdpanther is hunting.",
            "Tank Destroyer Doctrine: target marked.",
            "Tank Destroyer Doctrine: the Pak 43 has the range."),
        c("Infantry Storm Doctrine")(
            "{name}, Infantry Storm. A storm moves. Yours is a light drizzle.",
            "Your turn, {name}. Flame Projectors on the half-tracks. Very warm. Very close. Very much your problem if it goes wrong.",
            "{name}, the Stuka's ready and the sniper's set. Storm something.")(
            "Infantry Storm Doctrine: storm the line!",
            "Infantry Storm Doctrine: the half-tracks are rolling.",
            "Infantry Storm Doctrine: the sniper is in position."),
        c("Festung Support Doctrine")(
            "{name}, Festung Support. The Osttruppen are sandbagging the half-track. Again.",
            "Your turn, {name}. The Pak half-track can move. That's its whole selling point.",
            "{name}, a fortress is only useful if someone attacks it. Or if you leave it.")(
            "Festung Support Doctrine: the line is sandbagged.",
            "Festung Support Doctrine: half-tracks in support.",
            "Festung Support Doctrine: the Osttruppen are holding."),
        c("Lightning War Doctrine")(
            "{name}, Lightning War. Lightning is fast. Please take the hint.",
            "Your turn, {name}. Tactical Movement is an ability, not a hobby.",
            "{name}, the Tiger's here for the blitz. It's been waiting for the 'krieg' part.")(
            "Lightning War Doctrine: strike like lightning.",
            "Lightning War Doctrine: half-tracks forward.",
            "Lightning War Doctrine: the Tiger joins the blitz."),
        c("Luftwaffe Supply Doctrine")(
            "{name}, Luftwaffe Supply. The JU52 drops supplies. It can't drop you a better plan.",
            "Your turn, {name}. Medical airdrop inbound. Given recent events, a sensible precaution.",
            "{name}, the Panzerwerfer's ready. The Luftwaffe would like to see it used before it rusts.")(
            "Luftwaffe Supply Doctrine: the JU52 is inbound.",
            "Luftwaffe Supply Doctrine: medical airdrop ready.",
            "Luftwaffe Supply Doctrine: the Panzerwerfer is set."),
        c("Fortified Armor Doctrine")(
            "{name}, Fortified Armor. Side skirts on every tank, and still the enemy finds a way in.",
            "Your turn, {name}. The Command Panzer IV is on the radio. It's asking what the plan is.",
            "{name}, the Command Radio Net is live. Every unit can hear you hesitate.")(
            "Fortified Armor Doctrine: the Command Panzer is on the net.",
            "Fortified Armor Doctrine: side skirts fitted.",
            "Fortified Armor Doctrine: the radio net is live."),
        c("Jaeger Armor Doctrine")(
            "{name}, Jaeger Armor. Early Warning, Spotting Scopes. You see everything coming, and do nothing about it.",
            "Your turn, {name}. For the Fatherland! Or at least for that Control Point over there.",
            "{name}, the sniper's spotted the target. Twice. He's started to wonder.")(
            "Jaeger Armor Doctrine: spotting scopes on.",
            "Jaeger Armor Doctrine: for the Fatherland!",
            "Jaeger Armor Doctrine: early warning, early strike."),
        c("Breakthrough Offensive")(
            "{name}, Breakthrough Offensive. A Tiger Ace! Shame about the general.",
            "Your turn, {name}. Rapid Production keeps the tanks coming. Rapid decisions would be nice too.",
            "{name}, the Panzerwerfer opened the breach. Somebody needs to go through it.")(
            "Breakthrough Offensive: the Tiger Ace is in the field.",
            "Breakthrough Offensive: rapid production rolling.",
            "Breakthrough Offensive: the breach is open."),
        // BRITISH FORCES
        c("Advanced Emplacements")(
            "{name}, Advanced Emplacements. You've built a lovely fort. The Control Points are elsewhere.",
            "Your turn, {name}. The 17 Pounder is in its emplacement, sipping tea, waiting for a target.",
            "{name}, a smoke emplacement too? You'll soon need a map of your own base.")(
            "Advanced Emplacements: the 17 Pounder is dug in.",
            "Advanced Emplacements: forward positions built.",
            "Advanced Emplacements: smoke and steel."),
        c("Royal Engineer Regiment")(
            "{name}, the Royal Engineers are up. They can fix anything except the plan.",
            "Your turn, {name}. The Churchill AVRE throws a demolition charge. Throw it at the enemy, ideally.",
            "{name}, Emergency War Speed! The emergency is this turn.")(
            "Royal Engineer Regiment: sappers to the front.",
            "Royal Engineer Regiment: the AVRE is ready.",
            "Royal Engineer Regiment: emergency war speed!"),
        c("Commando Regiment")(
            "{name}, the Commandos came in by glider. They'd like to know if you came in at all.",
            "Your turn, {name}. Covert Training: be sneaky. Not absent.",
            "{name}, the Staghound is ready, the commandos are in position, and the general is putting the kettle on.")(
            "Commando Regiment: the gliders have landed.",
            "Commando Regiment: commandos in position.",
            "Commando Regiment: the Staghound is up."),
        c("Lend Lease Assault Tactics")(
            "{name}, Lend Lease. You borrowed Thompsons and Staghounds. Try to return them in one piece.",
            "Your turn, {name}. Infiltration Commandos are in. Infiltrating your own turn, apparently.",
            "{name}, veteran Staghounds, and a rookie on the radio.")(
            "Lend Lease Assault Tactics: Thompsons issued.",
            "Lend Lease Assault Tactics: the Staghounds are rolling.",
            "Lend Lease Assault Tactics: commandos infiltrating."),
        c("Special Weapons Doctrine")(
            "{name}, Special Weapons. Operation Crocodile: a flamethrower on a Churchill. Subtle.",
            "Your turn, {name}. Hold the Line, they said. Not hold the turn.",
            "{name}, the anti-tank sniper has one job. You're the one holding it up.")(
            "Special Weapons Doctrine: Operation Crocodile is go.",
            "Special Weapons Doctrine: hold the line!",
            "Special Weapons Doctrine: the AP sniper is set."),
        c("Infantry Support Regiment")(
            "{name}, Infantry Support. The squads are bolstered, the WASP is lit, and the general is dithering.",
            "Your turn, {name}. Veteran Cromwells. They've been in worse spots than this, though not often.",
            "{name}, Bolster Infantry adds a man to every squad. Send at least one of them forward.")(
            "Infantry Support Regiment: squads bolstered.",
            "Infantry Support Regiment: the WASP is lit.",
            "Infantry Support Regiment: Cromwells in support."),
        c("Hammer Doctrine")(
            "{name}, Hammer Doctrine. With a hammer, everything looks like a nail. Hit one.",
            "Your turn, {name}. The Comet is fast. It's had a lot of time to go nowhere.",
            "{name}, English Industry built you a Sexton. Point it somewhere useful.")(
            "Hammer Doctrine: the hammer falls.",
            "Hammer Doctrine: the Comet is ready.",
            "Hammer Doctrine: the Sexton is ranged in."),
        c("Royal Artillery Regiment")(
            "{name}, Royal Artillery. Perimeter Overwatch is lovely. Firing it would be lovelier.",
            "Your turn, {name}. The Sexton's crew want coordinates, not a promise.",
            "{name}, the 17 Pounder is in position. The enemy, sadly, is not where you aimed it.")(
            "Royal Artillery Regiment: the guns are ranged.",
            "Royal Artillery Regiment: perimeter overwatch is up.",
            "Royal Artillery Regiment: the 17 Pounder awaits."),
        c("Royal Armored Corps")(
            "{name}, the Royal Armored Corps. A Firefly and a Comet, and the barrage is ready. Do the thing.",
            "Your turn, {name}. Universal Carriers, universally parked.",
            "{name}, the Firefly can kill a Tiger. It needs to be pointed at one first.")(
            "Royal Armored Corps: the Firefly is up.",
            "Royal Armored Corps: concentration barrage inbound.",
            "Royal Armored Corps: the Comet leads."),
        c("Tank Hunter Regiment")(
            "{name}, the Tank Hunters are hunting. The tanks are winning.",
            "Your turn, {name}. Boys AT Rifles: brave lads, small bullets. Choose targets accordingly.",
            "{name}, the Typhoons are in the air. The enemy's armor is, rudely, still on the ground.")(
            "Tank Hunter Regiment: the hunt is on.",
            "Tank Hunter Regiment: Typhoons overhead.",
            "Tank Hunter Regiment: the Firefly is stalking."),
        c("Special Service Brigade")(
            "{name}, the Special Service Brigade. Gammon Bombs are thrown, not hoarded.",
            "Your turn, {name}. The Commandos are ready. They're always ready. You're the bottleneck.",
            "{name}, veteran Centaurs, half horse, half howitzer, fully waiting on you.")(
            "Special Service Brigade: commandos ready.",
            "Special Service Brigade: Gammon Bombs primed.",
            "Special Service Brigade: the Centaurs are up."),
        c("Assault Infantry Regiment")(
            "{name}, Assault Infantry. Thompsons and a Valentine. The assault part is optional, apparently.",
            "Your turn, {name}. Infantry Tank Support: the tank goes with the infantry. Both go forward.",
            "{name}, the Churchill AVRE is here to knock down walls. Start with the wall you've built around this turn.")(
            "Assault Infantry Regiment: Thompsons up, advance!",
            "Assault Infantry Regiment: the Valentine moves with the infantry.",
            "Assault Infantry Regiment: the AVRE is ready."),
        c("Assault Officer Regiment")(
            "{name}, Heroic Charge! Heroic. Charge. Neither is happening.",
            "Your turn, {name}. Operation Crocodile is fuelled. So is everyone's impatience.",
            "{name}, the officers have their pistols out and their maps upside down.")(
            "Assault Officer Regiment: heroic charge!",
            "Assault Officer Regiment: the Crocodile is fuelled.",
            "Assault Officer Regiment: officers forward."),
        c("Vanguard Operations Regiment")(
            "{name}, Vanguard Operations. The vanguard is the front. The front is that way.",
            "Your turn, {name}. A free Valentine, and you're keeping it for best.",
            "{name}, the Royal Engineers built the emplacement. Somebody should fight from it.")(
            "Vanguard Operations Regiment: the vanguard moves up.",
            "Vanguard Operations Regiment: the Valentine is here.",
            "Vanguard Operations Regiment: forward emplacement ready."),
        c("Polish Carpathian Brigade")(
            "{name}, the Carpathian Brigade. They took Monte Cassino. You can take one Control Point.",
            "Your turn, {name}. The Black Prince is slow. That's no excuse for you.",
            "{name}, Rigorous Vehicle Training, and the vehicles are still in the motor pool.")(
            "Polish Carpathian Brigade: the Lancers move out.",
            "Polish Carpathian Brigade: the Matilda leads.",
            "Polish Carpathian Brigade: the Black Prince is coming."),
        c("Shock Assault Regiment")(
            "{name}, Canadian Shock Troops. The only shock so far is that it's still your turn.",
            "Your turn, {name}. Attacking Spirit! The spirit is willing. The general is thinking about it.",
            "{name}, the smoke is laid. Go through it. That's why it's there.")(
            "Shock Assault Regiment: the Canadians are ready.",
            "Shock Assault Regiment: attacking spirit!",
            "Shock Assault Regiment: smoke laid, go."),
        c("Logistical Supremacy")(
            "{name}, Logistical Supremacy. Supreme logistics, mediocre everything else.",
            "Your turn, {name}. The ANZACs are light infantry, not light snacks for the enemy MGs.",
            "{name}, the Dingo is a forward observer. Forward. It's in the job title.")(
            "Logistical Supremacy: the supply lines hold.",
            "Logistical Supremacy: the ANZACs are moving.",
            "Logistical Supremacy: the Dingo spots ahead."),
        c("Artillery Support")(
            "{name}, Artillery Support. A heavy mortar, a Grant and a Dingo. Tell them what to shoot.",
            "Your turn, {name}. The towed mortar is towed. Have it untowed and firing.",
            "{name}, the Matilda's slow, but it's beaten you to the front.")(
            "Artillery Support: the heavy mortar is ranged.",
            "Artillery Support: the Grant is up.",
            "Artillery Support: the Dingo has eyes on target."),
        c("Heavy Armor Support")(
            "{name}, the Black Prince is warming up. Slowly. Very slowly.",
            "Your turn, {name}. Vehicle Over Repair: the tanks are better than new. The plan is older than ever.",
            "{name}, heavy armor is heavy. That doesn't mean it can't move.")(
            "Heavy Armor Support: the Black Prince rolls.",
            "Heavy Armor Support: repairs done, tanks ready.",
            "Heavy Armor Support: the Grant is up."),
        c("Polish Cavalry Regiment")(
            "{name}, No Man Left Behind. Including, sadly, the one stuck on this turn.",
            "Your turn, {name}. The Lancers are mounted on Stuarts now. Progress! Use it.",
            "{name}, Strategic Maneuvers. Maneuver, strategically. Either word would do.")(
            "Polish Cavalry Regiment: no man left behind.",
            "Polish Cavalry Regiment: the Stuarts ride.",
            "Polish Cavalry Regiment: strategic maneuvers."),
        c("Commonwealth Defense")(
            "{name}, Commonwealth Defense. ANZACs, Canadians, Stuarts. The whole Empire's waiting on you.",
            "Your turn, {name}. Point Assault: the point is to assault.",
            "{name}, defense is fine. But the Control Points won't capture themselves.")(
            "Commonwealth Defense: the Commonwealth stands together.",
            "Commonwealth Defense: ANZACs and Canadians ready.",
            "Commonwealth Defense: point assault!"),
        c("Army in Exile")(
            "{name}, Army in Exile. They seek vengeance. They'd settle for a move.",
            "Your turn, {name}. The Land Mattress is loaded. Make the enemy's bed for them.",
            "{name}, the Lancers have come a long way. Don't make them wait the last mile.")(
            "Army in Exile: seek vengeance!",
            "Army in Exile: the Land Mattress is loaded.",
            "Army in Exile: the Lancers ride on."),
        c("Rocketry Support")(
            "{name}, Rocketry Support. Rockets everywhere, and none of them launched.",
            "Your turn, {name}. The Perimeter Monitor sees the enemy coming. It also sees you doing nothing.",
            "{name}, the sharpshooters are ready. Their target is your opponent, not the clock.")(
            "Rocketry Support: rockets ready.",
            "Rocketry Support: the Land Mattress is set.",
            "Rocketry Support: sharpshooters in position."),
        c("Field Support")(
            "{name}, Field Support. The Radio Net is up. All it's broadcasting is silence.",
            "Your turn, {name}. Withdraw and Refit: it's for after a fight. Have one first.",
            "{name}, the AP sniper and the Canadians are ready. The field is supported. The general is not.")(
            "Field Support: the radio net is up.",
            "Field Support: withdraw, refit, return.",
            "Field Support: the Canadians are ready."),
        c("Demolition Engineers")(
            "{name}, Demolition Engineers. The mines are laid. Remember where.",
            "Your turn, {name}. The Royal Engineers want something to blow up. Give them an enemy, not a friend.",
            "{name}, the Forward Repair Assembly can fix tanks. It can't fix this turn.")(
            "Demolition Engineers: mines laid.",
            "Demolition Engineers: sappers ready.",
            "Demolition Engineers: forward repairs set up."),
        c("Infantry Assault")(
            "{name}, Ayo Gorkhali! The Gurkhas are coming. Well, they will be, once you decide.",
            "Your turn, {name}. Valour is an ability. It's not passive. Do something valorous.",
            "{name}, the Volunteer Infantry volunteered. You haven't, yet.")(
            "Infantry Assault: Ayo Gorkhali!",
            "Infantry Assault: valour in the line.",
            "Infantry Assault: the Gurkhas are ready."),
        // SOVIET FORCES
        c("Assault Tactics")(
            "{name}, Assault Tactics. Ramming Maneuver! It's not a metaphor. Hit something.",
            "Your turn, {name}. The T-34 Wave is ready. A wave moves. That's what makes it a wave.",
            "{name}, Supply Recon found the supplies. You found reasons to wait.")(
            "Assault Tactics: the T-34 wave rolls.",
            "Assault Tactics: ramming speed!",
            "Assault Tactics: supply recon is out."),
        c("Soviet Ranged Tactics")(
            "{name}, Ranged Tactics. You can shoot from far away. You can also shoot from close. Shoot.",
            "Your turn, {name}. The DShK is set up. The ambush is set up. The general is set down.",
            "{name}, veteran SU-76s. They've seen it all, mostly your units retreating.")(
            "Soviet Ranged Tactics: the DShK is set up.",
            "Soviet Ranged Tactics: the ambush is set.",
            "Soviet Ranged Tactics: the SU-76s are on watch."),
        c("Elite Artillery Tactics")(
            "{name}, Elite Artillery. Wave and Shell: the wave goes in after the shells. Neither has moved.",
            "Your turn, {name}. The Artillery Eye is open. It's staring at you.",
            "{name}, veteran mortars. Very accurate. Very bored.")(
            "Elite Artillery Tactics: the guns are ranged.",
            "Elite Artillery Tactics: wave and shell!",
            "Elite Artillery Tactics: veteran mortars ready."),
        c("Conscript Support Tactics")(
            "Your turn, {name}. Plenty more where those came from. That's the doctrine, not an excuse.",
            "{name}, Hit the Dirt! The conscripts did. They're still down there, waiting for orders.",
            "{name}, Rapid Conscription keeps the squads coming. Rapid thinking would help too.")(
            "Conscript Support Tactics: the conscripts are ready.",
            "Conscript Support Tactics: the T-34-85 is up.",
            "Conscript Support Tactics: rapid conscription!"),
        c("NKVD Disruption Tactics")(
            "{name}, NKVD Disruption. The only thing disrupted so far is the tempo.",
            "Your turn, {name}. The IL-2 is overhead. It's asking for a target. Any target.",
            "{name}, the Forward HQ is set up. Forward. It's in the name.")(
            "NKVD Disruption Tactics: the IL-2 is overhead.",
            "NKVD Disruption Tactics: forward HQ established.",
            "NKVD Disruption Tactics: the SU-85s are hunting."),
        c("Armored Assault Tactics")(
            "{name}, Armored Assault. The T-80 has a two-man turret. Both men are waiting for you.",
            "Your turn, {name}. Smoke Ambush: smoke, then ambush. You've done neither.",
            "{name}, Recon Mode on, and still nobody knows where you're going.")(
            "Armored Assault Tactics: the T-70 leads.",
            "Armored Assault Tactics: smoke ambush set.",
            "Armored Assault Tactics: recon mode on."),
        c("Frontal Assault Doctrine")(
            "{name}, Frontal Assault. It's frontal. It's an assault. It's not complicated.",
            "Your turn, {name}. The IS-2 is here with 122mm shells. Point them at the enemy, comrade.",
            "{name}, the 2nd Wave is ready. The 1st Wave would like to know when they're going.")(
            "Frontal Assault Doctrine: the IS-2 is up.",
            "Frontal Assault Doctrine: shock troops forward!",
            "Frontal Assault Doctrine: the second wave is ready."),
        c("Guards Motor Tactics")(
            "{name}, Guards Motor. The Guards are motivated. The motor is running. The commander is idling.",
            "Your turn, {name}. You've marked the target. The IS-2 would like permission to hit it.",
            "{name}, 122mm shells for the IS-2. Heavy. Expensive. Unfired.")(
            "Guards Motor Tactics: the Guards are mounted.",
            "Guards Motor Tactics: the IS-2 is up.",
            "Guards Motor Tactics: target marked."),
        c("Urban Defense Tactics")(
            "{name}, Urban Defense. The KV-2 has a huge gun and a huge turret and moves like a house. You've matched its speed.",
            "Your turn, {name}. The Partisans are in the ruins. Are you?",
            "{name}, the Forward Station is up. The front, sadly, is still far away.")(
            "Urban Defense Tactics: the city holds.",
            "Urban Defense Tactics: Partisans in the ruins.",
            "Urban Defense Tactics: the KV-2 is up."),
        c("Urban Assault Tactics")(
            "{name}, Urban Assault. Rally Point set. Now rally.",
            "Your turn, {name}. The anti-tank Partisans have one rule: the tank must be nearby. Make it nearby.",
            "{name}, the KV-2 shells buildings. Pick a building.")(
            "Urban Assault Tactics: rally point set.",
            "Urban Assault Tactics: the KV-2 is up.",
            "Urban Assault Tactics: the Partisans move in."),
        c("Counterattack Tactics")(
            "{name}, Counterattack Tactics. A counterattack needs an attack first. Then yours.",
            "Your turn, {name}. The ISU-152 has factory modifications. Your plan has none.",
            "{name}, the Penal Battalion is expendable. So, it seems, is this turn.")(
            "Counterattack Tactics: counterattack!",
            "Counterattack Tactics: the ISU-152 is up.",
            "Counterattack Tactics: the Penal Battalion is ready."),
        c("Heroes of Stalingrad")(
            "{name}, Heroes of Stalingrad. The heroes held for months. You're struggling with one turn.",
            "Your turn, {name}. The sharpshooters are in the rubble. The decoy fooled no one, least of all your opponent.",
            "{name}, the Guards Rifles are ready. Not one step back. One forward would be lovely.")(
            "Heroes of Stalingrad: not one step back!",
            "Heroes of Stalingrad: sharpshooters in the rubble.",
            "Heroes of Stalingrad: the ISU-152 is up."),
        c("Siege Militia")(
            "{name}, Siege Militia. Soviet Architecture: concrete, sturdy, not going anywhere. Like you.",
            "Your turn, {name}. The Partisans are armed. Arm them with orders too.",
            "{name}, a siege is when the enemy can't get in. Not when you can't get out.")(
            "Siege Militia: the city is fortified.",
            "Siege Militia: Partisans armed.",
            "Siege Militia: the ISU-152 is up."),
        c("Frontline Tactics")(
            "{name}, For Mother Russia! She'd like you to make a move.",
            "Your turn, {name}. The conscripts have engineer packs. They can build a road to the front. Use it.",
            "{name}, Frontline Tactics. The frontline is that way, comrade.")(
            "Frontline Tactics: for Mother Russia!",
            "Frontline Tactics: the engineers are packed.",
            "Frontline Tactics: the ISU-152 is up."),
        c("Soviet Spetsnaz Brigade")(
            "{name}, Spetsnaz. Special forces. Special delay.",
            "Your turn, {name}. Battlefield Promotions are earned on the battlefield. The battlefield is waiting.",
            "{name}, the Shock Troops are ready. The only shock so far is the length of this turn.")(
            "Soviet Spetsnaz Brigade: the Shock Troops are ready.",
            "Soviet Spetsnaz Brigade: battlefield promotions await.",
            "Soviet Spetsnaz Brigade: the Penal Battalion moves."),
        c("Terror Tactics")(
            "{name}, Terror Tactics. The Katyushas sing. The KV-8 burns. The commander dithers.",
            "Your turn, {name}. A flame tank is for close range. Get close.",
            "{name}, the Guards are ready and the T-34-85 is rolling. Terrify someone.")(
            "Terror Tactics: the Katyushas are loaded.",
            "Terror Tactics: the KV-8 is fuelled.",
            "Terror Tactics: the Guards are up."),
        c("Shock Rifle Tactics")(
            "{name}, Shock Rifle Tactics. The ML-20 is ready. It's a big gun, and it hates waiting.",
            "Your turn, {name}. The anti-tank ambush works when a tank comes. Go and fetch one.",
            "{name}, the KV-8's flame is lit. Please let it cook something other than time.")(
            "Shock Rifle Tactics: the ML-20 is ranged.",
            "Shock Rifle Tactics: the ambush is set.",
            "Shock Rifle Tactics: the KV-8 is up."),
        c("Soviet Industry Tactics")(
            "{name}, Soviet Industry. The factories never stop. You've found a way.",
            "Your turn, {name}. The T-34-85 rolled off the line. Roll it toward the enemy.",
            "{name}, the Forward Station is built. The forward part remains a theory.")(
            "Soviet Industry Tactics: the factories roll.",
            "Soviet Industry Tactics: the T-34-85 is up.",
            "Soviet Industry Tactics: forward station built."),
        c("Reserve Army")(
            "{name}, the Reserve Army. Reserves are for later. It's later.",
            "Your turn, {name}. Advanced Fortifications are lovely. The enemy is capturing points around them.",
            "{name}, the Katyusha is free. The advice is free too: fire it.")(
            "Reserve Army: the reserves are called up.",
            "Reserve Army: the Katyusha is ready.",
            "Reserve Army: the fortifications hold."),
        c("Shock Motor Heavy Tactics")(
            "{name}, Shock Motor Heavy. Heavy, yes. Shock, not yet. Motor, idling.",
            "Your turn, {name}. Vehicle Crew Training: the crews know what to do. Tell them to do it.",
            "{name}, you can detect armored vehicles. Now detect a plan.")(
            "Shock Motor Heavy Tactics: the Shock Troops mount up.",
            "Shock Motor Heavy Tactics: mechanized support rolling.",
            "Shock Motor Heavy Tactics: crews trained and ready."),
        c("Airborne Troops Tactics")(
            "{name}, Airborne Guards. The planes are ready. The paratroopers are ready. Jump, comrade.",
            "Your turn, {name}. Rally Points everywhere and nobody's rallying.",
            "{name}, the DShK came down by parachute. It can't move by itself after that.")(
            "Airborne Troops Tactics: the Guards are jumping.",
            "Airborne Troops Tactics: rally points set.",
            "Airborne Troops Tactics: the DShK is down."),
        c("Shock Army")(
            "{name}, Shock Army. 120mm mortars, Katyushas, Penal Battalions. Shock them, please.",
            "Your turn, {name}. The T-34-85 is waiting at the start line. It's been waiting a while.",
            "{name}, the Penal Battalion is used to bad orders. Still, give it some.")(
            "Shock Army: the 120mm mortars are ranged.",
            "Shock Army: the Katyushas are loaded.",
            "Shock Army: the T-34-85 is up."),
        // OBERKOMMANDO WEST
        c("Terror Doctrine West")(
            "{name}, Terror Doctrine West. The King Tiger's here. So is the Fuel bill.",
            "Your turn, {name}. Recoup Losses! You'll need it, at this rate.",
            "{name}, Ober Defense is up. The Obers are defending your indecision admirably.")(
            "Terror Doctrine West: the King Tiger is coming.",
            "Terror Doctrine West: the Obers hold.",
            "Terror Doctrine West: recoup and strike."),
        c("Tank Destroyer West")(
            "{name}, Tank Destroyer West. The Jagdpanther wants tanks. You keep feeding it time.",
            "Your turn, {name}. The Puma prowls. Make it prowl toward the enemy.",
            "{name}, Panzerfusiliers, Puma, Jagdpanther. And a marked vehicle nobody's shot.")(
            "Tank Destroyer West: the Jagdpanther is hunting.",
            "Tank Destroyer West: the Puma prowls.",
            "Tank Destroyer West: target marked."),
        c("Defense in Depth")(
            "{name}, Defense in Depth. Very deep. The front line is somewhere in the next postcode.",
            "Your turn, {name}. Big Rocket Boom: the name's a promise. Keep it.",
            "{name}, Precision Strike is precise. Your timing is not.")(
            "Defense in Depth: the lines hold deep.",
            "Defense in Depth: precision strike ready.",
            "Defense in Depth: the big rocket is loaded."),
        c("Atlantic Wall")(
            "{name}, the Atlantic Wall. A wall is good. A wall with someone deciding things behind it is better.",
            "Your turn, {name}. The LeFH 18 is ranged. Aim it at the beach, not your coffee.",
            "{name}, the Coastal Reserves have arrived. They'd like an order.")(
            "Atlantic Wall: the wall holds.",
            "Atlantic Wall: the LeFH 18 is ranged.",
            "Atlantic Wall: coastal reserves arrive."),
        c("Overwatch Doctrine")(
            "{name}, Overwatch Doctrine. You're watching over everything. Act on some of it.",
            "Your turn, {name}. The Goliath is a tracked mine. Drive it at something.",
            "{name}, Valiant Assault! Valiant, yes. Assault, eventually.")(
            "Overwatch Doctrine: forward receivers up.",
            "Overwatch Doctrine: the Goliath rolls.",
            "Overwatch Doctrine: valiant assault!"),
        c("Luftwaffe Ground Forces")(
            "{name}, the Fallschirmjäger drop out of a clear sky, straight into a clear mistake.",
            "Your turn, {name}. FG42s for everyone, and the Stuka on call. Call it.",
            "{name}, the MG-34 is set up. The Fallschirmjäger are bored of watching it.")(
            "Luftwaffe Ground Forces: the Fallschirmjäger drop.",
            "Luftwaffe Ground Forces: the Stuka is on call.",
            "Luftwaffe Ground Forces: FG42s ready."),
        c("Storm Doctrine")(
            "{name}, Storm Doctrine. A storm is loud and fast. This is a drizzle.",
            "Your turn, {name}. The Hetzer has a flamethrower. Close the distance.",
            "{name}, the Kettenkrad is a veteran. It's seen the front. You haven't, yet.")(
            "Storm Doctrine: the storm breaks.",
            "Storm Doctrine: the Hetzer is up.",
            "Storm Doctrine: the Stukas are overhead."),
        c("Encirclement Doctrine")(
            "{name}, Encirclement. It's a circle. Go round the side.",
            "Your turn, {name}. The Volks are ready to encircle. They're encircling the start line, so far.",
            "{name}, Breakthrough Tactics: break through first, encircle after. Either works.")(
            "Encirclement Doctrine: the Volks move to encircle.",
            "Encirclement Doctrine: the Hetzer flanks.",
            "Encirclement Doctrine: break through!"),
        c("Joint Operations Doctrine")(
            "{name}, Joint Operations. The Jaegers, the Pak 43 and the Stuka are ready to work together. You're the missing joint.",
            "Your turn, {name}. Smoke canisters, from a Stuka. Clever. Now do something under the smoke.",
            "{name}, the Hetzer is up and the Pak 43 is dug in. One of them should fire.")(
            "Joint Operations Doctrine: the Jaegers are out.",
            "Joint Operations Doctrine: the Pak 43 is dug in.",
            "Joint Operations Doctrine: the Hetzer is up."),
        c("Breakthrough Doctrine")(
            "{name}, Breakthrough Doctrine. Panthers as reinforcements. Reinforce something.",
            "Your turn, {name}. Will Not Die, they say. The turn timer would like a word.",
            "{name}, the Panzerfusiliers are ready to break through. They'd like to know what.")(
            "Breakthrough Doctrine: the Panthers are coming.",
            "Breakthrough Doctrine: the Panzerfusiliers move up.",
            "Breakthrough Doctrine: break through!"),
        c("Scavenge Doctrine")(
            "{name}, Scavenge Doctrine. Thorough Salvage: you'll find plenty of your own wrecks.",
            "Your turn, {name}. The Puma and the Jaegers are out. The veteran LeFH is asking for a target.",
            "{name}, you scavenge after a fight. Fight first.")(
            "Scavenge Doctrine: the salvage crews are out.",
            "Scavenge Doctrine: the Puma prowls.",
            "Scavenge Doctrine: the veteran LeFH is ranged."),
        c("Elite Armored Doctrine")(
            "{name}, Elite Armored. The Sturmtiger fires one huge shell. Make it count, and make it soon.",
            "Your turn, {name}. A Heavy Luchs! It's a lynx with a weight problem. Like your tempo.",
            "{name}, Grand Assault. Grand, yes. Assault, pending.")(
            "Elite Armored Doctrine: the Sturmtiger is coming.",
            "Elite Armored Doctrine: the Luchs scouts ahead.",
            "Elite Armored Doctrine: grand assault!"),
        c("Fortifications Doctrine")(
            "{name}, Fortifications. Camouflaged forts. So well hidden even you've forgotten them.",
            "Your turn, {name}. The veteran Pak 43 has been waiting for a tank for three rounds. It's getting philosophical.",
            "{name}, the Scout Luchs found the enemy. It's waiting for you to find them too.")(
            "Fortifications Doctrine: the forts are camouflaged.",
            "Fortifications Doctrine: the Pak 43 is dug in.",
            "Fortifications Doctrine: the Luchs scouts ahead."),
        c("Firestorm Doctrine")(
            "{name}, Firestorm. The flamethrowers are lit. Please burn something of theirs.",
            "Your turn, {name}. Rocket Support is loaded. The rockets are tired of being supportive from a distance.",
            "{name}, the Kettenkrad has the Puma's back. Nobody has yours, judging by the board.")(
            "Firestorm Doctrine: the flamethrowers are lit.",
            "Firestorm Doctrine: rocket support ready.",
            "Firestorm Doctrine: the Puma prowls."),
        c("Grand Offense Doctrine")(
            "{name}, Grand Offense. It's grand. It's offensive. It's sitting still.",
            "Your turn, {name}. HEAT Shells loaded. The Puma is waiting for you to turn up the heat.",
            "{name}, the Volks have StG 44s now. Firepower isn't the problem.")(
            "Grand Offense Doctrine: StG 44s issued.",
            "Grand Offense Doctrine: HEAT shells loaded.",
            "Grand Offense Doctrine: the Puma is up."),
        // AFRIKAKORPS
        c("Italian Infantry")(
            "{name}, the Italian Infantry. Guastatori, Bersaglieri, and a navy offshore. Use at least one.",
            "Your turn, {name}. The Bersaglieri run everywhere. They'd like somewhere to run to.",
            "{name}, Off Shore Support is ready. The ships have been circling longer than you've been thinking.")(
            "Italian Infantry: the Bersaglieri are running.",
            "Italian Infantry: the Guastatori are ready.",
            "Italian Infantry: offshore support is on station."),
        c("Desperate Battle")(
            "{name}, Desperate Battle. It's in the name, and on the board.",
            "Your turn, {name}. Starburst Flares light up the night. They also light up your units, standing still.",
            "{name}, the veteran squad leaders have seen this before. They didn't like it then, either.")(
            "Desperate Battle: flares up!",
            "Desperate Battle: the Nebelwerfer is loaded.",
            "Desperate Battle: veteran squad leaders lead."),
        c("Last Stand")(
            "{name}, Last Stand. Not literally, hopefully. Though at this pace...",
            "Your turn, {name}. Strategic Mobility: you can go anywhere. Go somewhere.",
            "{name}, the Kradschützen are on their motorbikes, revving. Let them go.")(
            "Last Stand: the line holds.",
            "Last Stand: the Kradschützen ride out.",
            "Last Stand: the Nebelwerfer is loaded."),
        c("Stalling Tactics")(
            "{name}, Stalling Tactics. You've mastered the stalling part.",
            "Your turn, {name}. The minefield is laid. Remember it's there before you cross it.",
            "{name}, the GrB launcher is ready. A grenade isn't a paperweight.")(
            "Stalling Tactics: the minefield is laid.",
            "Stalling Tactics: the Panzerpioneers are digging in.",
            "Stalling Tactics: defensive positions set."),
        c("Armored Warfare Support")(
            "{name}, Armored Warfare. Flammpanzer IIIs, veteran gunners, superior fire drills. Superior decisions pending.",
            "Your turn, {name}. Battlefield Salvage only works once there's a battle.",
            "{name}, the gunners are veterans. They've been aiming at nothing for a while.")(
            "Armored Warfare Support: the Flammpanzers are lit.",
            "Armored Warfare Support: fire drills done.",
            "Armored Warfare Support: veteran gunners ready."),
        c("Armored Airpower Support")(
            "{name}, Armored Airpower. The Stuka is loitering. So are you.",
            "Your turn, {name}. Panzer Storm! The storm is the tanks moving. Make them move.",
            "{name}, veteran Panzer IIIs. Old hands. Older plan.")(
            "Armored Airpower Support: the Stuka is loitering.",
            "Armored Airpower Support: panzer storm!",
            "Armored Airpower Support: veteran Panzer IIIs ready."),
        c("Italian Combined Armor")(
            "{name}, Italian Combined Armor. The Semovente is camouflaged. So well that your opponent forgot you're playing.",
            "Your turn, {name}. Transfer Depots move supplies. Move units too.",
            "{name}, the Kradschützen are fast. They're also, currently, parked.")(
            "Italian Combined Armor: the Semovente is up.",
            "Italian Combined Armor: camouflage nets up.",
            "Italian Combined Armor: the Kradschützen ride."),
        c("Italian Combined Arms")(
            "{name}, Italian Combined Arms. Breda and Bolster! Bolster the plan while you're at it.",
            "Your turn, {name}. The 105 Howitzer is ready. Give the Bersaglieri something to run toward.",
            "{name}, combined arms means they fight together. Not wait together.")(
            "Italian Combined Arms: the Bersaglieri are up.",
            "Italian Combined Arms: the 105 Howitzer is ranged.",
            "Italian Combined Arms: Breda and bolster!"),
        c("Italian Field Engineers")(
            "{name}, Italian Field Engineers. Hold the Line, they said. Not hold everything.",
            "Your turn, {name}. Smoke and Cover: a fine plan. It needs moving units to cover.",
            "{name}, Counter Offensive! Counter. Offensive. Pick either and start there.")(
            "Italian Field Engineers: the Guastatori are ready.",
            "Italian Field Engineers: smoke and cover.",
            "Italian Field Engineers: counter offensive!"),
        c("Defensive Warfare")(
            "{name}, Defensive Warfare. Prepared Positions, all prepared. For what, nobody knows.",
            "Your turn, {name}. The Recon Tractor spotted the enemy. The enemy spotted you doing nothing.",
            "{name}, the 105 Howitzer can reach them from here. Go on.")(
            "Defensive Warfare: positions prepared.",
            "Defensive Warfare: the recon tractor scouts.",
            "Defensive Warfare: the 105 Howitzer is ranged."),
        c("Desert Skorpion")(
            "{name}, Desert Skorpion. A scorpion strikes. This one is sunbathing.",
            "Your turn, {name}. The Funkpanzerwagen has the radio. It's broadcasting a long silence.",
            "{name}, the Nebelwerfer is ready. It screams. You've got it whispering.")(
            "Desert Skorpion: the Skorpion strikes.",
            "Desert Skorpion: the Nebelwerfer is loaded.",
            "Desert Skorpion: the Funkpanzerwagen is on the radio."),
        c("Italian Coastal")(
            "{name}, Italian Coastal. The sea's at your back and the wall's in front. Pick a direction.",
            "Your turn, {name}. The 210/22 is a big gun. It wants a big target.",
            "{name}, the Coastal Reserves are here. They came by sea faster than you came to a decision.")(
            "Italian Coastal: the coastal wall holds.",
            "Italian Coastal: the 210/22 is ranged.",
            "Italian Coastal: coastal reserves arrive."),
        c("Italian Light Support")(
            "{name}, Italian Light Support. The L6/40 is light. The flame version is warm. Use both.",
            "Your turn, {name}. Flak Assault: flak guns, on the ground, pointed at the enemy. Do it.",
            "{name}, the Bersaglieri have their feathers on. They'd like to see some action.")(
            "Italian Light Support: the L6/40s are up.",
            "Italian Light Support: flak assault!",
            "Italian Light Support: the Bersaglieri are ready."),
        c("Italian Desert Raid")(
            "{name}, Italian Desert Raid. A raid is fast. Yours is still in the planning tent.",
            "Your turn, {name}. Veteran L6/40s. They've raided before. They'd like to again.",
            "{name}, Hull Down in the desert: lovely. Now crawl out.")(
            "Italian Desert Raid: the raid is on.",
            "Italian Desert Raid: veteran L6/40s ride.",
            "Italian Desert Raid: the Panzerpioneers move up."),
        c("Italian Tank Assault")(
            "{name}, Italian Tank Assault. Semoventes, an Elefant and motorbikes. A circus, and you're the ringmaster.",
            "Your turn, {name}. The Elefant is huge. It's also, apparently, stuck.",
            "{name}, a tank assault needs the tanks to assault something.")(
            "Italian Tank Assault: the Semoventes roll.",
            "Italian Tank Assault: the Elefant is up.",
            "Italian Tank Assault: the Kradschützen scout ahead."),
        // SHARED BY SEVERAL FACTIONS (lines that fit any of them)
        c("StuG Assault Doctrine")(
            "{name}, StuG Assault. The StuG has no turret. It turns by moving. Move it.",
            "Your turn, {name}. Tank Desant: infantry ride on the tank. Both should go somewhere.",
            "{name}, Target Weak Point! Starting, perhaps, with your opponent's patience.")(
            "StuG Assault Doctrine: the StuG is up.",
            "StuG Assault Doctrine: infantry on the tanks!",
            "StuG Assault Doctrine: target the weak point."),
        c("StuG Tactics")(
            "{name}, StuG Tactics. Turretless Terror. Terror requires you to actually point it somewhere.",
            "Your turn, {name}. Stormtroopers and a free StuG. That's a lot of free stuff doing nothing.",
            "{name}, the frag bombs are loaded. Drop them on the enemy, ideally.")(
            "StuG Tactics: turretless terror.",
            "StuG Tactics: the Stormtroopers are ready.",
            "StuG Tactics: the bombers are loaded."),
        c("Assault Support Doctrine")(
            "{name}, Assault Support. The Elefant is here. It's very big, and very parked.",
            "Your turn, {name}. The Recon Plane found the enemy. They're not hiding. Go and get them.",
            "{name}, the supply convoy is in. You're supplied for an assault. The assault is pending.")(
            "Assault Support Doctrine: the Elefant is up.",
            "Assault Support Doctrine: the recon plane is overhead.",
            "Assault Support Doctrine: the convoy is in."),
        c("Intel Disruption Doctrine")(
            "{name}, Intel Disruption. You've disrupted their intel. They still know exactly what you're doing: nothing.",
            "Your turn, {name}. The Disruption Beacons are up. The Marder is waiting for a tank to disrupt.",
            "{name}, Travel Speed: it's about moving fast. Ring a bell?")(
            "Intel Disruption Doctrine: the recon plane is up.",
            "Intel Disruption Doctrine: beacons deployed.",
            "Intel Disruption Doctrine: the Marder is hunting."),
        c("Tank Buster Doctrine")(
            "{name}, Tank Buster. The tanks are out there, completely unbusted.",
            "Your turn, {name}. The Pact of Steel holds. The plan, less so.",
            "{name}, the Marder's marked its target. It's starting to think you've marked it as decoration.")(
            "Tank Buster Doctrine: the Marder is hunting.",
            "Tank Buster Doctrine: the Pact of Steel holds.",
            "Tank Buster Doctrine: tank busters ready."),
        c("Special Operations")(
            "{name}, Special Operations. Very special. Very little operating.",
            "Your turn, {name}. The M3 is up and the target's marked. That's two thirds of an attack.",
            "{name}, Assault Operation! The assault part comes after the waiting part, eventually.")(
            "Special Operations: the special forces are ready.",
            "Special Operations: target marked.",
            "Special Operations: assault operation!"))

    private val byKey : Map[String, Lines] = all.map(l => key(l.name) -> l).toMap
}
