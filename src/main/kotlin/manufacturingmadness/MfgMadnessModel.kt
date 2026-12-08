package manufacturingmadness

import ksl.modeling.entity.*
import ksl.modeling.entity.ProcessModel
import ksl.modeling.entity.RequestQ
import ksl.modeling.entity.ResourceWithQ
import ksl.modeling.queue.Queue
import ksl.modeling.variable.*
import ksl.simulation.KSLEvent
import ksl.simulation.ModelElement
import ksl.utilities.random.rvariable.*

data class CellConfig(
    val name: String,
    val hasA: Boolean,
    val hasG: Boolean,
    val numLines: Int,
    val workersPerLine: Int,
    val numTesters: Int,
    val bufferSize: Int,
    val lineRule: String,
    val stationWorkers: List<Int> = listOf(1,1,2,1,1),
    val numFA: Int = 5,
    val numWiring: Int = 8,
    val numInspectors: Int = 2,
    val hoursPerDelayDay: Double = 24.0,
    val ecProbG: Double = 0.10,
    val demandFactor: Double = 1.0,
    val calibration: Int = 0,
    val warmUp: Double = 0.0,
)

class MfgCell(parent: ModelElement, val cfg: CellConfig): ProcessModel(parent, cfg.name) {

    private val calib = cfg.calibration > 0
    private val n = cfg.name

    //random variable helpers
    private fun rv(normal: RVariableIfc, constant: Double):RandomVariable {
        if (calib) {
           return RandomVariable(this,ConstantRV(constant))
        } else {
            return RandomVariable (this, normal)
        }
    }

    private fun bern(p:Double): RandomVariable {
        if (calib || p<= 0.00) {
            return RandomVariable(this,ConstantRV(0.0))
        } else{
            return RandomVariable(this, BernoulliRV(p))
        }
    }

    private fun happens(r:RandomVariable): Boolean {
        return r.value == 1.0
    }

    private fun days(r:RandomVariable): Double {
        return r.value * cfg.hoursPerDelayDay
    }

    private fun tri(mean: Double): TriangularRV {
        return TriangularRV(0.5 * mean, mean, 1.5 * mean)
    }

    //inputs
    private inner class TypeInputs(val type: String) {
        val isA = type == "A"
        var tba: RVariableIfc = ConstantRV(2.0)
        val sectionsPerItem: RandomVariable
        val unitsMinusOne: RandomVariable
        val level: RandomVariable
        val kitIncomplete: RandomVariable
        val engChange: RandomVariable
        val faTime: RandomVariable
        val wiringTime: RandomVariable
        val inspTime: RandomVariable

        init {
            var meanTBA = 3780.0 /(5100.0 /3.0)
            if (isA) {
                meanTBA = 3780.0 / (11900.0 /3.0)
            }
            if (!calib) {
                tba = ExponentialRV(meanTBA/ cfg.demandFactor)
            }
            var calibSections = 3.0
            if (cfg.calibration == 2 && !isA) {
                calibSections = 6.0
            }
            sectionsPerItem = rv(DEmpiricalRV(doubleArrayOf(1.0, 2.0, 3.0, 4.0, 6.0),doubleArrayOf(0.1,0.4,0.7,0.9,1.0)),calibSections)
            var faConst = 2.0
            if (cfg.calibration == 2) {
                faConst = 4.0
            }
            if (isA) {
                unitsMinusOne = rv(BinomialRV(0.2605,11), 3.0)
                level = rv(DEmpiricalRV(doubleArrayOf(1.0, 2.0, 3.0, 4.0),doubleArrayOf(0.30, 0.83,0.97, 1.0)),2.0)
                kitIncomplete = bern(0.669)
                engChange = bern(0.10)
                faTime = rv(tri(2.430), faConst)
                wiringTime = rv(tri(1.215), 1.0)
                inspTime = rv(tri(0.405), 0.5)
            } else {
                unitsMinusOne = rv(BinomialRV(0.2836,11), 3.0)
                level = rv(DEmpiricalRV(doubleArrayOf(1.0, 2.0),doubleArrayOf(0.45, 1.0)),2.0)
                kitIncomplete = bern(0.488)
                engChange = bern(cfg.ecProbG)
                faTime = rv(tri(1.418), faConst)
                wiringTime = rv(tri(0.083), 1.0)
                inspTime = rv(tri(0.167), 0.5)
            }
        }
    }
    private val inputsA = TypeInputs("A")
    private val inputsG = TypeInputs("G")

    private fun inputsFor(type: String): TypeInputs {
        if (type == "A"){
            return inputsA
        } else {
            return inputsG
        }
    }

    //inputs shared by both order types
    private val stTime = listOf(
        rv(TriangularRV(5.0 / 60, 10.0 / 60, 13.0 / 60), 0.155556),
        rv(TriangularRV(5.0 / 60, 7.0 / 60, 13.0 / 60), 0.138889),
        rv(TriangularRV(8.0 / 60, 10.0 / 60, 13.0 / 60), 0.172222),
        rv(TriangularRV(8.0 / 60, 15.0 / 60, 20.0 / 60), 0.238889),
        rv(TriangularRV(5.0 / 60, 20.0 / 60, 120.0 / 60), 0.805556))
    private val missingSectionParts = bern(0.04)
    private val missingPartsDelay = rv(TriangularRV(1.0, 5.0, 30.0), 0.0)// days
    private val kitDelay = rv(TriangularRV(1.0, 5.0, 30.0), 0.0)// days
    private val wrongUnitParts = bern(0.03)
    private val wrongUnitDelay = rv(TriangularRV(1.0, 2.5, 30.0), 0.0)// days
    private val engChangeDelay = rv(TriangularRV(1.0, 1.0, 3.0), 0.0)// days
    private val wrongSectionParts = bern(0.03)
    private val wrongSectionDelay = rv(TriangularRV(1.0 / 24.0, 2.5, 30.0), 0.0)// days
    private val buildTime = listOf(
        rv(UniformRV(0.75, 1.5), 2.8), rv(UniformRV(1.6, 4.0), 2.8),
        rv(UniformRV(4.1, 7.0), 2.8), rv(UniformRV(7.1, 13.0), 2.8))
    private val meanBuild = listOf(1.125, 2.8, 5.55, 10.05)
    private val testTime = rv(UniformRV(0.15, 0.30), 0.225)
    private val testFail = bern(0.10)
    private val unitReworkTime = rv(UniformRV(5.0 / 60, 30.0 / 60), 0.0)
    private val inspectionFail = bern(0.10)
    private val wiringFault = bern(0.80)
    private val sectionReworkTime = rv(WeibullRV(2.676, 1.658), 0.0)

    //queues and resources
    private val station3Q = RequestQ(this, "$n:Station3Q", discipline = Queue.Discipline.RANKED)
    private val station = mutableListOf<ResourceWithQ>()
    private val buffer = ResourceWithQ(this, capacity = cfg.bufferSize, name = "$n:Buffer")
    private val lines = mutableListOf<ResourceWithQ>()
    private val reworkBench = mutableListOf<ResourceWithQ>()
    private val testers = ResourceWithQ(this, capacity = cfg.numTesters, name = "$n:Testers")
    private val faQ = RequestQ(this, "$n:FinalAssemblyQ", discipline = Queue.Discipline.RANKED)
    private val faWorkers = ResourceWithQ(this, capacity = cfg.numFA, queue = faQ, name = "$n:FinalAssembly")
    private val wiringQ = RequestQ(this, "$n:WiringQ", discipline = Queue.Discipline.RANKED)
    private val wiring = ResourceWithQ(this, capacity = cfg.numWiring, queue = wiringQ, name = "$n:Wiring")
    private val inspectors = ResourceWithQ(this, capacity = cfg.numInspectors, name = "$n:Inspection")

    private val orderHoldQ = HoldQueue(this, "$n:OrderHoldQ")         // orders waiting for problems
    private val joinQ = HoldQueue(this, "$n:Station3JoinQ")           // item waits for all its shells
    private val itemHoldQ = HoldQueue(this, "$n:ShellsWithItemQ")     // shells travel with item through 4-5
    private val placedQ = HoldQueue(this, "$n:Station5BlockedQ")      // item waits for buffer space for all shells
    private val matchQ = HoldQueue(this, "$n:WaitForUnitsQ")          // shell waits for its own units
    private val sharedKitQ = HoldQueue(this, "$n:SharedKitQ")         // shared-queue scenario only
    private val pending = IntArray(cfg.numLines)                // units assigned to a line, not yet seized

    init {
        for (i in 0 until 5){
            if (i == 2) {
                station.add(ResourceWithQ(this, capacity = cfg.stationWorkers[i], queue = station3Q, name = "$n:Station3"))
            } else {
                station.add(ResourceWithQ(this, capacity = cfg.stationWorkers[i], name = "$n:Station${i + 1}"))
            }
        }
        for (i in 0 until cfg.numLines) {
            lines.add(ResourceWithQ(this, capacity = cfg.workersPerLine, name = "$n:Line${i + 1}"))
            reworkBench.add(ResourceWithQ(this, capacity = 1, name = "$n:ReworkBench${i + 1}"))
        }
    }

    //stats
    private val st5Working = TWResponse(this, "$n:Station5Working")
    private val ordersArrived = Counter(this, "$n:ItemOrdersArrived")
    private val ordersReleased = Counter(this, "$n:ItemOrdersReleased")
    private val sectionOrdersReleased = Counter(this, "$n:SectionOrdersReleased")
    private val shellsCompleted = Counter(this, "$n:SectionShellsCompleted")
    private val sectionsCompleted = Counter(this, "$n:SectionsCompleted")
    private val unitsBuilt = Counter(this, "$n:UnitsBuilt")
    private val unitsTested = Counter(this, "$n:UnitsTested")
    private val heldIndicator = Response(this, "$n:FractionOrdersHeld")
    private val holdOfHeld = Response(this, "$n:HoldTimeOfHeldOrders")
    private val blockedAtSt5 = Response(this, "$n:ItemBlockedAtStation5")
    private val releaseToComplete = Response(this, "$n:SectionReleaseToCompletion")
    private val arrivalToComplete = Response(this, "$n:SectionArrivalToCompletion")
    private val sectionHrsPerSection = Response(this, "$n:SectionHrsPerSection")
    private val unitHrsPerSection = Response(this, "$n:UnitHrsPerSection")
    private val testHrsPerSection = Response(this, "$n:UnitTestHrsPerSection")
    private val faHrsPerSection = Response(this, "$n:FAHrsPerSection")
    private val ordersPerHour = Response(this, "$n:ItemOrdersPerHour")
    private val sectionsPerHour = Response(this, "$n:SectionsPerHour")
    private val unitsPerHour = Response(this, "$n:UnitsBuiltPerHour")
    private val sectionsPerDay = Response(this, "$n:SectionsPerDay")
    private val unitsBuiltPerDay = Response(this, "$n:UnitsBuiltPerDay")
    private val unitsTestedPerDay = Response(this, "$n:UnitsTestedPerDay")
    private val unitsPerSectionOrder = Response(this, "$n:UnitsPerSectionOrder")
    private val bufferMax = Response(this, "$n:BufferMaxInRep")

    //totals after warmup
    private var secHrs = 0.0
    private var unitHrs = 0.0
    private var testHrs = 0.0
    private var faHrs = 0.0
    private var nOrders = 0.0
    private var nSectionOrders = 0.0
    private var nSections = 0.0
    private var nUnitsBuilt = 0.0
    private var nUnitsTested = 0.0
    private var bufferMaxThisRep = 0

    private fun counting(): Boolean{
        return time >= cfg.warmUp
    }
    val sectionFlowTime: ResponseCIfc
        get() = releaseToComplete

    //order arrivals
    private fun makeOrderA(): Order{
        return Order("A")
    }
    private fun makeOrderG(): Order{
        return Order("G")
    }

    private var generatorA: EntityGenerator<Order>? = null
    private var generatorG: EntityGenerator<Order>? = null

    init {
        if (cfg.hasA){
            generatorA = EntityGenerator(this::makeOrderA, inputsA.tba, inputsA.tba)
        }
        if (cfg.hasG){
            generatorG = EntityGenerator(this::makeOrderG, inputsG.tba, inputsG.tba)
        }
    }

    override fun initialize (){
        super.initialize()
        for (i in 0 until cfg.numLines) {
            pending[i] = 0
        }
        secHrs = 0.0
        unitHrs = 0.0
        testHrs = 0.0
        faHrs = 0.0
        nOrders = 0.0
        nSectionOrders = 0.0
        nSections = 0.0
        nUnitsBuilt = 0.0
        nUnitsTested = 0.0
        bufferMaxThisRep = 0
    }

    //add section order so that nothing is on the floor before releasing
    private inner class SectionOrder(val order: Order, val levels: List<Int>){
        val numUnits = levels.size
        var lineIndex = -1
        var shell: Shell? = null
        var unitsDone = 0
        var workContent = 0.0

        init {
            for (lv in levels) {
                workContent = workContent + meanBuild[lv -1]
            }
        }
    }

    //Item Order
    private inner class Order(val type:String): Entity(){
        val inputs = inputsFor(type)
        val numSections = inputs.sectionsPerItem.value.toInt()
        val sections = mutableListOf<SectionOrder>()
        var releaseTime = 0.0
        var shellsJoined = 0
        var shellsPlaced = 0

        init{
            for (k in 1..numSections) {
                val nu = 1 + inputs.unitsMinusOne.value.toInt()
                val levels = mutableListOf<Int>()
                for (u in 1..nu) {
                    levels.add(inputs.level.value.toInt())
                }
                sections.add(SectionOrder(this, levels))
            }
        }

        val orderProcess: KSLProcess = process(isDefaultProcess = true){
            ordersArrived.increment()
            if(counting()){
                nOrders = nOrders + 1.0
            }
            //possible problems and waiting for the longest
            var holdTime = 0.0
            for (s in sections){
                if(happens(missingSectionParts)){
                    holdTime = maxOf(holdTime, days(missingPartsDelay))
                }
                if (happens(inputs.kitIncomplete)){
                    holdTime = maxOf(holdTime, days(kitDelay))
                }
                for (u in 1..s.numUnits){
                    if(happens(wrongUnitParts)){
                        holdTime = maxOf(holdTime, days(wrongUnitDelay))
                    }
                    if (happens(inputs.engChange)){
                        holdTime = maxOf(holdTime, days(engChangeDelay))
                    }
                }
            }
            if (holdTime > 0.0){
                heldIndicator.value = 1.0
                schedule(this@MfgCell::releaseOrderEvent, holdTime, message = this@Order)
                hold(orderHoldQ)
                holdOfHeld.value = time - this@Order.createTime
            } else{
                heldIndicator.value = 0.0
            }
            //Release
            releaseTime = time
            ordersReleased.increment()
            for (s in sections){
                sectionOrdersReleased.increment()
                if (counting()){
                    nSectionOrders = nSectionOrders + 1.0
                }
                val shell = Shell(this@Order,s)
                s.shell = shell
                activate(shell.shellProcess)
                if (cfg.lineRule == "Shared FIFO" || cfg.lineRule == "Shared SPT"){
                    val kit = Kit(s)
                    activate(kit.kitProcess)
                } else{
                    assignLine(s)
                    for (lv in s.levels){
                        val unit = Unit(s,lv)
                        activate(unit.unitProcess)
                    }
                }
            }
            hold(joinQ) //wait for last shell to join order
            require(shellsJoined == numSections) {"item joined the wrong number of shells"}
            //station 4 and 5
            val a4 = seize(station[3])
            val t4 = stTime[3].value
            delay(t4)
            release(a4)
            if (counting()){
                secHrs = secHrs +t4
            }
            val a5 = seize(station[4])
            val t5 = stTime[4].value
            st5Working.increment()
            delay(t5)
            st5Working.decrement()
            if (counting()){
                secHrs = secHrs +t5
            }
            for (s in sections){
                shellsCompleted.increment()
            }
            val blockStart = time
            for (s in sections){
                itemHoldQ.removeAndResume(s.shell!!)
            }
            hold(placedQ)
            blockedAtSt5.value = time - blockStart
            release(a5)
        }
    }

    private fun releaseOrderEvent(event: KSLEvent<Order>) {
        orderHoldQ.removeAndResume(event.message!!)
    }

    //section shells
    private inner class Shell(val order: Order, val sec: SectionOrder) : Entity() {
        init {
            priority = 2
        }

        val shellProcess: KSLProcess = process() {
            for (k in 0..1) {   // stations 1 and 2
                val a = seize(station[k])
                val t = stTime[k].value
                delay(t)
                release(a)
                if (counting()) {
                    secHrs = secHrs + t
                }
            }
            if (happens(wrongSectionParts)) { // found at station 3 before work starts
                delay(days(wrongSectionDelay))
                this@Shell.priority = 1 // goes ahead of shells not yet started
            }
            val a3 = seize(station[2])
            val t3 = stTime[2].value
            delay(t3)
            release(a3)
            if (counting()) {
                secHrs = secHrs + t3
            }
            this@Shell.priority = 2
            // station 3 join: this counter belongs to this shell's own order, so orders won't mix
            order.shellsJoined = order.shellsJoined + 1
            if (order.shellsJoined == order.numSections) {
                if (joinQ.contains(order)) {
                    joinQ.removeAndResume(order)
                }
            }
            hold(itemHoldQ)// travels with its item through 4-5
            // buffer: one shell at a time as space becomes available
            val space = seize(buffer)
            require(buffer.numBusy <= cfg.bufferSize) { "buffer over capacity" }
            if (counting() && buffer.numBusy > bufferMaxThisRep) {
                bufferMaxThisRep = buffer.numBusy
            }
            order.shellsPlaced = order.shellsPlaced + 1
            if (order.shellsPlaced == order.numSections) {
                if (placedQ.contains(order)) {
                    placedQ.removeAndResume(order)
                }
            }
            // wait for its own units; check the count first in case they finished earlier
            if (sec.unitsDone < sec.numUnits) {
                hold(matchQ)
            }
            // final assembly; the shell gives up its buffer space when final assembly begins
            val f = seize(faWorkers)
            release(space)
            val tf = order.inputs.faTime.value
            delay(tf)
            release(f)
            val w = seize(wiring)
            val tw = order.inputs.wiringTime.value
            delay(tw)
            release(w)
            val i = seize(inspectors)
            val ti = order.inputs.inspTime.value
            delay(ti)
            release(i)
            var tr = 0.0
            if (happens(inspectionFail)) {
                this@Shell.priority = 1 // rework goes ahead of new sections
                if (happens(wiringFault)) {
                    val r = seize(wiring)// wiring fault: no re-inspection
                    tr = sectionReworkTime.value
                    delay(tr)
                    release(r)
                } else {
                    val r = seize(faWorkers)// assembly error: no rewiring, no re-inspection
                    tr = sectionReworkTime.value
                    delay(tr)
                    release(r)
                }
            }
            sectionsCompleted.increment()
            if (counting()) {
                faHrs = faHrs + tf + tw + ti + tr
                nSections = nSections + 1.0
            }
            releaseToComplete.value = time - order.releaseTime
            arrivalToComplete.value = time - order.createTime
        }
    }

    //Unit build on section line
    private inner class Unit(val sec: SectionOrder, val level: Int) : Entity() {
        val unitProcess: KSLProcess = process() {
            val li = sec.lineIndex
            pending[li] = pending[li] - 1
            val b = seize(lines[li])
            val tb = buildTime[level - 1].value
            delay(tb)
            release(b)
            unitsBuilt.increment()
            if (counting()) {
                unitHrs = unitHrs + tb
                nUnitsBuilt = nUnitsBuilt + 1.0
            }
            if (cfg.lineRule == "SHARED_FIFO" || cfg.lineRule == "SHARED_SPT") {
                dispatchKits()
            }
            val t = seize(testers)
            val tt = testTime.value
            delay(tt)
            release(t)
            unitsTested.increment()
            if (counting()) {
                testHrs = testHrs + tt
                nUnitsTested = nUnitsTested + 1.0
            }
            if (happens(testFail)) {  // reworked but not tested again
                val r = seize(reworkBench[li])
                val trw = unitReworkTime.value
                delay(trw)
                release(r)
                if (counting()) {
                    unitHrs = unitHrs + trw
                }
            }
            sec.unitsDone = sec.unitsDone + 1
            if (sec.unitsDone == sec.numUnits) {
                if (matchQ.contains(sec.shell!!)) {
                    matchQ.removeAndResume(sec.shell!!)
                }
            }
        }
    }

    //Kit shared queue
    private inner class Kit(val sec: SectionOrder) : Entity() {
        val kitProcess: KSLProcess = process() {
            val free = freeLineIndex()
            if (free >= 0 && sharedKitQ.isEmpty) {
                sec.lineIndex = free
                pending[free] = pending[free] + sec.numUnits
            } else {
                hold(sharedKitQ) // dispatchKits() picks the line first
            }
            for (lv in sec.levels) {
                val unit = Unit(sec, lv)
                activate(unit.unitProcess)
            }
        }
    }
    // a line is free if it has an idle worker not already promised to a kit and nobody waiting
    private fun freeLineIndex(): Int {
        for (i in 0 until cfg.numLines) {
            if (lines[i].numAvailableUnits - pending[i] > 0 && lines[i].waitingQ.isEmpty) {
                return i
            }
        }
        return -1
    }

    private fun dispatchKits() {
        while (sharedKitQ.size > 0) {
            val li = freeLineIndex()
            if (li < 0) {
                return
            }
            var chosen = sharedKitQ.peekNext() as Kit  // FIFO: first in line
            if (cfg.lineRule == "SHARED_SPT") {  // SPT: least build work first
                for (e in sharedKitQ) {
                    val k = e as Kit
                    if (k.sec.workContent < chosen.sec.workContent) {
                        chosen = k
                    }
                }
            }
            chosen.sec.lineIndex = li
            pending[li] = pending[li] + chosen.sec.numUnits
            sharedKitQ.removeAndResume(chosen)
        }
    }

    // line with the fewest units busy, waiting or promised, among lines first..last
    private fun leastLoaded(first: Int, last: Int): Int {
        var best = first
        for (i in first..last) {
            val load = lines[i].numBusy + lines[i].waitingQ.size + pending[i]
            val bestLoad = lines[best].numBusy + lines[best].waitingQ.size + pending[best]
            if (load < bestLoad) {
                best = i
            }
        }
        return best
    }

    private fun assignLine(s: SectionOrder) {
        val last = cfg.numLines - 1
        var li = 0
        if (cfg.lineRule == "FEWEST_UNITS") {
            li = leastLoaded(0, last)
        } else if (cfg.lineRule == "G_DEDICATED_LAST") {
            if (s.order.type == "G") {
                li = last   // Cell G work on its own line
            } else {
                li = leastLoaded(0, last - 1)
            }
        } else if (cfg.lineRule == "FAST_TRACK_LAST") {
            var hasLong = false
            for (lv in s.levels) {
                if (lv >= 3) {
                    hasLong = true
                }
            }
            if (hasLong) {
                li = leastLoaded(0, last - 1) // fast-track line never builds level 3-4
            } else {
                li = leastLoaded(0, last)
            }
        }
        s.lineIndex = li
        pending[li] = pending[li] + s.numUnits
    }

    //ratios formed within each replication
    override fun replicationEnded() {
        super.replicationEnded()
        val span = time - cfg.warmUp
        if (nSections > 0.0) {
            sectionHrsPerSection.value = secHrs / nSections
            unitHrsPerSection.value = unitHrs / nSections
            testHrsPerSection.value = testHrs / nSections
            faHrsPerSection.value = faHrs / nSections
        }
        if (nSectionOrders > 0.0) {
            unitsPerSectionOrder.value = nUnitsBuilt / nSectionOrders
        }
        ordersPerHour.value = nOrders / span
        sectionsPerHour.value = nSections / span
        unitsPerHour.value = nUnitsBuilt / span
        sectionsPerDay.value = nSections / (span / 15.0)
        unitsBuiltPerDay.value = nUnitsBuilt / (span / 15.0)
        unitsTestedPerDay.value = nUnitsTested / (span / 15.0)
        bufferMax.value = bufferMaxThisRep.toDouble()
    }
}