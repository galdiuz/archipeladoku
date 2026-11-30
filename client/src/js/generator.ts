interface Area {
    startRow: number
    startCol: number
    endRow: number
    endCol: number
}


interface PuzzleAreas {
    boards: Area[]
    blocks: Area[]
    rows: Area[]
    cols: Area[]
}


type Cell = [number, number]


type CellIndex = number


type Peers = number[]


type PeerMap = number[][]


type PossibilitiesMap = Int32Array


type Technique =
    | 'pointing_pairs'
    | 'box_line_reduction'
    | 'naked_pairs'
    | 'naked_triples'
    | 'hidden_pairs'
    | 'hidden_triples'
    | 'x_wing'
    | 'swordfish'
    | 'y_wing'


type GenerateArgs = GenerateLocalArgs | GenerateServerArgs


interface GenerateLocalArgs {
    additionalStartingBlocks: number
    blockSize: number
    boardsPerCluster?: number
    bundleSize: number
    difficulty: number
    disabledLocations: string[]
    discoTrapRatio: number
    duplicateProgression: number
    emojiTrapRatio: number
    numberOfBoards: number
    progression: Progression
    removeRandomCandidateRatio: number
    seed: number
    solveRandomCellRatio: number
    solveSelectedCellRatio: number
    techniques: string[]
    tunnelVisionTrapRatio: number
}


type Progression = 'fixed' | 'shuffled'


interface GenerateServerArgs {
    blockSize: number
    boardsPerCluster?: number
    blockUnlockOrder: number[]
    clusters: Cell[][]
    difficulty: number
    initialUnlockCount: number
    seed: number
    techniques?: string[]
}


interface Weighted {
    weight: number
}


interface UnlockOrderCluster extends Weighted {
    id: number
    blocks: Map<number, Cell>
    reward: number
    weight: number
}


interface UnlockMapCluster extends Weighted {
    id: number
    blocks: Map<number, Cell>
    locations: Map<number, UnlockLocation>
    weight: number
}


interface UnlockLocation extends Weighted {
    id: number
    weight: number
}


type BoardGenerationState =
    | PlacingNumbers
    | RemovingGivens
    | Completed
    | Failed


interface PlacingNumbers {
    type: 'PlacingNumbers'
    state: ClusterGenerationState
}


interface RemovingGivens {
    type: 'RemovingGivens'
    state: ClusterGenerationState
}


interface Completed {
    type: 'Completed'
    blockSize: number
    blockUnlockOrder: number[]
    bundles: Cell[][]
    disabledLocations: string[]
    givens: EncodedCellValue[]
    solution: EncodedCellValue[]
    puzzleAreas: EncodedPuzzleAreas
    unlockMap: [number, number][]
    initialUnlockCount: number
}


type EncodedCellValue = [number, number, number]


interface EncodedPuzzleAreas {
    boards: EncodedArea[]
    blocks: EncodedArea[]
    rows: EncodedArea[]
    cols: EncodedArea[]
}


type EncodedArea = [number, number, number, number]


interface Failed {
    type: 'Failed'
    reason: string
}


interface ClusterGenerationState {
    allCells: Set<Cell>
    allCellIndices: Set<CellIndex>
    allClusters: Cell[][]
    blockSize: number
    blockUnlockOrder: number[]
    bundles: Cell[][]
    disabledLocations: string[]
    cellBlockIndicesMap: CellIndex[][][]
    cellColIndicesMap: CellIndex[][][]
    cellRowIndicesMap: CellIndex[][][]
    cellIndicesToRemoveGivensFrom: Set<CellIndex>
    firstClusterRetries: number
    givens: Int32Array
    initialUnlockCount: number
    puzzleAreas: PuzzleAreas
    peerMap: PeerMap
    rng: () => number
    remainingClusters: Cell[][]
    solution: Int32Array
    solutionHistory: SolutionHistory[]
    techniques: Set<Technique>
    unlockMap: Map<number, number>
}


interface SolutionHistory {
    solution: Int32Array
    cluster: Cell[]
}


interface PropagationChanges {
    possibilities: [CellIndex, number][]
    solution: CellIndex[]
}


type UnlocksData = [number[], Map<number, number>, Cell[][], string[], number]


class BacktrackLimitError extends Error {}


const maxWidth: number = 180 // Enough to cover all supported configurations
const totalArraySize: number = maxWidth * maxWidth
const backtrackLimit = 5000
const maxFirstClusterRetries = 10

const solveRandomCellId = 1
const removeRandomCandidateId = 2
const progressiveBlockId = 101
const blockBundleBaseId = 1000
const solveSelectedCellId = 201
const emojiTrapId = 401
const discoTrapId = 402
const tunnelVisionTrapId = 403
const nothingId = 99

const techniqueTiers: Record<Technique, number> = {
    pointing_pairs: 2,
    box_line_reduction: 2,
    naked_pairs: 3,
    naked_triples: 3,
    hidden_pairs: 4,
    hidden_triples: 4,
    x_wing: 5,
    swordfish: 5,
    y_wing: 5,
}

const customDifficulty = 0


export function initGeneration(args: GenerateArgs): BoardGenerationState {
    if (![4, 6, 8, 9, 12, 16].includes(args.blockSize)) {
        return {
            type: 'Failed',
            reason: 'Unsupported block size',
        }
    }

    if (args.boardsPerCluster === undefined || args.boardsPerCluster <= 0) {
        args.boardsPerCluster = 100
    }

    const maxBoards = getMaxNumberOfBoards(args.blockSize, args.boardsPerCluster)
    const numberOfBoards = "numberOfBoards" in args
        ? Math.min(Math.max(1, args.numberOfBoards), maxBoards)
        : 1
    const positions: Cell[] = "clusters" in args
        ? args.clusters.reduce((acc, cluster) => acc.concat(cluster), [])
        : positionBoards(args.blockSize, args.boardsPerCluster, numberOfBoards)

    const boardPuzzleAreas: PuzzleAreas[] = []
    for (const [startRow, startCol] of positions) {
        const puzzleAreas = buildPuzzleAreasForBoard(args.blockSize, startRow, startCol)
        boardPuzzleAreas.push(puzzleAreas)
    }
    const puzzleAreas: PuzzleAreas = joinPuzzleAreas(boardPuzzleAreas)
    const areas: Area[] = [...puzzleAreas.blocks, ...puzzleAreas.rows, ...puzzleAreas.cols]
    const cellAreaIndicesMap: CellIndex[][][] = buildCellAreaIndicesMap(areas)
    const cellBlockIndicesMap: CellIndex[][][] = buildCellAreaIndicesMap(puzzleAreas.blocks)
    const cellRowIndicesMap: CellIndex[][][] = buildCellAreaIndicesMap(puzzleAreas.rows)
    const cellColIndicesMap: CellIndex[][][] = buildCellAreaIndicesMap(puzzleAreas.cols)
    const cells: Set<Cell> = new Set()
    const cellIndices: Set<CellIndex> = new Set()

    for (const board of puzzleAreas.boards) {
        const boardCells: Cell[] = getCellsInArea(board)
        for (const [row, col] of boardCells) {
            const cellIndex: CellIndex = getCellIndex(row, col)
            cells.add([row, col])
            cellIndices.add(cellIndex)
        }
    }

    if (args.seed == 422011699) { args.seed = 422011700 }
    const rng: () => number = createRandomGenerator(args.seed)
    const peerMap: PeerMap = buildPeerMap(cells, cellAreaIndicesMap)
    const clusters: Cell[][] = "clusters" in args
        ? args.clusters
        : buildClusters(positions, rng)
    const [ blockUnlockOrder, unlockMap, bundles, disabledLocations, initialUnlockCount ]: UnlocksData = "blockUnlockOrder" in args
        ? [args.blockUnlockOrder, new Map(), [], [], args.initialUnlockCount ?? args.blockSize]
        : buildUnlocks(
            args,
            puzzleAreas.blocks,
            clusters,
            rng
        )

    return {
        type: 'PlacingNumbers',
        state: {
            allCells: cells,
            allCellIndices: cellIndices,
            allClusters: clusters,
            blockSize: args.blockSize,
            unlockMap: unlockMap,
            blockUnlockOrder: blockUnlockOrder,
            bundles: bundles,
            disabledLocations: disabledLocations,
            cellBlockIndicesMap: cellBlockIndicesMap,
            cellColIndicesMap: cellColIndicesMap,
            cellRowIndicesMap: cellRowIndicesMap,
            cellIndicesToRemoveGivensFrom: new Set(cellIndices),
            givens: new Int32Array(totalArraySize),
            initialUnlockCount: initialUnlockCount,
            puzzleAreas: puzzleAreas,
            peerMap: peerMap,
            firstClusterRetries: 0,
            rng: rng,
            remainingClusters: clusters.slice(),
            solution: new Int32Array(totalArraySize),
            solutionHistory: [],
            techniques: resolveTechniques(args.difficulty, args.techniques ?? []),
        },
    }
}


function positionBoards(blockSize: number, boardsPerCluster: number, numberOfBoards: number): Cell[] {
    const fullClusters = Math.floor(numberOfBoards / boardsPerCluster)
    const remainingBoards = numberOfBoards % boardsPerCluster
    const totalClusters = fullClusters + (remainingBoards > 0 ? 1 : 0)
    const gridSize = Math.ceil(Math.sqrt(totalClusters))

    const [clusterRows, clusterCols] = getClusterDimensions(blockSize, boardsPerCluster)
    const clusterPositions: Cell[] = positionClusters(totalClusters, gridSize, clusterRows, clusterCols)

    let positions: Cell[] = []

    for (let i = 0; i < fullClusters; i++) {
        const clusterPosition = clusterPositions[i]!
        const clusterBoardPositions = positionBoardsInCluster(blockSize, boardsPerCluster)
        for (const [rowOffset, colOffset] of clusterBoardPositions) {
            positions.push([
                clusterPosition[0] + rowOffset - 1,
                clusterPosition[1] + colOffset - 1,
            ])
        }
    }
    if (remainingBoards > 0) {
        const clusterPosition = clusterPositions[fullClusters]!
        const clusterBoardPositions = positionBoardsInCluster(blockSize, remainingBoards)
        for (const [rowOffset, colOffset] of clusterBoardPositions) {
            positions.push([
                clusterPosition[0] + rowOffset - 1,
                clusterPosition[1] + colOffset - 1,
            ])
        }
    }

    return positions
}


function getClusterDimensions(blockSize: number, numberOfBoards: number): [number, number] {
    const sizeCluster: Cell[] = positionBoardsInCluster(blockSize, numberOfBoards)
    let maxRow = 0
    let maxCol = 0

    for (const [row, col] of sizeCluster) {
        if (row + blockSize - 1 > maxRow) {
            maxRow = row + blockSize - 1
        }
        if (col + blockSize - 1 > maxCol) {
            maxCol = col + blockSize - 1
        }
    }

    return [maxRow, maxCol]
}


function positionClusters(
    totalClusters: number,
    gridSize: number,
    clusterRows: number,
    clusterCols: number,
): Cell[] {
    const padding = 1
    const positions: Cell[] = []

    for (let i = 0; i < totalClusters; i++) {
        const ring = Math.floor(Math.sqrt(i))
        const ringStart = ring * ring
        const offset = i - ringStart

        if (offset < ring) {
            const row = offset
            const col = ring
            positions.push([
                row * (clusterRows + padding) + 1,
                col * (clusterCols + padding) + 1,
            ])
        } else {
            const row = ring
            const col = i - ringStart - ring

            positions.push([
                row * (clusterRows + padding) + 1,
                col * (clusterCols + padding) + 1,
            ])
        }
    }

    return positions
}


function positionBoardsInCluster(blockSize: number, numberOfBoards: number): Cell[] {
    const [overlapRows, overlapCols] = blockSizeToOverlap(blockSize)

    const spotsInGrid = function(side: number): number {
        return Math.ceil(side * side / 2)
    }

    const findSideLength = function(side: number): number {
        if (spotsInGrid(side) >= numberOfBoards) {
            return side
        } else {
            return findSideLength(side + 1)
        }
    }

    const isCornerOverlap = function(row: number, col: number, side: number): boolean {
        return (row + col) % 2 == 0
    }

    const mapToCell = function(row: number, col: number): Cell {
        return [
            row * (blockSize - overlapRows) + 1,
            col * (blockSize - overlapCols) + 1,
        ]
    }

    const gridSideLength = findSideLength(1)

    let gridPositions: Cell[] = []
    for (let r = 0; r < gridSideLength; r++) {
        for (let c = 0; c < gridSideLength; c++) {
            if (isCornerOverlap(r, c, gridSideLength)) {
                gridPositions.push(mapToCell(r, c))
            }
        }
    }

    gridPositions = gridPositions.slice(0, numberOfBoards)

    return gridPositions
}


function buildPuzzleAreasForBoard(blockSize: number, startRow: number, startCol: number): PuzzleAreas {
    const [blockRows, blockCols] = blockSizeToDimensions(blockSize)

    const blocks: Area[] = []
    for (let r = 0; r < blockCols; r++) {
        for (let c = 0; c < blockRows; c++) {
            blocks.push({
                startRow: startRow + r * blockRows,
                startCol: startCol + c * blockCols,
                endRow: startRow + (r + 1) * blockRows - 1,
                endCol: startCol + (c + 1) * blockCols - 1,
            })
        }
    }

    const rows: Area[] = []
    for (let r = 0; r < blockRows * blockCols; r++) {
        rows.push({
            startRow: startRow + r,
            startCol: startCol,
            endRow: startRow + r,
            endCol: startCol + blockRows * blockCols - 1,
        })
    }

    const cols: Area[] = []
    for (let c = 0; c < blockRows * blockCols; c++) {
        cols.push({
            startRow: startRow,
            startCol: startCol + c,
            endRow: startRow + blockRows * blockCols - 1,
            endCol: startCol + c,
        })
    }

    return {
        boards: [{
            startRow: startRow,
            startCol: startCol,
            endRow: startRow + blockRows * blockCols - 1,
            endCol: startCol + blockRows * blockCols - 1,
        }],
        blocks: blocks,
        rows: rows,
        cols: cols,
    }
}


function joinPuzzleAreas(puzzleAreasList: PuzzleAreas[]): PuzzleAreas {
    const boards: Map<number, Area> = new Map()
    const blocks: Map<number, Area> = new Map()
    const rows: Map<number, Area> = new Map()
    const cols: Map<number, Area> = new Map()

    for (const puzzleAreas of puzzleAreasList) {
        for (const board of puzzleAreas.boards) {
            const key = getCellIndex(board.startRow, board.startCol)
            boards.set(key, board)
        }
        for (const block of puzzleAreas.blocks) {
            const key = getCellIndex(block.startRow, block.startCol)
            blocks.set(key, block)
        }
        for (const row of puzzleAreas.rows) {
            const key = getCellIndex(row.startRow, row.startCol)
            rows.set(key, row)
        }
        for (const col of puzzleAreas.cols) {
            const key = getCellIndex(col.startRow, col.startCol)
            cols.set(key, col)
        }
    }

    return {
        boards: Array.from(boards.values()),
        blocks: Array.from(blocks.values()),
        rows: Array.from(rows.values()),
        cols: Array.from(cols.values()),
    }
}


function buildCellAreaIndicesMap(areas: Area[]): CellIndex[][][] {
    const map: CellIndex[][][] = Array.from({ length: totalArraySize }, () => [])

    for (const area of areas) {
        const cellIndices: CellIndex[] = getCellIndicesInArea(area)
        for (const cellIndex of cellIndices) {
            map[cellIndex]!.push(cellIndices)
        }
    }

    return map
}


function getCellsInArea(area: Area): Cell[] {
    const cells: Cell[] = []
    for (let r = area.startRow; r <= area.endRow; r++) {
        for (let c = area.startCol; c <= area.endCol; c++) {
            cells.push([r, c])
        }
    }

    return cells
}


function getCellIndicesInArea(area: Area): CellIndex[] {
    const cellIndices: CellIndex[] = []
    for (let r = area.startRow; r <= area.endRow; r++) {
        for (let c = area.startCol; c <= area.endCol; c++) {
            const cellIndex: CellIndex = getCellIndex(r, c)
            cellIndices.push(cellIndex)
        }
    }

    return cellIndices
}


function buildPeerMap(cells: Set<Cell>, cellAreaIndicesMap: CellIndex[][][]): PeerMap {
    const peerMap: PeerMap = Array.from({ length: totalArraySize }, () => [])

    for (const [row, col] of cells) {
        const cellIndex: CellIndex = getCellIndex(row, col)
        const areas: CellIndex[][] = cellAreaIndicesMap[cellIndex]!
        const peerSet: Set<number> = new Set()

        for (const areaIndices of areas) {
            for (const areaIndex of areaIndices) {
                if (areaIndex !== cellIndex) {
                    peerSet.add(areaIndex)
                }
            }
        }

        peerMap[cellIndex] = Array.from(peerSet)
    }

    return peerMap
}


function buildClusters(positions: Cell[], rng: () => number): Cell[][] {
    // Placeholder for cluster building logic
    return positions.map(pos => [pos])
}


const locationReenableOrder = ['boards', 'blocks', 'columns', 'rows']

const progressionDensityCaps: Record<string, number> = {
    fixed: 0.8,
    shuffled: 0.6,
}


function resolveDisabledLocations(
    requested: Set<string>,
    locationCounts: Record<string, number>,
    progressionItemCount: number,
    cap: number,
): Set<string> {
    const effective = new Set([...requested].filter(type => type in locationCounts))

    const enabledLocations = () =>
        Object.entries(locationCounts).reduce(
            (sum, [type, count]) => effective.has(type) ? sum : sum + count,
            0,
        )

    // A board is the highest-sphere location (the whole board must be solved to check it), so
    // boards alone are terrible progression seeds. Require at least one non-board type enabled.
    const hasSeedType = () =>
        Object.keys(locationCounts).some(type => type !== 'boards' && !effective.has(type))

    for (const type of locationReenableOrder) {
        if (hasSeedType() && progressionItemCount <= cap * enabledLocations()) {
            break
        }
        effective.delete(type)
    }

    return effective
}


function buildUnlocks(
    args: GenerateLocalArgs,
    allBlocks: Area[],
    clusters: Cell[][],
    rng: () => number,
): UnlocksData {
    const unlockMap: Map<number, number> = new Map()
    const remainingBlocks: Map<number, Cell> = new Map()
    const duplicateBlocks: Cell[] = []
    const solvableLocations: Map<number, UnlockLocation> = new Map()
    const lockedClusters: Map<number, UnlockMapCluster> = new Map()
    const clusterOrder: UnlockMapCluster[] = []
    const startingBoardBlockIds: number[] = []

    const totalBlocks = allBlocks.length
    const boards = clusters.reduce((sum, cluster) => sum + cluster.length, 0)
    const bundleSize = Math.max(1, Math.min(args.bundleSize, args.blockSize))
    const initialUnlockCount = Math.min(totalBlocks, args.blockSize + args.additionalStartingBlocks)
    const progressionBlocks = totalBlocks - initialUnlockCount
    const numBundles = progressionBlocks > 0 ? Math.ceil(progressionBlocks / bundleSize) : 0
    const duplicates = Math.floor(args.duplicateProgression * numBundles / 100)
    const locationCounts: Record<string, number> = {
        blocks: totalBlocks,
        boards: boards,
        rows: boards * args.blockSize,
        columns: boards * args.blockSize,
    }
    const disabledLocations = resolveDisabledLocations(
        new Set(args.disabledLocations),
        locationCounts,
        numBundles + duplicates,
        progressionDensityCaps[args.progression] ?? 1.0,
    )

    for (const block of allBlocks) {
        const key = getCellIndex(block.startRow, block.startCol)
        remainingBlocks.set(key, [block.startRow, block.startCol])
    }

    for (let i = 0; i < clusters.length; i++) {
        const cluster = clusters[i]!
        const unlockMapCluster: UnlockMapCluster = {
            id: i,
            blocks: new Map<number, Cell>(),
            locations: new Map<number, UnlockLocation>(),
            weight: 0,
        }
        lockedClusters.set(i, unlockMapCluster)

        for (const [startRow, startCol] of cluster) {
            let boardAreas = buildPuzzleAreasForBoard(args.blockSize, startRow, startCol)

            for (const block of boardAreas.blocks) {
                const blockKey = getCellIndex(block.startRow, block.startCol)
                unlockMapCluster.blocks.set(blockKey, [block.startRow, block.startCol])
                if (!disabledLocations.has('blocks')) {
                    const blockId = cellToBlockId(block.startRow, block.startCol)
                    unlockMapCluster.locations.set(blockId, { id: blockId, weight: 1 })
                }
            }

            if (!disabledLocations.has('rows')) {
                for (const row of boardAreas.rows) {
                    const rowId = cellToRowId(row.startRow, row.startCol)
                    unlockMapCluster.locations.set(rowId, { id: rowId, weight: 1 })
                }
            }

            if (!disabledLocations.has('columns')) {
                for (const col of boardAreas.cols) {
                    const colId = cellToColId(col.startRow, col.startCol)
                    unlockMapCluster.locations.set(colId, { id: colId, weight: 1 })
                }
            }

            if (!disabledLocations.has('boards')) {
                const boardId = cellToBoardId(startRow, startCol)
                unlockMapCluster.locations.set(boardId, { id: boardId, weight: 1 })
            }

            if (startRow === 1 && startCol === 1) {
                lockedClusters.delete(i)
                clusterOrder.push(unlockMapCluster)

                for (const location of unlockMapCluster.locations.values()) {
                    solvableLocations.set(location.id, location)
                }
                for (const blockKey of unlockMapCluster.blocks.keys()) {
                    remainingBlocks.delete(blockKey)
                }
                for (const [row, col] of unlockMapCluster.blocks.values()) {
                    startingBoardBlockIds.push(cellToBlockId(row, col))
                }
            }
        }
    }

    for (const block of remainingBlocks.values()) {
        duplicateBlocks.push(block)
    }

    let sphere = 1

    while (lockedClusters.size > 0) {
        sphere += 1

        for (const cluster of lockedClusters.values()) {
            const remaining = intersectMaps(cluster.blocks, remainingBlocks).size
            cluster.weight = args.blockSize - remaining + 1
        }

        const lockedClustersArray = Array.from(lockedClusters.values())
        const targetCluster = pickWeighted(lockedClustersArray, rng)
        const targetBlocks = intersectMaps(targetCluster.blocks, remainingBlocks)

        for (const [blockKey, [row, col]] of targetBlocks.entries()) {
            const solvableLocationsArray = Array.from(solvableLocations.values())
            const location = pickWeighted(solvableLocationsArray, rng)
            unlockMap.set(location.id, cellToBlockId(row, col))
            remainingBlocks.delete(blockKey)
            solvableLocations.delete(location.id)
        }

        for (const location of targetCluster.locations.values()) {
            if (unlockMap.has(location.id)) {
                continue
            }
            location.weight = Math.floor(Math.pow(sphere, 1.5))
            solvableLocations.set(location.id, location)
        }

        lockedClusters.delete(targetCluster.id)
        clusterOrder.push(targetCluster)
    }

    const blockUnlockOrder: number[] = []
    const emittedLocations: Set<number> = new Set()

    for (const cluster of clusterOrder) {
        const toAdd: number[] = []

        for (const location of cluster.locations.values()) {
            if (!unlockMap.has(location.id) || emittedLocations.has(location.id)) {
                continue
            }

            emittedLocations.add(location.id)
            const id = unlockMap.get(location.id)!
            toAdd.push(id)
        }

        shuffleArray(toAdd, rng)
        blockUnlockOrder.push(...toAdd)
    }
    blockUnlockOrder.unshift(...startingBoardBlockIds)

    const blockIdToLocation = new Map<number, number>()
    for (const [locationId, blockId] of unlockMap.entries()) {
        blockIdToLocation.set(blockId, locationId)
    }

    // Free additional starting blocks.
    const additionalStartingBlockIds = new Set(blockUnlockOrder.slice(args.blockSize, initialUnlockCount))
    for (const blockId of additionalStartingBlockIds) {
        const locationId = blockIdToLocation.get(blockId)
        if (locationId !== undefined) {
            unlockMap.delete(locationId)
            solvableLocations.set(locationId, { id: locationId, weight: 1 })
        }
    }

    const usesBundleItems = bundleSize > 1 && args.progression === 'shuffled'
    const bundles: Cell[][] = []

    if (bundleSize > 1) {
        // Base progression currently holds one block per location. Group the blocks into bundles
        // following the unlock order, keep one "leader" location per bundle as the progression
        // item, and free the rest so they become filler.

        const keptLocations = new Set<number>()

        for (let start = initialUnlockCount; start < blockUnlockOrder.length; start += bundleSize) {
            const bundleIndex = bundles.length
            const chunk = blockUnlockOrder.slice(start, start + bundleSize)
            bundles.push(chunk.map(cellFromBlockId))

            const leaderLocation = blockIdToLocation.get(chunk[0]!)!
            keptLocations.add(leaderLocation)

            if (usesBundleItems) {
                unlockMap.set(leaderLocation, blockBundleId(bundleIndex))
            }
        }

        for (const locationId of Array.from(unlockMap.keys())) {
            if (!keptLocations.has(locationId)) {
                unlockMap.delete(locationId)
                solvableLocations.set(locationId, { id: locationId, weight: 1 })
            }
        }
    }

    if (args.duplicateProgression > 0) {
        const duplicateItems: number[] = bundleSize > 1
            ? (usesBundleItems
                ? bundles.map((_bundle, index) => blockBundleId(index))
                : bundles.map(() => progressiveBlockId))
            : duplicateBlocks
                .filter(([row, col]) => !additionalStartingBlockIds.has(cellToBlockId(row, col)))
                .map(([row, col]) => cellToBlockId(row, col))

        shuffleArray(duplicateItems, rng)
        const toDuplicate = Math.floor(args.duplicateProgression * duplicateItems.length / 100.0)
        duplicateItems.length = toDuplicate

        const solvableLocationsArray = Array.from(solvableLocations.values())
        shuffleArray(solvableLocationsArray, rng)

        for (const location of solvableLocationsArray) {
            if (duplicateItems.length === 0) {
                break
            }

            if (unlockMap.has(location.id)) {
                continue
            }

            unlockMap.set(location.id, duplicateItems.pop()!)
            solvableLocations.delete(location.id)
        }
    }

    if (args.progression === 'fixed') {
        for (const locationId of unlockMap.keys()) {
            unlockMap.set(locationId, progressiveBlockId)
        }
    }

    addFillers(args, unlockMap, solvableLocations, rng)

    return [
        blockUnlockOrder,
        unlockMap,
        usesBundleItems ? bundles : [],
        [...disabledLocations].sort(),
        initialUnlockCount,
    ]
}


function addFillers(
    args: GenerateLocalArgs,
    unlockMap: Map<number, number>,
    solvableLocations: Map<number, UnlockLocation>,
    rng: () => number,
) {
    const ratios = new Map<number, number>()

    ratios.set(removeRandomCandidateId, args.removeRandomCandidateRatio)
    ratios.set(solveRandomCellId, args.solveRandomCellRatio)
    ratios.set(solveSelectedCellId, args.solveSelectedCellRatio)
    ratios.set(emojiTrapId, args.emojiTrapRatio)
    ratios.set(discoTrapId, args.discoTrapRatio)
    ratios.set(tunnelVisionTrapId, args.tunnelVisionTrapRatio)

    const fillerCounts = new Map<number, number>()

    for (const [id, ratio] of ratios.entries()) {
        fillerCounts.set(id, Math.ceil(args.numberOfBoards * (ratio / 100.0)))
    }

    const initialTotal = Array.from(fillerCounts.values()).reduce((sum, count) => sum + count, 0)
    const targetTotal = solvableLocations.size

    if (initialTotal > targetTotal) {
        const scale = targetTotal / initialTotal
        for (const [id, count] of fillerCounts.entries()) {
            fillerCounts.set(id, Math.floor(count * scale))
        }

        const totalAfterScaling = Array.from(fillerCounts.values()).reduce((sum, count) => sum + count, 0)
        const toAdd = targetTotal - totalAfterScaling

        for (let i = 0; i < toAdd; i++) {
            const bestKey = Array.from(fillerCounts.keys()).reduce((a, b) => {
                const ratioA = ratios.get(a)! - (fillerCounts.get(a)! * 100.0 / args.numberOfBoards)
                const ratioB = ratios.get(b)! - (fillerCounts.get(b)! * 100.0 / args.numberOfBoards)
                return ratioA > ratioB ? a : b
            })
            fillerCounts.set(bestKey, fillerCounts.get(bestKey)! + 1)
        }
    }

    const fillers: number[] = []

    for (const [id, count] of fillerCounts.entries()) {
        for (let i = 0; i < count; i++) {
            fillers.push(id)
        }
    }

    while (fillers.length < solvableLocations.size) {
        fillers.push(nothingId)
    }

    shuffleArray(fillers, rng)

    for (const location of solvableLocations.values()) {
        if (unlockMap.has(location.id)) {
            continue
        }
        if (fillers.length === 0) {
            break
        }
        const id = fillers.pop()
        unlockMap.set(location.id, id!)
    }
}


function pickWeighted<T extends Weighted>(items: T[], rng: () => number): T {
    const totalWeight = items.reduce((sum, item) => sum + item.weight, 0)
    let r = rng() * totalWeight
    for (const item of items) {
        if (r < item.weight) {
            return item
        }
        r -= item.weight
    }

    return items[items.length - 1]!
}


function randomSample<K, V>(items: Map<K, V>, sampleSize: number, rng: () => number): Map<K, V> {
    const itemArray = Array.from(items.entries())

    for (let i = 0; i < sampleSize; i++) {
        const j = i + Math.floor(rng() * (itemArray.length - i))
        ;[itemArray[i], itemArray[j]] = [itemArray[j]!, itemArray[i]!]
    }

    const sampledItems = new Map<K, V>()
    for (let i = 0; i < sampleSize; i++) {
        const [key, value] = itemArray[i]!
        sampledItems.set(key, value)
    }

    return sampledItems
}


export function generate(boardState: BoardGenerationState): BoardGenerationState {
    let cluster: Cell[]

    switch (boardState.type) {
        case 'PlacingNumbers':
            if (boardState.state.remainingClusters.length == 0) {
                return {
                    type: 'Failed',
                    reason: 'No remaining clusters to place numbers in',
                }
            }

            cluster = boardState.state.remainingClusters.shift()!
            const currentSolution = new Int32Array(boardState.state.solution)

            try {
                placeNumbersInCluster(cluster, boardState.state)

                boardState.state.solutionHistory.push({
                    solution: currentSolution,
                    cluster: cluster,
                })

            } catch (e) {
                if (boardState.state.solutionHistory.length == 0) {
                    if (e instanceof BacktrackLimitError
                        && boardState.state.firstClusterRetries < maxFirstClusterRetries
                    ) {
                        boardState.state.firstClusterRetries++
                        boardState.state.remainingClusters.unshift(cluster)

                        return {
                            type: 'PlacingNumbers',
                            state: boardState.state,
                        }
                    }

                    return {
                        type: 'Failed',
                        reason: e instanceof Error ? e.message : 'Unknown error',
                    }
                }

                const previousSolution = boardState.state.solutionHistory.pop()!
                boardState.state.solution.set(previousSolution.solution)
                boardState.state.remainingClusters.unshift(cluster)
                boardState.state.remainingClusters.unshift(previousSolution.cluster)

                return {
                    type: 'PlacingNumbers',
                    state: boardState.state,
                }
            }

            if (boardState.state.remainingClusters.length == 0) {
                boardState.state.givens = boardState.state.solution.slice()
                boardState.state.remainingClusters = boardState.state.allClusters.slice()
                boardState.state.solutionHistory = []

                return {
                    type: 'RemovingGivens',
                    state: boardState.state,
                }
            } else {
                return {
                    type: 'PlacingNumbers',
                    state: boardState.state,
                }
            }

        case 'RemovingGivens':
            if (boardState.state.remainingClusters.length == 0) {
                return {
                    type: 'Failed',
                    reason: 'No remaining clusters to remove givens from',
                }
            }

            cluster = boardState.state.remainingClusters.shift()!

            removeGivenNumbers(cluster, boardState.state)

            if (boardState.state.remainingClusters.length == 0) {
                return clusterStateToCompleted(boardState.state)
            } else {
                return {
                    type: 'RemovingGivens',
                    state: boardState.state,
                }
            }

        case 'Completed':
            return boardState

        case 'Failed':
            return boardState
    }
}


function placeNumbersInCluster(cluster: Cell[], state: ClusterGenerationState): void {
    const possibilitiesMap: PossibilitiesMap = createPossibilitiesMap(
        state.blockSize,
        state.peerMap,
        state.allCellIndices,
        state.solution
    )

    const clusterCellIndices: Set<CellIndex> = getClusterCellIndices(state.blockSize, cluster)

    const clusterAreasList: PuzzleAreas[] = []
    for (const [startRow, startCol] of cluster) {
        clusterAreasList.push(buildPuzzleAreasForBoard(state.blockSize, startRow, startCol))
    }
    const clusterPuzzleAreas: PuzzleAreas = joinPuzzleAreas(clusterAreasList)
    const clusterAreaIndices: CellIndex[][] = []
    for (const area of [...clusterPuzzleAreas.blocks, ...clusterPuzzleAreas.rows, ...clusterPuzzleAreas.cols]) {
        clusterAreaIndices.push(getCellIndicesInArea(area))
    }

    const counter = { count: 0 }
    const result: boolean = solveWithBacktracking(
        state.solution,
        possibilitiesMap,
        clusterCellIndices,
        clusterAreaIndices,
        state,
        counter
    )

    if (!result) {
        if (counter.count >= backtrackLimit) {
            throw new BacktrackLimitError()
        }
        throw new Error('Failed to place numbers in cluster')
    }
}


function createPossibilitiesMap(
    blockSize: number,
    peerMap: PeerMap,
    cellIndices: Set<CellIndex>,
    solution: Int32Array,
): PossibilitiesMap {
    const possibilitiesMap: PossibilitiesMap = new Int32Array(totalArraySize)

    for (const cellIndex of cellIndices) {
        possibilitiesMap[cellIndex] = (1 << blockSize) - 1
    }

    for (const cellIndex of cellIndices) {
        propagateSolution(possibilitiesMap, solution, peerMap, cellIndex)
    }

    return possibilitiesMap
}


function propagateSolution(
    possibilitiesMap: PossibilitiesMap,
    solution: Int32Array,
    peerMap: PeerMap,
    cellIndex: CellIndex
): void {
    const number = solution[cellIndex]!

    if (number === 0) {
        return
    }

    const peers: Peers = peerMap[cellIndex]!

    const changes: number[] | null = propagatePossibilities(peers, number, possibilitiesMap)

    if (changes === null) {
        throw new Error('Contradiction encountered during propagation')
    }
}


function propagatePossibilities(
    peers: number[],
    number: number,
    possibilitiesMap: PossibilitiesMap,
): number[] | null {
    const changes: number[] = []
    const removeMask = ~(1 << (number - 1))

    for (const peerIndex of peers) {
        const oldVal = possibilitiesMap[peerIndex]!

        if ((oldVal & ~removeMask) !== 0) {
            const newVal = oldVal & removeMask

            if (newVal === 0) {
                revertPossibilities(changes, number, possibilitiesMap)

                return null
            }

            possibilitiesMap[peerIndex] = newVal
            changes.push(peerIndex)
        }
    }

    return changes
}


function revertPossibilities(
    changes: number[],
    number: number,
    possibilitiesMap: PossibilitiesMap,
): void {
    const addMask = 1 << (number - 1)

    for (const peerIndex of changes) {
        possibilitiesMap[peerIndex] = possibilitiesMap[peerIndex]! | addMask
    }
}


function propagateChained(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    peerMap: PeerMap,
    cellIndex: CellIndex,
    number: number,
    clusterCellIndices: Set<CellIndex>,
    clusterAreaIndices: CellIndex[][],
    blockSize: number,
): PropagationChanges | null {
    const changes: PropagationChanges = { possibilities: [], solution: [] }
    const queue: [CellIndex, number][] = [[cellIndex, number]]
    let failed = false
    let foundHiddenSingle = false

    outer: do {
        foundHiddenSingle = false

        while (queue.length > 0) {
            const [idx, num] = queue.pop()!
            const bitMask = 1 << (num - 1)
            const removeMask = ~bitMask

            for (const peerIdx of peerMap[idx]!) {
                const oldVal = possibilitiesMap[peerIdx]!

                if ((oldVal & bitMask) === 0) {
                    continue
                }

                const newVal = oldVal & removeMask

                if (newVal === 0) {
                    failed = true

                    break outer
                }

                changes.possibilities.push([peerIdx, oldVal])
                possibilitiesMap[peerIdx] = newVal

                if (solution[peerIdx] === 0
                    && clusterCellIndices.has(peerIdx)
                    && countSetBits(newVal) === 1
                ) {
                    const forcedNum = numberFromBits(newVal)
                    solution[peerIdx] = forcedNum
                    changes.solution.push(peerIdx)
                    queue.push([peerIdx, forcedNum])
                }
            }
        }

        for (const areaIndices of clusterAreaIndices) {
            for (let num = 1; num <= blockSize; num++) {
                const bitMask = 1 << (num - 1)
                let count = 0
                let forcedIdx: CellIndex = -1

                for (const idx of areaIndices) {
                    if (solution[idx] !== 0) {
                        continue
                    }
                    if ((possibilitiesMap[idx]! & bitMask) !== 0) {
                        count++
                        if (count > 1) {
                            break
                        }
                        forcedIdx = idx
                    }
                }

                if (count === 0) {
                    if (!areaIndices.some(idx => solution[idx] === num)) {
                        failed = true

                        break outer
                    }

                    continue
                }

                if (count !== 1) {
                    continue
                }

                if (solution[forcedIdx] !== 0) {
                    if (solution[forcedIdx] !== num) {
                        failed = true

                        break outer
                    }

                    continue
                }

                const oldVal = possibilitiesMap[forcedIdx]!
                if (oldVal !== bitMask) {
                    changes.possibilities.push([forcedIdx, oldVal])
                    possibilitiesMap[forcedIdx] = bitMask
                }

                solution[forcedIdx] = num
                changes.solution.push(forcedIdx)
                queue.push([forcedIdx, num])
                foundHiddenSingle = true
            }
        }
    } while (foundHiddenSingle)

    if (failed) {
        for (const index of changes.solution) {
            solution[index] = 0
        }
        for (let i = changes.possibilities.length - 1; i >= 0; i--) {
            const [changedCell, oldVal] = changes.possibilities[i]!
            possibilitiesMap[changedCell] = oldVal
        }

        return null
    }

    return changes
}


function getClusterCellIndices(blockSize: number, cluster: Cell[]): Set<CellIndex> {
    const clusterCellIndices: Set<CellIndex> = new Set()

    for (const [startRow, startCol] of cluster) {
        for (let r = 0; r < blockSize; r++) {
            for (let c = 0; c < blockSize; c++) {
                const cellIndex: CellIndex = getCellIndex(startRow + r, startCol + c)
                clusterCellIndices.add(cellIndex)
            }
        }
    }

    return clusterCellIndices
}


function solveWithBacktracking(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    clusterCellIndices: Set<CellIndex>,
    clusterAreaIndices: CellIndex[][],
    state: ClusterGenerationState,
    counter: { count: number }
): boolean {
    if (counter.count >= backtrackLimit) {
        return false
    }

    const candidateCells: CellIndex[] = []

    for (const cellIndex of clusterCellIndices) {
        if (solution[cellIndex]! === 0) {
            candidateCells.push(cellIndex)
        }
    }

    const bestCell: CellIndex | null = findBestCell(candidateCells, possibilitiesMap)

    if (bestCell === null) {
        return true
    }

    const bestCellPossibilities: number = possibilitiesMap[bestCell]!
    const possibleNumbers: number[] = numbersFromBits(bestCellPossibilities)

    shuffleArray(possibleNumbers, state.rng)

    for (const number of possibleNumbers) {
        solution[bestCell] = number

        const changes = propagateChained(
            solution,
            possibilitiesMap,
            state.peerMap,
            bestCell,
            number,
            clusterCellIndices,
            clusterAreaIndices,
            state.blockSize,
        )

        if (changes === null) {
            solution[bestCell] = 0

            continue
        }

        const result: boolean = solveWithBacktracking(
            solution,
            possibilitiesMap,
            clusterCellIndices,
            clusterAreaIndices,
            state,
            counter
        )

        if (result) {
            return true
        }

        counter.count++

        for (const idx of changes.solution) {
            solution[idx] = 0
        }
        for (let i = changes.possibilities.length - 1; i >= 0; i--) {
            const [changedCell, oldVal] = changes.possibilities[i]!
            possibilitiesMap[changedCell] = oldVal
        }
        solution[bestCell] = 0
    }

    return false
}


function findBestCell(candidateCells: CellIndex[], possibilitiesMap: PossibilitiesMap): CellIndex | null {
    let bestCell: CellIndex | null = null
    let bestCount: number = Infinity

    for (const cellIndex of candidateCells) {
        const possibilities = possibilitiesMap[cellIndex]!
        const count = countSetBits(possibilities)

        if (count < bestCount) {
            bestCount = count
            bestCell = cellIndex
        }
    }

    return bestCell
}


function removeGivenNumbers(cluster: Cell[], state: ClusterGenerationState): void {
    const clusterCellIndices: Set<CellIndex> = getClusterCellIndices(state.blockSize, cluster)

    const cellsToRemoveFrom: Set<CellIndex> = intersectSets(
        clusterCellIndices,
        state.cellIndicesToRemoveGivensFrom
    )
    state.cellIndicesToRemoveGivensFrom = diffSets(
        state.cellIndicesToRemoveGivensFrom,
        cellsToRemoveFrom
    )

    const indicesToRemove: number[] = []
    for (const cellIndex of cellsToRemoveFrom) {
        if (state.givens[cellIndex]! !== 0) {
            indicesToRemove.push(cellIndex)
        }
    }

    shuffleArray(indicesToRemove, state.rng)

    const originalIndicesToRemove = [...indicesToRemove]

    const solutionBuffer: Int32Array = new Int32Array(totalArraySize)

    const clusterAreasList: PuzzleAreas[] = []
    for (const [row, col] of cluster) {
        clusterAreasList.push(buildPuzzleAreasForBoard(state.blockSize, row, col))
    }
    const clusterPuzzleAreas: PuzzleAreas = joinPuzzleAreas(clusterAreasList)
    const clusterAreaIndices: CellIndex[][] = []
    const clusterBlockIndices: CellIndex[][] = []
    const clusterLineIndices: CellIndex[][] = []

    for (const area of [...clusterPuzzleAreas.blocks, ...clusterPuzzleAreas.rows, ...clusterPuzzleAreas.cols]) {
        clusterAreaIndices.push(getCellIndicesInArea(area))
    }
    for (const area of clusterPuzzleAreas.blocks) {
        clusterBlockIndices.push(getCellIndicesInArea(area))
    }
    for (const area of [...clusterPuzzleAreas.rows, ...clusterPuzzleAreas.cols]) {
        clusterLineIndices.push(getCellIndicesInArea(area))
    }

    // Restore givens until we reach a solvable state (might be unsolvable due to overlapping clusters).
    while (true) {
        solutionBuffer.set(state.givens)

        const possibilitiesMap: PossibilitiesMap = createPossibilitiesMap(
            state.blockSize,
            state.peerMap,
            clusterCellIndices,
            solutionBuffer
        )

        const isSolvable: boolean = solveWithLogic(
            solutionBuffer,
            possibilitiesMap,
            clusterCellIndices,
            clusterAreaIndices,
            clusterBlockIndices,
            clusterLineIndices,
            state
        )

        if (isSolvable) {
            break
        }

        const emptyIndices: number[] = []
        for (const cellIndex of clusterCellIndices) {
            if (state.givens[cellIndex]! === 0) {
                emptyIndices.push(cellIndex)
            }
        }

        const restoreIndex = findBestCell(emptyIndices, possibilitiesMap)!
        state.givens[restoreIndex] = state.solution[restoreIndex]!
    }

    let retryCount = 0

    while (true) {
        // Remove as many givens as possible while keeping the cluster solvable.
        for (const cellIndex of indicesToRemove) {
            const originalValue: number = state.solution[cellIndex]!
            state.givens[cellIndex] = 0
            solutionBuffer.set(state.givens)

            const possibilitiesMap: PossibilitiesMap = createPossibilitiesMap(
                state.blockSize,
                state.peerMap,
                clusterCellIndices,
                solutionBuffer
            )

            const isSolvable: boolean = solveWithLogic(
                solutionBuffer,
                possibilitiesMap,
                clusterCellIndices,
                clusterAreaIndices,
                clusterBlockIndices,
                clusterLineIndices,
                state
            )

            if (!isSolvable) {
                state.givens[cellIndex] = originalValue
            }
        }

        // Retry if the puzzle can be solved without the hardest techniques.
        const maxRetries = 10
        const lowerTechniques = techniquesBelowTopTiers(state.techniques, retryCount < (maxRetries / 2) ? 1 : 2)

        if (retryCount >= maxRetries || lowerTechniques === null) {
            break
        }

        solutionBuffer.set(state.givens)
        const possibilitiesMap: PossibilitiesMap = createPossibilitiesMap(
            state.blockSize,
            state.peerMap,
            clusterCellIndices,
            solutionBuffer
        )

        const isSolvableBelow: boolean = solveWithLogic(
            solutionBuffer,
            possibilitiesMap,
            clusterCellIndices,
            clusterAreaIndices,
            clusterBlockIndices,
            clusterLineIndices,
            state,
            lowerTechniques
        )

        if (!isSolvableBelow) {
            break
        }

        retryCount++
        for (const cellIndex of originalIndicesToRemove) {
            state.givens[cellIndex] = state.solution[cellIndex]!
        }
        indicesToRemove.length = 0
        indicesToRemove.push(...originalIndicesToRemove)
        shuffleArray(indicesToRemove, state.rng)
    }
}


function resolveTechniques(difficulty: number, customTechniques: string[]): Set<Technique> {
    const techniques = new Set<Technique>()

    for (const [technique, tier] of Object.entries(techniqueTiers) as [Technique, number][]) {
        if (difficulty === customDifficulty) {
            if (customTechniques.includes(technique)) {
                techniques.add(technique)
            }
        } else if (tier <= difficulty) {
            techniques.add(technique)
        }
    }

    return techniques
}


function techniquesBelowTopTiers(techniques: Set<Technique>, tiersToRemove: number): Set<Technique> | null {
    const tiers = [...new Set([...techniques].map(technique => techniqueTiers[technique]))]
    tiers.sort((a, b) => b - a)

    if (tiersToRemove > tiers.length) {
        return null
    }

    const removedTiers = new Set(tiers.slice(0, tiersToRemove))

    return new Set([...techniques].filter(technique => !removedTiers.has(techniqueTiers[technique])))
}


function solveWithLogic(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    cellIndices: Set<CellIndex>,
    areaIndices: CellIndex[][],
    blockIndices: CellIndex[][],
    lineIndices: CellIndex[][],
    state: ClusterGenerationState,
    techniques: Set<Technique> = state.techniques,
): boolean {
    let madeProgress: boolean = true

    const functionsToApply = [
        () => applyNakedSingles(solution, possibilitiesMap, cellIndices, state),
        () => applyHiddenSingles(solution, possibilitiesMap, cellIndices, areaIndices, state),
    ]

    const techniqueFunctions: [Technique, () => boolean][] = [
        ['pointing_pairs', () => applyPointingPairs(solution, possibilitiesMap, blockIndices, state)],
        ['box_line_reduction', () => applyBoxLineReduction(solution, possibilitiesMap, lineIndices, state)],
        ['naked_pairs', () => applyNakedPairs(solution, possibilitiesMap, areaIndices)],
        ['naked_triples', () => applyNakedTriples(solution, possibilitiesMap, areaIndices)],
        ['hidden_pairs', () => applyHiddenPairs(solution, possibilitiesMap, areaIndices, state)],
        ['hidden_triples', () => applyHiddenTriples(solution, possibilitiesMap, areaIndices, state)],
        ['x_wing', () => applyXWing(solution, possibilitiesMap, state, cellIndices)],
        ['swordfish', () => applySwordfish(solution, possibilitiesMap, state, cellIndices)],
        ['y_wing', () => applyYWing(solution, possibilitiesMap, state, cellIndices)],
    ]

    for (const [technique, fun] of techniqueFunctions) {
        if (techniques.has(technique)) {
            functionsToApply.push(fun)
        }
    }

    while (madeProgress) {
        madeProgress = false

        for (const fun of functionsToApply) {
            if (fun()) {
                madeProgress = true

                break
            }
        }
    }

    let solved: boolean = true
    for (const cellIndex of cellIndices) {
        if (solution[cellIndex]! === 0) {
            solved = false

            break
        }
    }

    return solved
}


function applyNakedSingles(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    cellIndices: Set<CellIndex>,
    state: ClusterGenerationState
): boolean {
    let madeProgress: boolean = false

    for (const cellIndex of cellIndices) {
        if (solution[cellIndex]! !== 0) {
            continue
        }

        const possibilities: number = possibilitiesMap[cellIndex]!
        if (countSetBits(possibilities) !== 1) {
            continue
        }

        const number = numberFromBits(possibilities)
        solution[cellIndex] = number
        propagateSolution(possibilitiesMap, solution, state.peerMap, cellIndex)
        madeProgress = true
    }

    return madeProgress
}


function applyHiddenSingles(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    cellIndices: Set<CellIndex>,
    areaIndices: CellIndex[][],
    state: ClusterGenerationState,
): boolean {
    let madeProgress: boolean = false
    const counts = new Int32Array(state.blockSize + 1)
    const positions = new Int32Array(state.blockSize + 1)

    for (const areaCellIndices of areaIndices) {
        counts.fill(0)

        for (const cellIndex of areaCellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }

            const possibilities: number = possibilitiesMap[cellIndex]!
            for (let num = 1; num <= state.blockSize; num++) {
                if ((possibilities & (1 << (num - 1))) !== 0) {
                    counts[num]! += 1
                    positions[num] = cellIndex
                }
            }
        }

        for (let num = 1; num <= state.blockSize; num++) {
            if (counts[num] === 1) {
                const targetCellIndex: CellIndex = positions[num]!
                if (cellIndices.has(targetCellIndex) && solution[targetCellIndex]! === 0) {
                    solution[targetCellIndex] = num
                    propagateSolution(possibilitiesMap, solution, state.peerMap, targetCellIndex)
                    madeProgress = true
                }
            }
        }
    }

    return madeProgress
}


function applyPointingPairs(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    blocks: CellIndex[][],
    state: ClusterGenerationState,
): boolean {
    let madeProgress: boolean = false
    const positions: number[][] = Array.from({ length: state.blockSize + 1 }, () => [])

    for (const blockIndices of blocks) {
        for (let n = 1; n <= state.blockSize; n++) {
            positions[n]!.length = 0
        }

        for (const cellIndex of blockIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }

            const possibilities: number = possibilitiesMap[cellIndex]!
            for (let n = 1; n <= state.blockSize; n++) {
                if ((possibilities & (1 << (n - 1))) !== 0) {
                    positions[n]!.push(cellIndex)
                }
            }
        }

        for (let n = 1; n <= state.blockSize; n++) {
            const numberCells: CellIndex[] = positions[n]!

            if (numberCells.length < 2) {
                continue
            }

            const firstCellIndex = numberCells[0]!
            const firstRow = Math.floor(firstCellIndex / maxWidth)
            const allSameRow = numberCells.every(cellIndex => Math.floor(cellIndex / maxWidth) === firstRow)

            if (allSameRow) {
                const rows: CellIndex[][] = state.cellRowIndicesMap[firstCellIndex]!
                const removeMask = ~(1 << (n - 1))

                for (const row of rows) {
                    for (const cellIndex of row) {
                        if (numberCells.includes(cellIndex)) {
                            continue
                        }

                        if (solution[cellIndex]! !== 0) {
                            continue
                        }

                        const oldPossibilities = possibilitiesMap[cellIndex]!
                        const newPossibilities = oldPossibilities & removeMask

                        if (newPossibilities !== oldPossibilities) {
                            possibilitiesMap[cellIndex] = newPossibilities
                            madeProgress = true
                        }
                    }
                }
            }

            const firstCol = numberCells[0]! % maxWidth
            const allSameCol = numberCells.every(cellIndex => cellIndex % maxWidth === firstCol)

            if (allSameCol) {
                const cols: CellIndex[][] = state.cellColIndicesMap[firstCellIndex]!
                const removeMask = ~(1 << (n - 1))

                for (const col of cols) {
                    for (const cellIndex of col) {
                        if (numberCells.includes(cellIndex)) {
                            continue
                        }

                        if (solution[cellIndex]! !== 0) {
                            continue
                        }

                        const oldPossibilities = possibilitiesMap[cellIndex]!
                        const newPossibilities = oldPossibilities & removeMask

                        if (newPossibilities !== oldPossibilities) {
                            possibilitiesMap[cellIndex] = newPossibilities
                            madeProgress = true
                        }
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyBoxLineReduction(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    lines: CellIndex[][],
    state: ClusterGenerationState,
): boolean {
    let madeProgress: boolean = false

    const positions: number[][] = Array.from({ length: state.blockSize + 1 }, () => [])

    for (const lineIndices of lines) {
        for (let n = 1; n <= state.blockSize; n++) {
            positions[n]!.length = 0
        }

        for (const cellIndex of lineIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }

            const possibilities: number = possibilitiesMap[cellIndex]!
            for (let n = 1; n <= state.blockSize; n++) {
                if ((possibilities & (1 << (n - 1))) !== 0) {
                    positions[n]!.push(cellIndex)
                }
            }
        }

        for (let n = 1; n <= state.blockSize; n++) {
            const numberCells: CellIndex[] = positions[n]!

            if (numberCells.length < 2) {
                continue
            }

            const firstCellIndex = numberCells[0]!
            let commonBlocks: CellIndex[][] = [...state.cellBlockIndicesMap[firstCellIndex]!]

            for (let i = 1; i < numberCells.length; i++) {
                const cellIndex = numberCells[i]!
                const cellBlocks = state.cellBlockIndicesMap[cellIndex]!

                commonBlocks = commonBlocks.filter(block => cellBlocks.includes(block))

                if (commonBlocks.length === 0) {
                    break
                }
            }

            if (commonBlocks.length === 0) {
                continue
            }

            const removeMask = ~(1 << (n - 1))

            for (const block of commonBlocks) {
                for (const cellIndex of block) {
                    if (numberCells.includes(cellIndex)) {
                        continue
                    }

                    if (solution[cellIndex]! !== 0) {
                        continue
                    }

                    const oldPossibilities = possibilitiesMap[cellIndex]!
                    const newPossibilities = oldPossibilities & removeMask

                    if (newPossibilities !== oldPossibilities) {
                        possibilitiesMap[cellIndex] = newPossibilities
                        madeProgress = true
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyNakedPairs(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    areaIndices: CellIndex[][],
): boolean {
    let madeProgress: boolean = false

    for (const areaCellIndices of areaIndices) {
        for (let i = 0; i < areaCellIndices.length; i++) {
            const cellIndexA = areaCellIndices[i]!

            if (solution[cellIndexA]! !== 0) {
                continue
            }

            const possibilitiesA = possibilitiesMap[cellIndexA]!

            if (countSetBits(possibilitiesA) !== 2) {
                continue
            }

            for (let j = i + 1; j < areaCellIndices.length; j++) {
                const cellIndexB = areaCellIndices[j]!

                if (solution[cellIndexB]! !== 0) {
                    continue
                }

                const possibilitiesB = possibilitiesMap[cellIndexB]!

                if (possibilitiesA !== possibilitiesB) {
                    continue
                }

                for (let k = 0; k < areaCellIndices.length; k++) {
                    if (k === i || k === j) {
                        continue
                    }

                    const targetIndex = areaCellIndices[k]!

                    if (solution[targetIndex]! !== 0) {
                        continue
                    }

                    const oldPossibilities = possibilitiesMap[targetIndex]!
                    const newPossibilities = oldPossibilities & ~possibilitiesA

                    if (newPossibilities !== oldPossibilities) {
                        possibilitiesMap[targetIndex] = newPossibilities
                        madeProgress = true
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyNakedTriples(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    areaIndices: CellIndex[][],
): boolean {
    let madeProgress = false

    for (const area of areaIndices) {
        const candidates: { index: number; mask: number }[] = []

        for (const cellIndex of area) {
            if (solution[cellIndex]! !== 0) continue

            const mask = possibilitiesMap[cellIndex]!
            const count = countSetBits(mask)

            if (count >= 2 && count <= 3) {
                candidates.push({ index: cellIndex, mask })
            }
        }

        if (candidates.length < 3) {
            continue
        }

        for (let i = 0; i < candidates.length - 2; i++) {
            for (let j = i + 1; j < candidates.length - 1; j++) {
                for (let k = j + 1; k < candidates.length; k++) {

                    const c1 = candidates[i]!
                    const c2 = candidates[j]!
                    const c3 = candidates[k]!

                    const unionMask = c1.mask | c2.mask | c3.mask

                    if (countSetBits(unionMask) !== 3) {
                        continue
                    }

                    const tripleIndices = [c1.index, c2.index, c3.index]
                    const removeMask = ~unionMask

                    for (const targetIndex of area) {
                        if (tripleIndices.includes(targetIndex)) {
                            continue
                        }

                        if (solution[targetIndex]! !== 0) {
                            continue
                        }

                        const oldPossibilities = possibilitiesMap[targetIndex]!

                        if ((oldPossibilities & unionMask) === 0) {
                            continue
                        }

                        const newPossibilities = oldPossibilities & removeMask

                        if (newPossibilities !== oldPossibilities) {
                            possibilitiesMap[targetIndex] = newPossibilities
                            madeProgress = true
                        }
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyHiddenPairs(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    areaIndices: CellIndex[][],
    state: ClusterGenerationState,
): boolean {
    let madeProgress: boolean = false
    // Index is number, value is array of cell indices where the number can go
    const positions: number[][] = Array.from({ length: state.blockSize + 1 }, () => [])

    for (const areaCellIndices of areaIndices) {
        // Reset positions
        for (let num = 1; num < positions.length; num++) {
            positions[num]!.length = 0
        }

        for (const cellIndex of areaCellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }

            const possibilities: number = possibilitiesMap[cellIndex]!
            for (let num = 1; num < positions.length; num++) {
                if ((possibilities & (1 << (num - 1))) !== 0) {
                    positions[num]!.push(cellIndex)
                }
            }
        }

        for (let numA = 1; numA < positions.length; numA++) {
            const posA = positions[numA]!

            if (posA.length !== 2) {
                continue
            }

            for (let numB = numA + 1; numB < positions.length; numB++) {
                const posB = positions[numB]!

                if (posB.length !== 2
                    || posA[0] !== posB[0]
                    || posA[1] !== posB[1]
                ) {
                    continue
                }

                const keepMask = (1 << (numA - 1)) | (1 << (numB - 1))

                for (const cellIndex of posA) {
                    const oldPossibilities = possibilitiesMap[cellIndex]!
                    const newPossibilities = oldPossibilities & keepMask

                    if (newPossibilities !== oldPossibilities) {
                        possibilitiesMap[cellIndex] = newPossibilities
                        madeProgress = true
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyHiddenTriples(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    areaIndices: CellIndex[][],
    state: ClusterGenerationState,
): boolean {
    let madeProgress = false
    const positions: number[][] = Array.from({ length: state.blockSize + 1 }, () => [])

    for (const area of areaIndices) {
        for (let n = 1; n <= state.blockSize; n++) {
            positions[n]!.length = 0
        }

        for (const cellIndex of area) {
            if (solution[cellIndex]! !== 0) continue

            const possibilities = possibilitiesMap[cellIndex]!
            for (let n = 1; n <= state.blockSize; n++) {
                if ((possibilities & (1 << (n - 1))) !== 0) {
                    positions[n]!.push(cellIndex)
                }
            }
        }

        const candidateNumbers: number[] = []
        for (let n = 1; n <= state.blockSize; n++) {
            const count = positions[n]!.length
            if (count >= 2 && count <= 3) {
                candidateNumbers.push(n)
            }
        }

        if (candidateNumbers.length < 3) {
            continue
        }

        for (let i = 0; i < candidateNumbers.length - 2; i++) {
            for (let j = i + 1; j < candidateNumbers.length - 1; j++) {
                for (let k = j + 1; k < candidateNumbers.length; k++) {

                    const n1 = candidateNumbers[i]!
                    const n2 = candidateNumbers[j]!
                    const n3 = candidateNumbers[k]!

                    const cells1 = positions[n1]!
                    const cells2 = positions[n2]!
                    const cells3 = positions[n3]!

                    const unionCells: number[] = [...cells1]

                    for (const idx of cells2) {
                        if (!unionCells.includes(idx)) {
                            unionCells.push(idx)
                        }
                    }
                    for (const idx of cells3) {
                        if (!unionCells.includes(idx)) {
                            unionCells.push(idx)
                        }
                    }

                    if (unionCells.length !== 3) {
                        continue
                    }

                    const keepMask = (1 << (n1 - 1)) | (1 << (n2 - 1)) | (1 << (n3 - 1))

                    for (const cellIndex of unionCells) {
                        const oldPossibilities = possibilitiesMap[cellIndex]!
                        const newPossibilities = oldPossibilities & keepMask

                        if (newPossibilities !== oldPossibilities) {
                            possibilitiesMap[cellIndex] = newPossibilities
                            madeProgress = true
                        }
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyXWing(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    state: ClusterGenerationState,
    cellIndices: Set<CellIndex>,
): boolean {
    let madeProgress = false

    for (let num = 1; num <= state.blockSize; num++) {
        const bit = 1 << (num - 1)
        const removeMask = ~bit

        const byRow = new Map<number, CellIndex[]>()
        for (const cellIndex of cellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }
            if (!(possibilitiesMap[cellIndex]! & bit)) {
                continue
            }
            const row = Math.floor(cellIndex / maxWidth)
            let rowCells = byRow.get(row)
            if (!rowCells) {
                rowCells = []
                byRow.set(row, rowCells)
            }
            rowCells.push(cellIndex)
        }

        const rowsWithTwoCandidates: [CellIndex, CellIndex][] = []
        for (const [, cells] of byRow) {
            if (cells.length === 2) {
                rowsWithTwoCandidates.push([cells[0]!, cells[1]!])
            }
        }

        for (let i = 0; i < rowsWithTwoCandidates.length; i++) {
            for (let j = i + 1; j < rowsWithTwoCandidates.length; j++) {
                let [row1CellA, row1CellB] = rowsWithTwoCandidates[i]!
                let [row2CellA, row2CellB] = rowsWithTwoCandidates[j]!
                if (row1CellA % maxWidth > row1CellB % maxWidth) {
                    const temp = row1CellA; row1CellA = row1CellB; row1CellB = temp
                }
                if (row2CellA % maxWidth > row2CellB % maxWidth) {
                    const temp = row2CellA; row2CellA = row2CellB; row2CellB = temp
                }
                if (row1CellA % maxWidth !== row2CellA % maxWidth
                    || row1CellB % maxWidth !== row2CellB % maxWidth) {
                    continue
                }

                const xwingCells = new Set([row1CellA, row1CellB, row2CellA, row2CellB])

                for (const [cellInCol1, cellInCol2] of [
                    [row1CellA, row2CellA],
                    [row1CellB, row2CellB],
                ] as [CellIndex, CellIndex][]) {
                    const colLines = state.cellColIndicesMap[cellInCol1]!.filter(
                        line => state.cellColIndicesMap[cellInCol2]!.includes(line)
                    )
                    for (const colLine of colLines) {
                        for (const cellIndex of colLine) {
                            if (xwingCells.has(cellIndex)) {
                                continue
                            }
                            if (solution[cellIndex]! !== 0) {
                                continue
                            }
                            const oldPossibilities = possibilitiesMap[cellIndex]!
                            const newPossibilities = oldPossibilities & removeMask
                            if (newPossibilities !== oldPossibilities) {
                                possibilitiesMap[cellIndex] = newPossibilities
                                madeProgress = true
                            }
                        }
                    }
                }
            }
        }

        const byCol = new Map<number, CellIndex[]>()
        for (const cellIndex of cellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }
            if (!(possibilitiesMap[cellIndex]! & bit)) {
                continue
            }
            const col = cellIndex % maxWidth
            let colCells = byCol.get(col)
            if (!colCells) {
                colCells = []
                byCol.set(col, colCells)
            }
            colCells.push(cellIndex)
        }

        const colsWithTwoCandidates: [CellIndex, CellIndex][] = []
        for (const [, cells] of byCol) {
            if (cells.length === 2) {
                colsWithTwoCandidates.push([cells[0]!, cells[1]!])
            }
        }

        for (let i = 0; i < colsWithTwoCandidates.length; i++) {
            for (let j = i + 1; j < colsWithTwoCandidates.length; j++) {
                let [col1CellA, col1CellB] = colsWithTwoCandidates[i]!
                let [col2CellA, col2CellB] = colsWithTwoCandidates[j]!
                if (Math.floor(col1CellA / maxWidth) > Math.floor(col1CellB / maxWidth)) {
                    const temp = col1CellA; col1CellA = col1CellB; col1CellB = temp
                }
                if (Math.floor(col2CellA / maxWidth) > Math.floor(col2CellB / maxWidth)) {
                    const temp = col2CellA; col2CellA = col2CellB; col2CellB = temp
                }
                if (Math.floor(col1CellA / maxWidth) !== Math.floor(col2CellA / maxWidth)
                    || Math.floor(col1CellB / maxWidth) !== Math.floor(col2CellB / maxWidth)) {
                    continue
                }

                const xwingCells = new Set([col1CellA, col1CellB, col2CellA, col2CellB])

                for (const [cellInRow1, cellInRow2] of [
                    [col1CellA, col2CellA],
                    [col1CellB, col2CellB],
                ] as [CellIndex, CellIndex][]) {
                    const rowLines = state.cellRowIndicesMap[cellInRow1]!.filter(
                        line => state.cellRowIndicesMap[cellInRow2]!.includes(line)
                    )
                    for (const rowLine of rowLines) {
                        for (const cellIndex of rowLine) {
                            if (xwingCells.has(cellIndex)) {
                                continue
                            }
                            if (solution[cellIndex]! !== 0) {
                                continue
                            }
                            const oldPossibilities = possibilitiesMap[cellIndex]!
                            const newPossibilities = oldPossibilities & removeMask
                            if (newPossibilities !== oldPossibilities) {
                                possibilitiesMap[cellIndex] = newPossibilities
                                madeProgress = true
                            }
                        }
                    }
                }
            }
        }
    }

    return madeProgress
}


function applySwordfish(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    state: ClusterGenerationState,
    cellIndices: Set<CellIndex>,
): boolean {
    let madeProgress = false

    for (let num = 1; num <= state.blockSize; num++) {
        const bit = 1 << (num - 1)
        const removeMask = ~bit

        const byRow = new Map<number, CellIndex[]>()
        for (const cellIndex of cellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }
            if (!(possibilitiesMap[cellIndex]! & bit)) {
                continue
            }
            const row = Math.floor(cellIndex / maxWidth)
            let rowCells = byRow.get(row)
            if (!rowCells) {
                rowCells = []
                byRow.set(row, rowCells)
            }
            rowCells.push(cellIndex)
        }

        const candidateRows: CellIndex[][] = []
        for (const [, cells] of byRow) {
            if (cells.length >= 2 && cells.length <= 3) {
                candidateRows.push(cells)
            }
        }

        for (let i = 0; i < candidateRows.length - 2; i++) {
            for (let j = i + 1; j < candidateRows.length - 1; j++) {
                for (let k = j + 1; k < candidateRows.length; k++) {
                    const rowTriple = [candidateRows[i]!, candidateRows[j]!, candidateRows[k]!]

                    const colSet = new Set<number>()
                    for (const row of rowTriple) {
                        for (const cellIndex of row) {
                            colSet.add(cellIndex % maxWidth)
                        }
                    }

                    if (colSet.size !== 3) {
                        continue
                    }

                    const allRowCells: CellIndex[] = arrayFlat(rowTriple)
                    const swordfishCells = new Set(allRowCells)

                    for (const lockedCol of colSet) {
                        const cellsInCol = allRowCells.filter(cellIndex => cellIndex % maxWidth === lockedCol)
                        let colLines = [...state.cellColIndicesMap[cellsInCol[0]!]!]
                        for (let idx = 1; idx < cellsInCol.length; idx++) {
                            colLines = colLines.filter(
                                line => state.cellColIndicesMap[cellsInCol[idx]!]!.includes(line)
                            )
                        }
                        for (const colLine of colLines) {
                            for (const cellIndex of colLine) {
                                if (swordfishCells.has(cellIndex)) {
                                    continue
                                }
                                if (solution[cellIndex]! !== 0) {
                                    continue
                                }
                                const oldPossibilities = possibilitiesMap[cellIndex]!
                                const newPossibilities = oldPossibilities & removeMask
                                if (newPossibilities !== oldPossibilities) {
                                    possibilitiesMap[cellIndex] = newPossibilities
                                    madeProgress = true
                                }
                            }
                        }
                    }
                }
            }
        }

        const byCol = new Map<number, CellIndex[]>()
        for (const cellIndex of cellIndices) {
            if (solution[cellIndex]! !== 0) {
                continue
            }
            if (!(possibilitiesMap[cellIndex]! & bit)) {
                continue
            }
            const col = cellIndex % maxWidth
            let colCells = byCol.get(col)
            if (!colCells) {
                colCells = []
                byCol.set(col, colCells)
            }
            colCells.push(cellIndex)
        }

        const candidateCols: CellIndex[][] = []
        for (const [, cells] of byCol) {
            if (cells.length >= 2 && cells.length <= 3) {
                candidateCols.push(cells)
            }
        }

        for (let i = 0; i < candidateCols.length - 2; i++) {
            for (let j = i + 1; j < candidateCols.length - 1; j++) {
                for (let k = j + 1; k < candidateCols.length; k++) {
                    const colTriple = [candidateCols[i]!, candidateCols[j]!, candidateCols[k]!]

                    const rowSet = new Set<number>()
                    for (const col of colTriple) {
                        for (const cellIndex of col) {
                            rowSet.add(Math.floor(cellIndex / maxWidth))
                        }
                    }

                    if (rowSet.size !== 3) {
                        continue
                    }

                    const allColCells: CellIndex[] = arrayFlat(colTriple)
                    const swordfishCells = new Set(allColCells)

                    for (const lockedRow of rowSet) {
                        const cellsInRow = allColCells.filter(
                            cellIndex => Math.floor(cellIndex / maxWidth) === lockedRow
                        )
                        let rowLines = [...state.cellRowIndicesMap[cellsInRow[0]!]!]
                        for (let idx = 1; idx < cellsInRow.length; idx++) {
                            rowLines = rowLines.filter(
                                line => state.cellRowIndicesMap[cellsInRow[idx]!]!.includes(line)
                            )
                        }
                        for (const rowLine of rowLines) {
                            for (const cellIndex of rowLine) {
                                if (swordfishCells.has(cellIndex)) {
                                    continue
                                }
                                if (solution[cellIndex]! !== 0) {
                                    continue
                                }
                                const oldPossibilities = possibilitiesMap[cellIndex]!
                                const newPossibilities = oldPossibilities & removeMask
                                if (newPossibilities !== oldPossibilities) {
                                    possibilitiesMap[cellIndex] = newPossibilities
                                    madeProgress = true
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    return madeProgress
}


function applyYWing(
    solution: Int32Array,
    possibilitiesMap: PossibilitiesMap,
    state: ClusterGenerationState,
    cellIndices: Set<CellIndex>,
): boolean {
    let madeProgress = false

    const biValueCells: CellIndex[] = []
    for (const cellIndex of cellIndices) {
        if (solution[cellIndex]! !== 0) {
            continue
        }
        if (countSetBits(possibilitiesMap[cellIndex]!) === 2) {
            biValueCells.push(cellIndex)
        }
    }

    for (const pivotCellIndex of biValueCells) {
        const pivotCandidates = possibilitiesMap[pivotCellIndex]!
        const pivotNumbers = numbersFromBits(pivotCandidates)
        const candidateA = pivotNumbers[0]!
        const candidateB = pivotNumbers[1]!
        const bitCandidateA = 1 << (candidateA - 1)
        const bitCandidateB = 1 << (candidateB - 1)

        const wing1s: Array<{ cellIndex: CellIndex, sharedCandidate: number, bitSharedCandidate: number }> = []
        const wing2s: Array<{ cellIndex: CellIndex, sharedCandidate: number, bitSharedCandidate: number }> = []

        for (const peerCellIndex of state.peerMap[pivotCellIndex]!) {
            if (solution[peerCellIndex]! !== 0) {
                continue
            }
            const candidates = possibilitiesMap[peerCellIndex]!
            if (countSetBits(candidates) !== 2) {
                continue
            }

            if (candidates & bitCandidateA) {
                const otherBit = candidates & ~bitCandidateA
                const sharedCandidate = numberFromBits(otherBit)
                if (sharedCandidate !== candidateB) {
                    wing1s.push({ cellIndex: peerCellIndex, sharedCandidate, bitSharedCandidate: otherBit })
                }
            }

            if (candidates & bitCandidateB) {
                const otherBit = candidates & ~bitCandidateB
                const sharedCandidate = numberFromBits(otherBit)
                if (sharedCandidate !== candidateA) {
                    wing2s.push({ cellIndex: peerCellIndex, sharedCandidate, bitSharedCandidate: otherBit })
                }
            }
        }

        for (const wing1 of wing1s) {
            const removeMask = ~wing1.bitSharedCandidate
            const wing1PeerSet = new Set(state.peerMap[wing1.cellIndex]!)
            for (const wing2 of wing2s) {
                if (wing1.sharedCandidate !== wing2.sharedCandidate || wing1.cellIndex === wing2.cellIndex) {
                    continue
                }


                for (const cellIndex of state.peerMap[wing2.cellIndex]!) {
                    if (!wing1PeerSet.has(cellIndex)) {
                        continue
                    }
                    if (cellIndex === pivotCellIndex || cellIndex === wing1.cellIndex || cellIndex === wing2.cellIndex) {
                        continue
                    }
                    if (solution[cellIndex]! !== 0) {
                        continue
                    }
                    const oldPossibilities = possibilitiesMap[cellIndex]!
                    const newPossibilities = oldPossibilities & removeMask
                    if (newPossibilities !== oldPossibilities) {
                        possibilitiesMap[cellIndex] = newPossibilities
                        madeProgress = true
                    }
                }
            }
        }
    }

    return madeProgress
}


function clusterStateToCompleted(state: ClusterGenerationState): Completed {
    const givens: [number, number, number][] = []
    const solution: [number, number, number][] = []
    const unlockMap: [number, number][] = []

    for (let [row, col] of state.allCells) {
        const cellIndex: CellIndex = getCellIndex(row, col)
        const number: number = state.solution[cellIndex]!

        solution.push([row, col, number])

        if (state.givens[cellIndex]!) {
            givens.push([row, col, number])
        }
    }

    const encodedPuzzleAreas: EncodedPuzzleAreas = {
        boards: state.puzzleAreas.boards.map(encodeArea),
        blocks: state.puzzleAreas.blocks.map(encodeArea),
        rows: state.puzzleAreas.rows.map(encodeArea),
        cols: state.puzzleAreas.cols.map(encodeArea),
    }

    for (let [locationId, itemId] of state.unlockMap.entries()) {
        unlockMap.push([locationId, itemId])
    }

    return {
        type: 'Completed',
        blockSize: state.blockSize,
        blockUnlockOrder: state.blockUnlockOrder,
        bundles: state.bundles,
        disabledLocations: state.disabledLocations,
        givens: givens,
        initialUnlockCount: state.initialUnlockCount,
        puzzleAreas: encodedPuzzleAreas,
        solution: solution,
        unlockMap: unlockMap,
    }
}


function encodeArea(area: Area): [number, number, number, number] {
    return [area.startRow, area.startCol, area.endRow, area.endCol]
}


function countSetBits(n: number): number {
    let count = 0
    while (n) {
        count += n & 1
        n >>= 1
    }
    return count
}


function numberFromBits(bitmask: number): number {
    if (bitmask === 0) {
        return 0
    }

    return Math.log2(bitmask & -bitmask) + 1
}


function numbersFromBits(bitmask: number): number[] {
    const numbers: number[] = []
    let num = 1
    while (bitmask) {
        if (bitmask & 1) {
            numbers.push(num)
        }
        bitmask >>= 1
        num += 1
    }

    return numbers
}


function arrayFlat<T>(arrays: T[][]): T[] {
    return ([] as T[]).concat(...arrays)
}


function shuffleArray<T>(array: T[], rng: () => number): void {
    for (let i = array.length - 1; i > 0; i--) {
        const j = Math.floor(rng() * (i + 1))
        ;[array[i], array[j]] = [array[j]!, array[i]!]
    }
}


function getCellIndex(row: number, col: number): CellIndex {
    return (row - 1) * maxWidth + (col - 1)
}


function getMaxNumberOfBoards(blockSize: number, boardsPerCluster: number): number {
    switch (blockSize) {
        case 4:
            return 100
        case 6:
            return 100
        case 8:
            return 100
        case 9:
            return 100
        case 12:
            return 64
        case 16:
            return 36
        default:
            throw new Error('Unsupported block size')
    }
}


function blockSizeToDimensions(blockSize: number): [number, number] {
    switch (blockSize) {
        case 4:
            return [2, 2]
        case 6:
            return [2, 3]
        case 8:
            return [2, 4]
        case 9:
            return [3, 3]
        case 12:
            return [3, 4]
        case 16:
            return [4, 4]
        default:
            throw new Error('Unsupported block size')
    }
}


function blockSizeToOverlap(blockSize: number): [number, number] {
    switch (blockSize) {
        case 4:
            return [1, 1]
        case 6:
            return [2, 2]
        case 8:
            return [2, 2]
        case 9:
            return [3, 3]
        case 12:
            return [3, 4]
        case 16:
            return [4, 4]
        default:
            throw new Error('Unsupported block size')
    }
}


function cellToBlockId(row: number, col: number): number {
    return 1000000 + row * 1000 + col
}


function cellFromBlockId(blockId: number): Cell {
    const value = blockId - 1000000
    return [Math.floor(value / 1000), value % 1000]
}


function blockBundleId(bundleIndex: number): number {
    return blockBundleBaseId + bundleIndex + 1
}


function cellToRowId(row: number, col: number): number {
    return 2000000 + row * 1000 + col
}


function cellToColId(row: number, col: number): number {
    return 3000000 + row * 1000 + col
}


function cellToBoardId(row: number, col: number): number {
    return 4000000 + row * 1000 + col
}


function appendToSet<T>(setA: Set<T>, setB: Iterable<T>): void {
    for (const item of setB) {
        setA.add(item)
    }
}


function diffSets<T>(setA: Set<T>, setB: Set<T>): Set<T> {
    const difference: Set<T> = new Set()

    for (const item of setA) {
        if (!setB.has(item)) {
            difference.add(item)
        }
    }

    return difference
}


function intersectSets<T>(setA: Set<T>, setB: Set<T>): Set<T> {
    const intersection: Set<T> = new Set()
    const [smallerSet, largerSet] = setA.size < setB.size ? [setA, setB] : [setB, setA]

    for (const item of smallerSet) {
        if (largerSet.has(item)) {
            intersection.add(item)
        }
    }

    return intersection
}


function diffMaps<K, V>(mapA: Map<K, V>, mapB: Map<K, V>): Map<K, V> {
    const difference: Map<K, V> = new Map()

    for (const [key, value] of mapA) {
        if (!mapB.has(key)) {
            difference.set(key, value)
        }
    }

    return difference
}


function intersectMaps<K, V>(mapA: Map<K, V>, mapB: Map<K, V>): Map<K, V> {
    const intersection: Map<K, V> = new Map()

    for (const [key, value] of mapA) {
        if (mapB.has(key)) {
            intersection.set(key, value)
        }
    }

    return intersection
}


// Mulberry32 random number generator
function createRandomGenerator(seed: number): () => number {
    return function() {
        let t = seed += 0x6D2B79F5
        t = Math.imul(t ^ (t >>> 15), t | 1)
        t ^= t + Math.imul(t ^ (t >>> 7), t | 61)
        return ((t ^ (t >>> 14)) >>> 0) / 4294967296
    }
}
