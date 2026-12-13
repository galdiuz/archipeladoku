import math
import random
import importlib.resources
from . import options
from BaseClasses import Location, MultiWorld
from dataclasses import dataclass
from collections import defaultdict
from collections.abc import Sequence
from worlds.AutoWorld import World


@dataclass
class Cluster:
    id: int
    blocks: set[tuple[int, int]]
    positions: set[tuple[int, int]]


def block_size_to_dimensions(block_size: int) -> (int, int):
    """Convert block size to board dimensions (rows, columns)."""

    match block_size:
        case 4: return (2, 2)
        case 6: return (2, 3)
        case 8: return (2, 4)
        case 9: return (3, 3)
        case 12: return (3, 4)
        case 16: return (4, 4)
        case _: raise ValueError("Unsupported block size")


def block_size_to_overlap(block_size: int) -> (int, int):
    """Convert block size to default overlap (rows, columns)."""

    match block_size:
        case 4: return (1, 1)
        case 6: return (2, 2)
        case 8: return (2, 2)
        case 9: return (3, 3)
        case 12: return (3, 4)
        case 16: return (4, 4)
        case _: raise ValueError("Unsupported block size")


def get_number_of_boards(block_size: int, number_of_boards: int) -> int:
    """Determine the number of boards to use based on block size."""

    return min(number_of_boards, get_max_number_of_boards(block_size))


def get_max_number_of_boards(block_size: int) -> int:
    """Calculate the maximum number of boards."""

    match block_size:
        case 4: return 100
        case 6: return 100
        case 8: return 100
        case 9: return 100
        case 12: return 64
        case 16: return 36


def get_total_filler_count(block_size: int, number_of_boards: int) -> int:
    """Calculate the total number of filler items needed, without considering duplicate progresssion."""
    boards = get_number_of_boards(block_size, number_of_boards)

    return sum([
        block_size, # Initial blocks
        boards, # One per board
        boards * block_size * 2, # One per row and column
    ])


disableable_location_types = ["blocks", "rows", "columns", "boards"]

location_reenable_order = ["boards", "blocks", "columns", "rows"]

progression_density_caps = {
    "fixed": 0.8,
    "shuffled": 0.6,
}


def get_location_counts(block_size: int, number_of_boards: int, total_blocks: int) -> dict[str, int]:
    """Number of locations of each disableable type."""

    boards = get_number_of_boards(block_size, number_of_boards)

    return {
        "blocks": total_blocks,
        "boards": boards,
        "rows": boards * block_size,
        "columns": boards * block_size,
    }


def resolve_disabled_locations(
    requested_disabled: set[str],
    location_counts: dict[str, int],
    progression_item_count: int,
    cap: float,
) -> tuple[set[str], list[str]]:
    """Return the effective disabled-location set and the types that had to be re-enabled.

    Re-enables disabled location types (in location_reenable_order) until the progression items fit
    within the enabled locations at the given density cap, or until nothing is left to re-enable.

    At least one non-board location type must stay enabled: a board is the highest-sphere location
    (the whole board must be solved to check it), so boards alone are terrible progression seeds.
    """

    effective = set(requested_disabled) & set(location_counts)
    reenabled = []

    def enabled_locations() -> int:
        return sum(count for typ, count in location_counts.items() if typ not in effective)

    def has_seed_type() -> bool:
        return any(typ != "boards" and typ not in effective for typ in location_counts)

    for typ in location_reenable_order:
        if has_seed_type() and progression_item_count <= cap * enabled_locations():
            break

        if typ in effective:
            effective.discard(typ)
            reenabled.append(typ)

    return effective, reenabled


def get_filler_counts(options, total_fillers: int) -> dict[str, int]:
    """Distribute total_fillers filler items across the filler types by their ratios."""

    total_fillers = max(0, total_fillers)

    ratios = {
        "Solve Random Cell": options.solve_random_cell_ratio.value,
        "Remove Random Candidate": options.remove_random_candidate_ratio.value,
        "Solve Selected Cell": options.solve_selected_cell_ratio.value,
        "Emoji Trap": options.emoji_trap_ratio.value,
        "Disco Trap": options.disco_trap_ratio.value,
        "Tunnel Vision Trap": options.tunnel_vision_trap_ratio.value,
    }
    fillers = {}

    for key, ratio in ratios.items():
        if ratio > 0:
            fillers[key] = math.ceil(options.number_of_boards.value * (ratio / 100.0))

    current_total = sum(fillers.values())

    if current_total > total_fillers:
        scale = total_fillers / current_total
        for key in fillers:
            fillers[key] = math.floor(fillers[key] * scale)

        current_total = sum(fillers.values())
        to_add = total_fillers - current_total

        for _ in range(to_add):
            best_key = max(
                fillers.keys(),
                key=lambda k: (ratios[k] - (fillers[k] * 100.0 / options.number_of_boards.value))
            )
            fillers[best_key] += 1

    elif current_total < total_fillers:
        fillers["Nothing"] = total_fillers - current_total

    return fillers


def position_boards(block_size: int, boards_per_cluster: int, number_of_boards: int) -> list[tuple[int, int]]:
    """Calculate positions for each board in the puzzle."""

    full_clusters = number_of_boards // boards_per_cluster
    remaining_boards = number_of_boards % boards_per_cluster
    total_clusters = full_clusters + (1 if remaining_boards > 0 else 0)
    grid_size = math.ceil(math.sqrt(total_clusters))

    [ cluster_rows, cluster_cols ] = get_cluster_dimensions(block_size, boards_per_cluster)
    cluster_positions = position_clusters(total_clusters, grid_size, cluster_rows, cluster_cols)

    positions = []

    for i in range(full_clusters):
        cluster_position = cluster_positions[i]
        cluster_board_positions = position_boards_in_cluster(block_size, boards_per_cluster)
        for (row_offset, col_offset) in cluster_board_positions:
            positions.append((
                cluster_position[0] + row_offset - 1,
                cluster_position[1] + col_offset - 1,
            ))

    if remaining_boards > 0:
        cluster_position = cluster_positions[full_clusters]
        cluster_board_positions = position_boards_in_cluster(block_size, remaining_boards)
        for (row_offset, col_offset) in cluster_board_positions:
            positions.append((
                cluster_position[0] + row_offset - 1,
                cluster_position[1] + col_offset - 1,
            ))

    return positions


def get_cluster_dimensions(block_size: int, number_of_boards: int) -> (int, int):
    """Calculate the dimensions of a cluster based on block size and number of boards."""

    size_cluster = position_boards_in_cluster(block_size, number_of_boards)
    max_row = 0
    max_col = 0

    for (row, col) in size_cluster:
        if row + block_size - 1 > max_row:
            max_row = row + block_size - 1
        if col + block_size - 1 > max_col:
            max_col = col + block_size - 1

    return (max_row, max_col)


def position_clusters(
    total_clusters: int,
    grid_size: int,
    cluster_rows: int,
    cluster_cols: int,
) -> list[tuple[int, int]]:
    """Calculate positions for each cluster."""

    padding = 1
    positions = []

    for i in range(total_clusters):
        ring = math.floor(math.sqrt(i))
        ring_start = ring * ring
        offset = i - ring_start

        if offset < ring:
            row = offset
            col = ring
            positions.append((
                row * (cluster_rows + padding) + 1,
                col * (cluster_cols + padding) + 1,
            ))
        else:
            row = ring
            col = i - ring_start - ring

            positions.append((
                row * (cluster_rows + padding) + 1,
                col * (cluster_cols + padding) + 1,
            ))

    return positions


def position_boards_in_cluster(block_size: int, number_of_boards: int) -> list[tuple[int, int]]:
    """Calculate positions for each board in a cluster."""

    [ overlap_rows, overlap_cols ] = block_size_to_overlap(block_size)

    def spots_in_grid(side: int) -> int:
        return math.ceil((side * side) / 2.0)

    def find_side_length(side: int) -> int:
        if spots_in_grid(side) >= number_of_boards:
            return side
        else:
            return find_side_length(side + 1)

    def is_corner_overlap(row: int, col: int) -> bool:
        return (row + col) % 2 == 0

    def map_to_cell(row: int, col: int) -> tuple[int, int]:
        return (row * (block_size - overlap_rows) + 1, col * (block_size - overlap_cols) + 1)

    grid_side_length = find_side_length(1)

    all_grid_coords = []
    for row in range(grid_side_length):
        for col in range(grid_side_length):
            all_grid_coords.append((row, col))

    corner_overlap = [pos for pos in all_grid_coords if is_corner_overlap(*pos)]
    correct_amount = corner_overlap[:number_of_boards]
    mapped_to_cells = [map_to_cell(*pos) for pos in correct_amount]

    sorted(mapped_to_cells, key=lambda x: max(x[0], x[1]))
    sorted(mapped_to_cells, key=lambda x: x[0] + x[1])

    return mapped_to_cells


def build_blocks(block_size: int, board_position: tuple[int, int]) -> set[tuple[int, int]]:
    """Generate the set of blocks for a given board position."""

    [ block_rows, block_cols ] = block_size_to_dimensions(block_size)
    (board_row, board_col) = board_position

    blocks = set()

    for row in range(block_cols):
        for col in range(block_rows):
            block_row = board_row + row * block_rows
            block_col = board_col + col * block_cols
            blocks.add((block_row, block_col))

    return blocks


def group_positions(block_size: int, positions: list[tuple[int, int]]) -> dict[int, list[tuple[int, int]]]:
    """Group board positions into clusters based on block size."""

    return dict([(idx + 1, [pos]) for idx, pos in enumerate(positions)])  # Placeholder implementation


def build_block_unlock_order(
    block_size: int,
    number_of_boards: int,
    clusters: dict[int, Cluster],
    rng: random.Random,
) -> list[tuple[int, int]]:
    """Determine the order in which blocks are unlocked."""

    filler_count = get_total_filler_count(block_size, number_of_boards)
    fillers = set([(-i, -i) for i in range(1, filler_count + 1)])
    assigned_blocks = set()
    remaining_blocks = set([block for cluster in clusters.values() for block in cluster.blocks])
    block_order_clusters = build_block_order_clusters(block_size, clusters)
    credits = block_size
    order = []

    while len(block_order_clusters) > 0:
        weights = []
        for cluster in block_order_clusters.values():
            remaining = len(cluster.blocks.intersection(remaining_blocks))
            if remaining > credits:
                weights.append(0)

            elif (1, 1) in cluster.blocks:
                weights.append(100000000)

            else:
                weights.append(credits - remaining + 1)

        target = rng.choices(list(block_order_clusters.values()), weights=weights)[0]
        remaining_credits = credits - len(target.blocks)
        remaining_blocks_without_target = remaining_blocks.difference(target.blocks)
        target_blocks_to_add = target.blocks.intersection(remaining_blocks)
        random_budget = rng.randint(0, min(remaining_credits, len(remaining_blocks_without_target)))
        random_blocks = rng.sample(list(remaining_blocks_without_target), k=random_budget)
        remaining_blocks_without_random = remaining_blocks_without_target.difference(set(random_blocks))
        shuffled_blocks = list(target_blocks_to_add) + random_blocks
        rng.shuffle(shuffled_blocks)

        credits = remaining_credits + len(target.blocks) + target.reward - len(random_blocks)
        order.extend(shuffled_blocks)
        remaining_blocks = remaining_blocks_without_random

        if len(fillers) > 0:
            remaining_blocks.update(fillers)
            fillers = set()

        assigned_blocks.update(target_blocks_to_add)
        del block_order_clusters[target.id]
        for cluster in block_order_clusters.values():
            cluster.blocks.difference_update(assigned_blocks)

    order = [block for block in order if block[0] >= 0]

    return order


@dataclass
class BlockOrderCluster:
    id: int
    blocks: set[tuple[int, int]]
    reward: int


def build_block_order_clusters(
    block_size: int,
    clusters: dict[int, Cluster],
) -> dict[int, BlockOrderCluster]:
    """Build a mapping of clusters for use in block ordering."""

    block_order_clusters = {}

    for cluster in clusters.values():
        block_order_clusters[cluster.id] = BlockOrderCluster(
            id = cluster.id,
            blocks = cluster.blocks.copy(),
            reward = len(cluster.positions) + len(cluster.positions) * block_size * 2,
        )

    return block_order_clusters


def calculate_cluster_unlock_requirements(
    clusters: dict[int, Cluster],
    block_unlock_order: list[tuple[int, int]],
    initial_unlock_count: int,
) -> dict[int, int]:
    """Calculate the number of blocks required to unlock each cluster."""

    block_to_index = {block: idx for idx, block in enumerate(block_unlock_order)}
    cluster_requirements = {}

    for cluster in clusters.values():
        indices = [block_to_index[block] for block in cluster.blocks if block in block_to_index]
        if len(indices) == 0:
            cluster_requirements[cluster.id] = 0
        else:
            cluster_requirements[cluster.id] = max(0, max(indices) + 1 - initial_unlock_count)

    return cluster_requirements


def is_fill_hook_enabled(multiworld: MultiWorld, worlds: Sequence[World], threshold: int) -> bool:
    """Calculates if the fill hook and weighted pre-fill should be enabled."""

    if not any(world.options.progression == options.Progression.option_shuffled for world in worlds):
        return False

    players = {world.player for world in worlds}
    pre_fill_count = sum(len(world.get_pre_fill_items()) for world in worlds)
    free_locations = [loc for loc in multiworld.get_unfilled_locations() if loc.address is not None]
    own_free = sum(1 for loc in free_locations if loc.player in players) - pre_fill_count
    total_free = len(free_locations) - pre_fill_count

    return total_free > 0 and own_free * 100 >= threshold * total_free


def shuffle_pre_fill_locations(
    world: World,
    rng: random.Random,
    use_weighted: bool,
    locations: list[Location],
) -> list[Location]:
    """Shuffle locations for pre-fill. Shuffled progression might use a weighted shuffle, with the
    intention to leave more open locations in earlier spheres.
    """

    locations = list(locations)

    if world.options.progression == options.Progression.option_fixed or not use_weighted:
        rng.shuffle(locations)

        return locations

    max_requirement = max(world.region_unlock_requirements.values()) or 1
    max_weight_ratio = 2

    def random_weighted_key(location: Location) -> float:
        requirement = world.region_unlock_requirements[location.parent_region.name]
        weight = 1 + (max_weight_ratio - 1) * requirement / max_requirement

        return rng.random() ** (1 / weight)

    locations.sort(key=random_weighted_key, reverse=True)

    return locations


def block_id(row: int, col: int) -> int:
    return 1000000 + row * 1000 + col


def block_name(row: int, col: int) -> str:
    return f"Solve Block {row_to_label(row)}{col}"


def block_item_name(row: int, col: int) -> str:
    return f"Block {row_to_label(row)}{col}"


max_bundles = 450


def bundle_id(bundle_index: int) -> int:
    return 1001 + bundle_index


def bundle_item_name(bundle_index: int) -> str:
    return f"Block Bundle {bundle_index + 1}"


def build_bundles(
    block_unlock_order: list[tuple[int, int]],
    initial_unlock_count: int,
    bundle_size: int,
) -> tuple[list[list[tuple[int, int]]], dict[tuple[int, int], int]]:
    """Chunk the non-initial blocks into consecutive bundles of the given size.

    Returns the bundles (bundle index -> list of blocks) and a reverse lookup
    (block -> bundle index). With a bundle size of 1 each bundle holds a single block.
    """

    progression_blocks = block_unlock_order[initial_unlock_count:]
    bundles: list[list[tuple[int, int]]] = []
    block_to_bundle: dict[tuple[int, int], int] = {}

    for start in range(0, len(progression_blocks), bundle_size):
        bundle_index = len(bundles)
        chunk = progression_blocks[start:start + bundle_size]
        bundles.append(chunk)
        for block in chunk:
            block_to_bundle[block] = bundle_index

    return bundles, block_to_bundle


def row_id(row: int, col: int) -> int:
    return 2000000 + row * 1000 + col


def row_name(row: int, col: int) -> str:
    return f"Solve Row {row_to_label(row)}{col}"


def col_id(row: int, col: int) -> int:
    return 3000000 + row * 1000 + col


def col_name(row: int, col: int) -> str:
    return f"Solve Column {row_to_label(row)}{col}"


def board_id(row: int, col: int) -> int:
    return 4000000 + row * 1000 + col


def board_name(row: int, col: int) -> str:
    return f"Solve Board {row_to_label(row)}{col}"


def row_to_label(row: int) -> str:
    chars = [
        'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'J', 'K', 'L', 'M',
        'N', 'P', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z'
    ]
    base = len(chars)
    label = ""

    while row > 0:
        rem = (row - 1) % base
        row = (row - 1) // base
        label = chars[rem] + label

    return label


item_name_to_id = {
    # 0xx: Filler Items
    "Solve Random Cell": 1,
    "Remove Random Candidate": 2,
    "Nothing": 99,
    # 1xx: Progression Items
    "Progressive Block": 101,
    # 2xx: Useful Items
    "Solve Selected Cell": 201,
    # 4xx: Trap Items
    "Emoji Trap": 401,
    "Disco Trap": 402,
    "Tunnel Vision Trap": 403,
    # 1001-1450: Block Bundle Items, added below
    # 1xxxyyy: Block Items, row xxx, col yyy, added below
}
item_name_groups = {
    "Blocks": {"Progressive Block"},
    "Items": {"Solve Random Cell", "Remove Random Candidate", "Solve Selected Cell"},
    "Traps": {"Emoji Trap", "Disco Trap", "Tunnel Vision Trap"},
}
for bundle_index in range(max_bundles):
    item_name_to_id[bundle_item_name(bundle_index)] = bundle_id(bundle_index)
    item_name_groups["Blocks"].add(bundle_item_name(bundle_index))
location_name_to_id = {
    # 1xxxyyy: Solve Block Locations, row xxx, col yyy, added below
    # 2xxxyyy: Solve Row Locations, row xxx, col yyy, added below
    # 3xxxyyy: Solve Column Locations, row xxx, col yyy, added below
    # 4xxxyyy: Solve Board Locations, row xxx, col yyy, added below
}
location_name_groups = {
    "Blocks": set(),
    "Rows": set(),
    "Columns": set(),
    "Boards": set(),
}

locations_path = importlib.resources.files(__package__).joinpath("locations.txt")
valid_locations = {
    int(line) for line in locations_path.read_text(encoding="utf-8").splitlines()
    if line.strip()
}

max_width = 170
for row in range(1, max_width + 1):
    for col in range(1, max_width + 1):
        if block_id(row, col) in valid_locations:
            item_name_to_id[block_item_name(row, col)] = block_id(row, col)
            item_name_groups["Blocks"].add(block_item_name(row, col))
            location_name_to_id[block_name(row, col)] = block_id(row, col)
            location_name_groups["Blocks"].add(block_name(row, col))

        if row_id(row, col) in valid_locations:
            location_name_to_id[row_name(row, col)] = row_id(row, col)
            location_name_groups["Rows"].add(row_name(row, col))

        if col_id(row, col) in valid_locations:
            location_name_to_id[col_name(row, col)] = col_id(row, col)
            location_name_groups["Columns"].add(col_name(row, col))

        if board_id(row, col) in valid_locations:
            location_name_to_id[board_name(row, col)] = board_id(row, col)
            location_name_groups["Boards"].add(board_name(row, col))
