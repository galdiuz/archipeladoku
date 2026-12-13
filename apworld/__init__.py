import logging
import math
from typing import Any, ClassVar

from . import options, utils
from BaseClasses import CollectionState, Item, ItemClassification, Location, Region, MultiWorld
from Options import OptionError
from collections import defaultdict
from rule_builder.rules import Has, HasAll
from settings import Group
from worlds.AutoWorld import World, WebWorld
from .utils import Cluster
import Fill


class ArchipeladokuSettings(Group):
    class MinPreFillNothingsPercent(int):
        """Overrides pre_fill_nothings_percent for any player whose value is lower than this."""

    class FillHookThresholdPercent(int):
        """Minimum share of multiworld locations that Archipeladoku worlds must make up for
        Archipeladoku's fill hook to be enabled. The hook reorders Archipeladoku items and locations
        before filling so that late progression doesn't fill up early locations, as that can make
        generation very slow when Archipeladoku is a significant part of the multiworld. A negative
        value uses the default threshold, while a value over 100 disables the hook."""

    min_pre_fill_nothings_percent: MinPreFillNothingsPercent = MinPreFillNothingsPercent(0)
    fill_hook_threshold_percent: FillHookThresholdPercent = FillHookThresholdPercent(-1)


class ArchipeladokuWeb(WebWorld):
    option_groups = options.option_groups


class ArchipeladokuWorld(World):
    game = "Archipeladoku"

    web = ArchipeladokuWeb()

    settings: ClassVar[ArchipeladokuSettings]

    options_dataclass = options.ArchipeladokuOptions
    options: options.ArchipeladokuOptions

    item_name_to_id = utils.item_name_to_id
    location_name_to_id = utils.location_name_to_id
    item_name_groups = utils.item_name_groups
    location_name_groups = utils.location_name_groups

    ut_can_gen_without_yaml = True

    block_unlock_order: list[tuple[int, int]]
    clusters: dict[int, Cluster]
    filler_counts: dict[str, int]
    pre_fill_items: list[Item]
    fill_hook_enabled: bool
    initial_unlock_count: int


    def __init__(self, multiworld: MultiWorld, player: int):
        super().__init__(multiworld, player)

        self.block_unlock_order = []
        self.clusters = {}
        self.duplicate_progression_count = 0
        self.filler_counts = {}
        self.bundle_size = 1
        self.bundles = []
        self.block_to_bundle = {}
        self.bundle_count = 0
        self.uses_bundle_items = False
        self.disabled_locations = set()
        self.pre_fill_items = []
        self.fill_hook_enabled = False
        self.initial_unlock_count = 0
        self.region_unlock_requirements: dict[str, int] = {}
        self.item_name_groups = self.__class__.item_name_groups.copy()
        self.location_name_groups = self.__class__.location_name_groups.copy()

        # To be filled in generate_early based on options
        self.item_name_groups["Blocks"] = set()
        self.location_name_groups["Boards"] = set()
        self.location_name_groups["Rows"] = set()
        self.location_name_groups["Columns"] = set()
        self.location_name_groups["Blocks"] = set()


    def generate_early(self):

        re_gen_passthrough = getattr(self.multiworld, "re_gen_passthrough", {})
        slot_data = re_gen_passthrough.get(self.game, {})

        if slot_data:
            self.options.block_size = self.options.block_size.from_any(slot_data["blockSize"])
            self.options.progression = self.options.progression.from_any(slot_data["progression"])

            for list_idx, positions in enumerate(slot_data["clusters"]):
                cluster_id = list_idx + 1
                positions_set = set(tuple(pos) for pos in positions)
                group_blocks = set(
                    block
                    for pos in positions_set
                    for block in utils.build_blocks(self.options.block_size.value, pos)
                )
                self.clusters[cluster_id] = utils.Cluster(
                    id=cluster_id,
                    blocks=group_blocks,
                    positions=positions_set,
                )

            self.block_unlock_order = [tuple(block) for block in slot_data["blockUnlockOrder"]]
            self.duplicate_progression_count = slot_data["duplicateProgressionCount"]
            self.filler_counts = slot_data["fillerCounts"]
            self.bundle_size = slot_data["bundleSize"]
            self.disabled_locations = set(slot_data["disabledLocations"])
            self.initial_unlock_count = slot_data["initialUnlockCount"]

        else:
            board_positions = utils.position_boards(
                self.options.block_size.value,
                self.options.boards_per_cluster.value,
                utils.get_number_of_boards(
                    self.options.block_size.value,
                    self.options.number_of_boards.value,
                ),
            )

            grouped_positions = utils.group_positions(
                self.options.block_size.value,
                board_positions,
            )

            for idx, positions in grouped_positions.items():
                group_blocks = set(
                    block
                    for pos in positions
                    for block in utils.build_blocks(self.options.block_size.value, pos)
                )
                self.clusters[idx] = utils.Cluster(
                    id=idx,
                    blocks=group_blocks,
                    positions=set(positions),
                )

            self.block_unlock_order = utils.build_block_unlock_order(
                self.options.block_size.value,
                utils.get_number_of_boards(
                    self.options.block_size.value,
                    self.options.number_of_boards.value,
                ),
                self.clusters,
                self.random,
            )

            self.initial_unlock_count = min(
                len(self.block_unlock_order),
                self.options.block_size.value + self.options.additional_starting_blocks.value
            )
            progression_items = len(self.block_unlock_order) - self.initial_unlock_count
            self.bundle_size = min(self.options.bundle_size.value, self.options.block_size.value)
            bundle_count = math.ceil(progression_items / self.bundle_size) if progression_items > 0 else 0
            self.duplicate_progression_count = bundle_count * self.options.duplicate_progression.value // 100

            progression_item_count = bundle_count + self.duplicate_progression_count
            location_counts = utils.get_location_counts(
                self.options.block_size.value,
                self.options.number_of_boards.value,
                len(self.block_unlock_order),
            )
            cap = utils.progression_density_caps.get(self.options.progression.value, 1.0)
            self.disabled_locations, reenabled = utils.resolve_disabled_locations(
                set(self.options.disabled_locations.value),
                location_counts,
                progression_item_count,
                cap,
            )
            if reenabled:
                logging.warning(
                    "Archipeladoku (%s): Re-enabled location type(s) %s to keep enough locations "
                    "for progression items.",
                    self.multiworld.get_player_name(self.player),
                    ", ".join(sorted(reenabled)),
                )

            enabled_locations = sum(
                count for typ, count in location_counts.items()
                if typ not in self.disabled_locations
            )
            self.filler_counts = utils.get_filler_counts(
                self.options,
                enabled_locations - progression_item_count,
            )

            min_pre_fill_nothings_percent = max(0, min(100, self.settings.min_pre_fill_nothings_percent))

            if self.options.pre_fill_nothings_percent < min_pre_fill_nothings_percent:
                logging.warning(
                    "Archipeladoku (%s): Raised pre_fill_nothings_percent from %s to the "
                    "host-enforced minimum of %s.",
                    self.multiworld.get_player_name(self.player),
                    self.options.pre_fill_nothings_percent.value,
                    min_pre_fill_nothings_percent,
                )
                self.options.pre_fill_nothings_percent.value = min_pre_fill_nothings_percent

        self.bundles, self.block_to_bundle = utils.build_bundles(
            self.block_unlock_order,
            self.initial_unlock_count,
            self.bundle_size,
        )
        self.bundle_count = len(self.bundles)
        self.uses_bundle_items = (
            self.options.progression == options.Progression.option_shuffled
            and self.bundle_size >= 2
        )

        match self.options.progression:
            case options.Progression.option_fixed:
                if self.bundle_count > 0:
                    self.item_name_groups["Blocks"].add("Progressive Block")

            case options.Progression.option_shuffled:
                if self.uses_bundle_items:
                    for bundle_index in range(len(self.bundles)):
                        self.item_name_groups["Blocks"].add(utils.bundle_item_name(bundle_index))
                else:
                    for (row, col) in self.block_unlock_order[self.initial_unlock_count:]:
                        self.item_name_groups["Blocks"].add(utils.block_item_name(row, col))

            case _:
                raise ValueError("Invalid progression option")

        for cluster in self.clusters.values():
            if "blocks" not in self.disabled_locations:
                for (row, col) in cluster.blocks:
                    self.location_name_groups["Blocks"].add(utils.block_name(row, col))

            for (row, col) in cluster.positions:
                if "boards" not in self.disabled_locations:
                    self.location_name_groups["Boards"].add(utils.board_name(row, col))

                for offset in range(self.options.block_size.value):
                    if "rows" not in self.disabled_locations:
                        self.location_name_groups["Rows"].add(utils.row_name(row + offset, col))

                    if "columns" not in self.disabled_locations:
                        self.location_name_groups["Columns"].add(utils.col_name(row, col + offset))

        unused_blocks = self.__class__.item_name_groups["Blocks"] - self.item_name_groups["Blocks"]
        if unused_blocks:
            self.options.local_items.value -= unused_blocks
            self.options.non_local_items.value -= unused_blocks

        locations_groups = ["Boards", "Rows", "Columns", "Blocks"]
        for group in locations_groups:
            unused = self.__class__.location_name_groups[group] - self.location_name_groups[group]
            if unused:
                self.options.priority_locations.value -= unused
                self.options.exclude_locations.value -= unused


    def create_regions(self) -> None:

        menu = Region("Menu", self.player, self.multiworld)
        self.multiworld.regions.append(menu)

        initial_blocks = set(self.block_unlock_order[:self.initial_unlock_count])
        cluster_unlock_requirements = utils.calculate_cluster_unlock_requirements(
            self.clusters,
            self.block_unlock_order,
            self.initial_unlock_count,
        )
        block_unlock_requirements: dict[tuple[int, int], int] = {}
        for cluster in self.clusters.values():
            cluster_requirement = cluster_unlock_requirements[cluster.id]

            for block in cluster.blocks:
                block_unlock_requirements[block] = min(
                    block_unlock_requirements.get(block, cluster_requirement),
                    cluster_requirement,
                )

        block_region_map = {}
        block_cluster_map = defaultdict(list)
        for cluster in self.clusters.values():
            for block in cluster.blocks:
                for position in cluster.positions:
                    block_cluster_map[block].append(position)

        for cluster in self.clusters.values():
            region = Region(f"Board {cluster.id}", self.player, self.multiworld)
            self.multiworld.regions.append(region)
            self.region_unlock_requirements[region.name] = cluster_unlock_requirements[cluster.id]
            connection = menu.connect(region)

            match self.options.progression:
                case options.Progression.option_fixed:
                    unlock_req = cluster_unlock_requirements[cluster.id]
                    bundle_req = math.ceil(unlock_req / self.bundle_size)
                    if bundle_req > 0:
                        self.set_rule(connection, Has("Progressive Block", bundle_req))

                case options.Progression.option_shuffled:
                    cluster_blocks = cluster.blocks.difference(initial_blocks)
                    if self.uses_bundle_items:
                        item_names = list({
                            utils.bundle_item_name(self.block_to_bundle[block])
                            for block in cluster_blocks
                            if block in self.block_to_bundle
                        })
                    else:
                        item_names = [utils.block_item_name(row, col) for (row, col) in cluster_blocks]

                    self.set_rule(connection, HasAll(*item_names))

                case _:
                    raise ValueError("Invalid progression option")

            # Add board, row and column locations
            for (row, col) in cluster.positions:
                if "boards" not in self.disabled_locations:
                    loc = ArchipeladokuLocation(
                        self.player,
                        utils.board_name(row, col),
                        utils.board_id(row, col),
                        region,
                    )
                    region.locations.append(loc)

                for offset in range(self.options.block_size.value):
                    if "rows" not in self.disabled_locations:
                        loc = ArchipeladokuLocation(
                            self.player,
                            utils.row_name(row + offset, col),
                            utils.row_id(row + offset, col),
                            region,
                        )
                        region.locations.append(loc)

                    if "columns" not in self.disabled_locations:
                        loc = ArchipeladokuLocation(
                            self.player,
                            utils.col_name(row, col + offset),
                            utils.col_id(row, col + offset),
                            region,
                        )
                        region.locations.append(loc)

            # Add block locations
            if "blocks" not in self.disabled_locations:
                for (row, col) in cluster.blocks:
                    block_clusters = block_cluster_map[(row, col)]
                    if block_region_map.get((row, col)) is None:
                        if len(block_clusters) > 1:
                            block_region = Region(
                                f"Block {row},{col} Overlap",
                                self.player,
                                self.multiworld,
                            )
                            self.multiworld.regions.append(block_region)
                            self.region_unlock_requirements[block_region.name] = block_unlock_requirements[(row, col)]
                            connection = region.connect(block_region)
                            block_region_map[(row, col)] = block_region

                        else:
                            block_region = region

                        loc = ArchipeladokuLocation(
                            self.player,
                            utils.block_name(row, col),
                            utils.block_id(row, col),
                            block_region,
                        )
                        block_region.locations.append(loc)

                    elif len(block_clusters) > 1:
                        block_region = block_region_map[(row, col)]
                        connection = region.connect(block_region)

        victory_location = ArchipeladokuLocation(
            self.player,
            "Solve Everything",
            None,
            menu,
        )
        victory_item = ArchipeladokuItem(
            "Victory",
            ItemClassification.progression,
            None,
            self.player,
        )
        victory_location.place_locked_item(victory_item)

        menu.locations.append(victory_location)

        match self.options.progression:
            case options.Progression.option_fixed:
                last_cluster_requirement = max(cluster_unlock_requirements.values())
                bundle_req = math.ceil(last_cluster_requirement / self.bundle_size)
                self.set_rule(victory_location, Has("Progressive Block", bundle_req))

            case options.Progression.option_shuffled:
                if self.uses_bundle_items:
                    all_items = [utils.bundle_item_name(index) for index in range(len(self.bundles))]
                else:
                    all_items = [
                        utils.block_item_name(row, col)
                        for (row, col) in self.block_unlock_order[self.initial_unlock_count:]
                        if row > 0
                    ]
                self.set_rule(victory_location, HasAll(*all_items))

            case _:
                raise ValueError("Invalid progression option")

        self.set_completion_rule(Has(victory_item.name))


    def create_items(self) -> None:

        items = []

        match self.options.progression:
            case options.Progression.option_fixed:
                for _ in range(self.bundle_count):
                    items.append(self.create_item("Progressive Block"))

            case options.Progression.option_shuffled:
                if self.uses_bundle_items:
                    for bundle_index in range(len(self.bundles)):
                        items.append(self.create_item(utils.bundle_item_name(bundle_index)))
                else:
                    for (row, col) in self.block_unlock_order[self.initial_unlock_count:]:
                        items.append(self.create_item(utils.block_item_name(row, col)))

            case _:
                raise ValueError("Invalid progression option")

        if self.duplicate_progression_count > 0:
            items_to_duplicate = self.random.sample(
                items,
                self.duplicate_progression_count
            )

            for original_item in items_to_duplicate:
                item = self.create_item(original_item.name)
                items.append(item)

        pre_fill_nothing_count = 0

        if self.multiworld.players > 1:
            nothing_count = self.filler_counts.get("Nothing", 0)
            pre_fill_nothing_count = nothing_count * self.options.pre_fill_nothings_percent // 100

        for item_name, count in self.filler_counts.items():
            for _ in range(count):
                item = self.create_item(item_name)

                if item_name == "Nothing" and pre_fill_nothing_count > 0:
                    self.pre_fill_items.append(item)
                    pre_fill_nothing_count -= 1

                else:
                    items.append(item)

        self.multiworld.itempool += items


    def get_pre_fill_items(self) -> list["Item"]:

        return self.pre_fill_items


    @classmethod
    def stage_pre_fill(cls, multiworld: MultiWorld) -> None:

        pre_fill_items = []
        fill_locations = []
        backup_locations = []
        empty_state = CollectionState(multiworld)

        worlds = multiworld.get_game_worlds("Archipeladoku")
        threshold = cls.settings.fill_hook_threshold_percent

        if threshold < 0:
            threshold = 25

        fill_hook_enabled = utils.is_fill_hook_enabled(multiworld, worlds, threshold)

        if fill_hook_enabled:
            logging.info(
                "Archipeladoku: Fill hook enabled (share of locations is at least %d%%).",
                threshold,
            )

        for world in worlds:
            world.fill_hook_enabled = fill_hook_enabled
            world_items = world.get_pre_fill_items()
            world_item_count = len(world_items)

            if not world_items:
                continue

            pre_fill_items.extend(world_items)

            sphere_one_locs = multiworld.get_reachable_locations(empty_state, world.player)
            world_locations = [
                loc for loc in multiworld.get_unfilled_locations(world.player)
                if loc not in sphere_one_locs
                and loc.name not in world.options.priority_locations.value
            ]
            world_locations = utils.shuffle_pre_fill_locations(
                world,
                multiworld.random,
                fill_hook_enabled,
                world_locations,
            )
            fill_locations.extend(world_locations[:world_item_count])
            backup_locations.extend(world_locations[world_item_count:])

        if not pre_fill_items:
            return

        if len(fill_locations) < len(pre_fill_items):
            needed = len(pre_fill_items)
            available = len(fill_locations) + len(backup_locations)

            if available < needed:
                raise OptionError(
                    f"Archipeladoku: Not enough locations available for pre-fill. Needed {needed},"
                    f" but only {available} were available. This is likely caused by too many"
                    f" plando or priority locations."
                )

            diff = len(pre_fill_items) - len(fill_locations)
            multiworld.random.shuffle(backup_locations)
            fill_locations.extend(backup_locations[:diff])

        multiworld.random.shuffle(pre_fill_items)
        multiworld.random.shuffle(fill_locations)

        for item in pre_fill_items:
            fill_locations.pop().place_locked_item(item)


    def fill_hook(
        self,
        progitempool: list[Item],
        usefulitempool: list[Item],
        filleritempool: list[Item],
        fill_locations: list[Location],
    ) -> None:
        """Reorders items and locations from this world if progression is shuffled, keeping the same
        indices in the lists.

        Items are ordered by block unlock order (or bundle order), which means they're roughly
        clustered by board. Duplicates are put after originals, which makes them filled first since
        the fill algorithm fills from the end of the list.

        Locations are ordered so that late locations are first in the same relative order,
        followed by early locations sorted by unlock order (deepest first, with some jitter).

        The goal is to reduce the amount of early sphere locations being filled with late game
        progression, since this could lead to the fill algorithm running out of locations when
        placing early progression and having to resort to swapping, which is slow.
        """

        if not self.fill_hook_enabled or self.options.progression != options.Progression.option_shuffled:
            return

        # Reorder items

        if self.uses_bundle_items:
            rank = {utils.bundle_item_name(index): index for index in range(self.bundle_count)}
        else:
            progression_blocks = self.block_unlock_order[self.initial_unlock_count:]
            rank = {utils.block_item_name(row, col): index for index, (row, col) in enumerate(progression_blocks)}

        item_slots = [i for i, item in enumerate(progitempool) if item.player == self.player and item.name in rank]
        originals: list[Item] = []
        duplicates: list[Item] = []
        seen: set[str] = set()

        for i in item_slots:
            item = progitempool[i]
            (duplicates if item.name in seen else originals).append(item)
            seen.add(item.name)

        originals.sort(key=lambda item: rank[item.name])

        for i, item in zip(item_slots, originals + duplicates):
            progitempool[i] = item

        # Reorder locations

        early_fraction = 0.5
        jitter_boards = 3
        threshold = max(self.region_unlock_requirements.values()) * early_fraction
        jitter = len(self.block_unlock_order) / len(self.clusters) * jitter_boards
        location_slots = [i for i, location in enumerate(fill_locations) if location.player == self.player]

        def location_key(location: Location) -> tuple[int, float]:
            requirement = self.region_unlock_requirements[location.parent_region.name]

            if requirement >= threshold:
                return (0, 0.0)
            else:
                return (1, self.random.uniform(0, jitter) - requirement)

        # Sorting is stable, so locations with equal keys keep their shuffled order.
        ordered_locations = sorted(
            (fill_locations[i] for i in location_slots),
            key=location_key,
        )

        for i, location in zip(location_slots, ordered_locations):
            fill_locations[i] = location


    def fill_slot_data(self) -> dict[str, Any]:

        return {
            "blockSize": self.options.block_size.value,
            "blockUnlockOrder": self.block_unlock_order,
            "clusters": [cluster.positions for cluster in self.clusters.values()],
            "difficulty": self.options.difficulty.value,
            "locationScouting": self.options.location_scouting.value,
            "progression": self.options.progression.value,
            "seed": self.random.getrandbits(32),
            "duplicateProgressionCount": self.duplicate_progression_count,
            "fillerCounts": self.filler_counts,
            "deathLink": self.options.death_link.value,
            "bundleSize": self.bundle_size,
            "bundles": self.bundles if self.uses_bundle_items else [],
            "disabledLocations": sorted(self.disabled_locations),
            "initialUnlockCount": self.initial_unlock_count,
        }


    @staticmethod
    def interpret_slot_data(slot_data: dict[str, Any]) -> dict[str, Any]:
        return slot_data


    def create_item(self, name: str) -> "ArchipeladokuItem":

        id = self.item_name_to_id.get(name)

        if id is None:
            raise ValueError(f"Invalid item name: {name}")

        if id < 100:
            classification = ItemClassification.filler
        elif id >= 100 and id < 200:
            classification = ItemClassification.progression
        elif id >= 200 and id < 300:
            classification = ItemClassification.useful
        elif id >= 400 and id < 500:
            classification = ItemClassification.trap
        elif id >= 1001 and id < 1500:
            classification = ItemClassification.progression
        elif id >= 1000000:
            classification = ItemClassification.progression
        else:
            raise ValueError(f"Invalid item id: {id}")

        return ArchipeladokuItem(
            name,
            classification,
            id,
            self.player,
        )


    def get_filler_item_name(self) -> str:

        weights = self.get_filler_weights()
        filler = self.random.choices(list(weights.keys()), weights=list(weights.values()))[0]

        return filler


    def get_filler_weights(self) -> dict[str, int]:

        weights = {
            "Solve Selected Cell": self.options.solve_selected_cell_ratio.value,
            "Solve Random Cell": self.options.solve_random_cell_ratio.value,
            "Remove Random Candidate": self.options.remove_random_candidate_ratio.value,
            "Emoji Trap": self.options.emoji_trap_ratio.value,
            "Disco Trap": self.options.disco_trap_ratio.value,
            "Tunnel Vision Trap": self.options.tunnel_vision_trap_ratio.value,
            "Nothing": self.get_nothing_weight(),
        }

        if all(weight == 0 for weight in weights.values()):
            weights["Nothing"] = 1

        return weights


    def get_nothing_weight(self) -> int:

        weight = self.options.block_size.value * 200 + 100 \
            - self.options.solve_selected_cell_ratio.value \
            - self.options.solve_random_cell_ratio.value \
            - self.options.remove_random_candidate_ratio.value \

        return max(0, weight)


class ArchipeladokuLocation(Location):
    game = "Archipeladoku"


class ArchipeladokuItem(Item):
    game = "Archipeladoku"
