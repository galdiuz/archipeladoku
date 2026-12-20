import * as IDB from 'idb-keyval'

const store = IDB.createStore('archipeladoku-datapackages', 'packages')

// Implements the DataPackageCache interface of archipelago.js. Stores one entry
// per game, keyed by game name. A package with a different checksum replaces
// the stored one.
export const dataPackageCache = {
    async getPackage(game, checksum) {
        if (!checksum) {
            return null
        }

        try {
            const entry = await IDB.get(game, store)

            return entry?.package.checksum === checksum ? entry.package : null
        } catch (error) {
            console.error('Data package cache read failed:', error)
            return null
        }
    },

    async cachePackages(gamePackages) {
        const entries = Object.entries(gamePackages).map(([ game, gamePackage ]) => [
            game,
            {
                size: JSON.stringify(gamePackage).length,
                package: gamePackage,
            },
        ])

        try {
            await IDB.setMany(entries, store)
        } catch (error) {
            console.error('Data package cache write failed:', error)
        }
    },
}

export async function dataPackageCacheStats() {
    const entries = await IDB.values(store)

    return {
        count: entries.length,
        bytes: entries.reduce((total, entry) => total + entry.size, 0),
    }
}

export function clearDataPackageCache() {
    return IDB.clear(store)
}
