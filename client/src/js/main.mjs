import * as Archipelago from '../../vendor/archipelago.js/src/index.ts'
import * as IDB from 'idb-keyval'
import { Elm } from '../Archipeladoku.elm'
import Worker from './worker.mjs?worker&inline'
import './archipeladoku-board.ts'
import { clearDataPackageCache, dataPackageCache, dataPackageCacheStats } from './datapackage-cache.mjs'

const store = IDB.createStore('archipeladoku', 'saves');

const client = new Archipelago.Client()
window.client = client // For debugging purposes
let appContainer = document.getElementById('app-container')

let app = Elm.Archipeladoku.init({
    node: appContainer,
    flags: {
        seed: Math.floor(Math.random() * 2147483647),
        localStorage: { ...localStorage },
        version: import.meta.env.VITE_APP_VERSION ?? 'dev',
    }
})
window.app = app // For debugging purposes
let worker = new Worker()

worker.onmessage = function(event) {
    switch(event.data.type) {
        case 'sendBoard':
            app.ports.receiveGeneratedBoard.send(event.data.data)

            break

        case 'sendProgress':
            app.ports.receiveGenerationProgress.send(event.data.data)

            break

        default:
            console.log('Unknown message type:', event.data.type)
    }
}

function itemData(item) {
    return {
        locationId: item.locationId,
        locationName: item.locationName,
        locationGameName: item.locationGame,
        itemId: item.id,
        itemName: item.name,
        senderAlias: item.sender.alias,
        senderName: item.sender.name,
        receiverAlias: item.receiver.alias,
        receiverName: item.receiver.name,
        gameName: item.game,
        itemClass: item.flags,
    }
}

function handleHints(networkHints) {
    const data = []
    for (let networkHint of networkHints) {
        data.push(itemData(new Archipelago.Hint(client, networkHint).item))
    }
    app.ports.receiveHints.send(data)
}

function unpackSavedGame(savedGame) {
    savedGame.coordinates = Array.from(savedGame.coordinates)
    savedGame.current = Array.from(savedGame.current)
    savedGame.solution = Array.from(savedGame.solution)
}

function cleanSavedGames() {
    IDB.entries(store).then(entries => {
        const savesToKeep = 10
        const onlineSaves = []
        for (let [ key, value ] of entries) {
            if (!value.gameIsLocal) {
                onlineSaves.push({ key: key, timestamp: value.timestamp })
            }
        }
        onlineSaves.sort((a, b) => b.timestamp - a.timestamp)
        const keysToDelete = onlineSaves.slice(savesToKeep).map(save => save.key)
        IDB.delMany(keysToDelete, store)
    })
}

IDB.get('local', store).then(savedGame => {
    if (!savedGame) {
        return
    }

    unpackSavedGame(savedGame)
    app.ports.receiveLocalGameSave.send(savedGame)
})

app.ports.centerViewOnCell?.subscribe(cell => {
    const viewport = document.querySelector('archipeladoku-board')
    const [ row, col ] = cell

    if (!viewport) {
        return
    }

    viewport.centerOnCell(row, col)
})

app.ports.clearLocalStorage?.subscribe(() => {
    const keysToKeep = [ 'apdk-connection-history', 'apdk-host', 'apdk-password', 'apdk-player' ]

    for (const key of Object.keys(localStorage)) {
        if (key.startsWith('apdk-') && !keysToKeep.includes(key)) {
            localStorage.removeItem(key)
        }
    }
})

app.ports.clearSavedGames?.subscribe(() => {
    IDB.clear(store)
})

function sendDataPackageCacheStats() {
    dataPackageCacheStats()
        .then(stats => app.ports.receiveDataPackageCacheStats.send(stats))
        .catch(error => console.error('Data package cache stats failed:', error))
}

app.ports.clearDataPackageCache?.subscribe(() => {
    clearDataPackageCache()
        .then(sendDataPackageCacheStats)
        .catch(error => console.error('Data package cache clear failed:', error))
})

sendDataPackageCacheStats()

function isInsecureContentError(error) {
    let current = error

    while (current) {
        if (current.name === 'SecurityError' || /insecure websocket/i.test(current.message ?? '')) {
            return true
        }

        current = current.cause
    }

    return false
}

let loginAttempt = 0
let loginPending = false

app.ports.connect?.subscribe(data => {
    loginAttempt += 1
    loginPending = false
    const attempt = loginAttempt

    const cacheEnabled = localStorage.getItem('apdk-cache-data-packages') !== '0'
    client.package.setCache(cacheEnabled ? dataPackageCache : null)

    client.login(data.host, data.player, 'Archipeladoku', { password: data.password })
        .then(slotData => {
            if (attempt !== loginAttempt) {
                return
            }

            loginPending = false

            sendDataPackageCacheStats()
            app.ports.receiveHintCost.send(client.room.hintCost)
            app.ports.receiveSlotData.send(slotData)

            const hintsKey = `_read_hints_${client.players.self.team}_${client.players.self.slot}`

            // archipelago.js diffs the hint list by index to decide what
            // changed, but the server's list is unordered, so its cache keeps
            // stale entries and drops new hints. Subscribing to the key
            // directly gives us the full list on every change instead.
            client.storage.notify([ hintsKey ], (_, networkHints) => handleHints(networkHints))
                .then(data => handleHints(data[hintsKey] ?? []))
                .catch(error => {
                    console.error('Hint subscription error:', error)
                })

            IDB.get(slotData.seed, store)
                .then(savedGame => {
                    if (savedGame) {
                        console.log('Loaded saved game from IndexedDB:', savedGame)
                        unpackSavedGame(savedGame)
                        app.ports.receiveOnlineGameSave.send(savedGame)
                    } else {
                        app.ports.receiveConnectionStatus.send(true)
                        worker.postMessage({ type: 'generateBoard', data: slotData })
                    }
                })
                .catch(error => {
                    console.error('Error loading from IndexedDB:', error)
                    app.ports.receiveConnectionError.send('Storage')
                })

            if (slotData.deathLink === 1) {
                client.deathLink.enableDeathLink()
            }
        })
        .catch(error => {
            if (attempt !== loginAttempt) {
                return
            }

            loginPending = false
            console.error('Connection error:', error)

            if (error instanceof Archipelago.LoginError) {
                app.ports.receiveConnectionError.send(error.errors[0] ?? 'Unknown')
            } else if (isInsecureContentError(error)) {
                app.ports.receiveConnectionError.send('InsecureContent')
            } else {
                app.ports.receiveConnectionError.send('Unreachable')
            }
        })

    // Set after the call, since login() tears down any previous connection
    // synchronously and that emits a disconnect that shouldn't be treated as a
    // failure of this attempt.
    loginPending = true
})

app.ports.generateBoard?.subscribe(data => {
    worker.postMessage({ type: 'generateBoard', data: data })
})

app.ports.checkLocation?.subscribe(data => {
    try {
        client.check(data)
    } catch (error) {
        console.error('Check location error:', error)
    }
})

app.ports.checkLocations?.subscribe(data => {
    try {
        client.check(...data)
    } catch (error) {
        console.error('Check locations error:', error)
    }
})

app.ports.goal?.subscribe(() => {
    client.goal()
})

app.ports.moveCellIntoView?.subscribe(cell => {
    const viewport = document.querySelector('archipeladoku-board')

    if (!viewport) {
        return
    }

    const [ row, col ] = cell

    viewport.moveCellIntoView(row, col)
})

app.ports.saveGameState?.subscribe(data => {
    data.coordinates = new Uint16Array(data.coordinates)
    data.current = new Uint32Array(data.current)
    data.solution = new Uint8Array(data.solution)

    if (data.gameIsLocal) {
        IDB.set('local', data, store)
    } else {
        IDB.set(data.seed, data, store)
        cleanSavedGames()
    }
})

app.ports.scoutLocations?.subscribe(data => {
    if (data.locations.length === 0) {
        return
    }

    try {
        client.scout(data.locations, data.createHint ? 2 : 0)
            .then(scoutedItems => {
                const items = []
                for (let item of scoutedItems) {
                    items.push(itemData(item))
                }

                if (data.createHint) {
                    app.ports.receiveHints.send(items)
                } else {
                    app.ports.receiveScoutedItems.send(items)
                }
            })
    } catch (error) {
        console.error('Scout location error:', error)
    }
})

app.ports.sendMessage?.subscribe(text => {
    client.messages.say(text)
})

app.ports.sendPlayingStatus?.subscribe(() => {
    client.updateStatus(Archipelago.clientStatuses.playing)
})

app.ports.setDeathLink?.subscribe(enabled => {
    if (enabled) {
        client.deathLink.enableDeathLink()
    } else {
        client.deathLink.disableDeathLink()
    }
})

app.ports.setLocalStorage?.subscribe(kv => {
    const [ key, value ] = kv
    localStorage.setItem(key, value)
})

app.ports.hintForItem?.subscribe(itemName => {
    client.messages.say(`!hint ${itemName}`)
})

app.ports.log?.subscribe(text => {
    console.log('[UI]', text)
})

function triggerAnimation(data) {
    const { cells, type } = data
    const viewport = document.querySelector('archipeladoku-board')

    if (!viewport) {
        return
    }

    viewport.animateCells(cells, type)
}

window.triggerAnimation = triggerAnimation

app.ports.triggerAnimation?.subscribe(triggerAnimation)

app.ports.triggerFirework?.subscribe(() => {
    const viewport = document.querySelector('archipeladoku-board')

    if (!viewport) {
        return
    }

    viewport.queueFirework()
})

app.ports.zoom?.subscribe(data => {
    const { id, scaleMult } = data
    const viewport = document.querySelector('archipeladoku-board')

    if (!viewport) {
        return
    }

    // TODO: Center on cell

    viewport.zoomCenter(scaleMult)
})

app.ports.zoomReset?.subscribe(() => {
    const viewport = document.querySelector('archipeladoku-board')

    if (!viewport) {
        return
    }

    viewport.setViewport(60, 60, 1.0)

})

function sendKeyboardLayout() {
    if (!navigator.keyboard || !navigator.keyboard.getLayoutMap) {
        return
    }

    navigator.keyboard.getLayoutMap().then(layoutMap => {
        const layout = {}
        for (const [ code, key ] of layoutMap) {
            layout[code] = key
        }
        app.ports.receiveKeyboardLayout.send(layout)
    })
}

sendKeyboardLayout()
navigator.keyboard?.addEventListener?.('layoutchange', sendKeyboardLayout)

client.socket.on('disconnected', () => {
    if (loginPending) {
        // The login promise doesn't settle when the socket closes, so report
        // the failure now and discard the attempt's eventual timeout.
        loginPending = false
        loginAttempt += 1
        app.ports.receiveConnectionError.send('Unreachable')
        return
    }

    app.ports.receiveConnectionStatus.send(false)
})

client.items.on('itemsReceived', items => {
    app.ports.receiveItems.send(items.map(item => item.id))
    const data = []
    for (let item of items) {
        data.push(itemData(item))
    }
    app.ports.receiveScoutedItems.send(data)
})

client.room.on('locationsChecked', locations => {
    app.ports.receiveCheckedLocations.send(locations)
})

client.room.on('hintPointsUpdated', (oldValue, newValue) => {
    app.ports.receiveHintPoints.send(newValue)
})

client.room.on('hintCostUpdated', (oldCost, newCost) => {
    app.ports.receiveHintCost.send(newCost)
})

client.deathLink.on('deathReceived', (source, time, cause) => {
    app.ports.receiveDeathLink.send({ source: source, time: time, cause: cause })
})

let handledByTypedEvent = false

function forwardTypedMessage(message) {
    handledByTypedEvent = true
    app.ports.receiveMessage.send(message)
}

client.messages.on('message', (text, nodes) => {
    if (handledByTypedEvent) {
        handledByTypedEvent = false
        return
    }

    app.ports.receiveMessage.send({ type: 'untyped', nodes: nodes })
})

client.messages.on('adminCommand', (text, nodes) => {
    forwardTypedMessage({ type: 'adminCommand', nodes: nodes })
})

client.messages.on('chat', (text, player, nodes) => {
    forwardTypedMessage({ type: 'chat', player: player, nodes: nodes })
})

client.messages.on('collected', (text, player, nodes) => {
    forwardTypedMessage({ type: 'collected', player: player, nodes: nodes })
})

client.messages.on('connected', (text, player, tags, nodes) => {
    forwardTypedMessage({ type: 'connected', player: player, nodes: nodes })
})

client.messages.on('countdown', (text, value, nodes) => {
    forwardTypedMessage({ type: 'countdown', value: value, nodes: nodes })
})

client.messages.on('disconnected', (text, player, nodes) => {
    forwardTypedMessage({ type: 'disconnected', player: player, nodes: nodes })
})

client.messages.on('goaled', (text, player, nodes) => {
    forwardTypedMessage({ type: 'goaled', player: player, nodes: nodes })
})

client.messages.on('itemCheated', (text, item, nodes) => {
    forwardTypedMessage({ type: 'itemCheated', item: item, nodes: nodes })
})

client.messages.on('itemHinted', (text, item, found, nodes) => {
    forwardTypedMessage({ type: 'itemHinted', item: item, found: found, nodes: nodes })
})

client.messages.on('itemSent', (text, item, nodes) => {
    forwardTypedMessage({ type: 'itemSent', item: item, nodes: nodes })
})

client.messages.on('released', (text, player, nodes) => {
    forwardTypedMessage({ type: 'released', player: player, nodes: nodes })
})

client.messages.on('serverChat', (text, nodes) => {
    forwardTypedMessage({ type: 'serverChat', nodes: nodes })
})

client.messages.on('tagsUpdated', (text, player, tags, nodes) => {
    forwardTypedMessage({ type: 'tagsUpdated', player: player, tags: tags, nodes: nodes })
})

client.messages.on('tutorial', (text, nodes) => {
    forwardTypedMessage({ type: 'tutorial', nodes: nodes })
})

client.messages.on('userCommand', (text, nodes) => {
    forwardTypedMessage({ type: 'userCommand', nodes: nodes })
})
