import { defineConfig } from 'vite';
import elmPlugin from 'vite-plugin-elm';
import { viteSingleFile } from 'vite-plugin-singlefile';

export default defineConfig(({ mode }) => {
    const config = {
        base: '/archipeladoku/',
        plugins: [
            elmPlugin({debug: false}),
        ],
        worker: {
            format: 'es',
            plugins: () => [elmPlugin()],
        },
    };

    if (mode === 'offline') {
        config.base = './';
        config.plugins.push(viteSingleFile());
        config.build = { outDir: 'dist-offline' };
        config.worker.format = 'iife';
    }

    return config;
});
