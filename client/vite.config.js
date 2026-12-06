import { defineConfig } from 'vite';
import elmPlugin from 'vite-plugin-elm';
import { viteSingleFile } from 'vite-plugin-singlefile';

export default defineConfig({
    plugins: [
        elmPlugin({debug: false}),
        viteSingleFile(),
    ],
    worker: {
        format: 'iife',
        plugins: () => [elmPlugin()],
    },
});
