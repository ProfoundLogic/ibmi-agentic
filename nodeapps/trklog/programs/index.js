'use strict';
/*
 * Programs the Node.js edition can run, with the sources their screens,
 * messages and files are described by (the same members the RPG build uses).
 */
const path = require('node:path');

const REPO = path.resolve(__dirname, '../../..');

module.exports = {
  TLLOADR: {
    module: require('./tlloadr'),
    dspf: path.join(REPO, 'trklog/qddssrc/tlloadd.dspf'),
    msgfs: { TLLOADM: path.join(REPO, 'trklog/tlloadm.msgf') },
    ddsDir: path.join(REPO, 'trklog/qddssrc'),
  },
};
