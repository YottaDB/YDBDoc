// Update a multi-region database using ACID transactions
const ydb=require('nodem').Ydb();
const {performance} = require('perf_hooks');

ydb.open();

const maxTries = 10;	// YottaDB's fourth try of a transaction commits, so more tries than that means a real error

// Infinite loop updating regions in a transaction every half second
setInterval(() => {
    let tries = 0;
    ydb.transaction(() => {
	try {
	    let last = ydb.previous('^Horse', ''); // subscript of the last node
	    // time is microseconds since Jan 1, 1970 UTC; if another process committed a later time,
	    // use the next microsecond after it so that this update is appended after the last node
	    let time = Math.max(Math.floor((performance.timeOrigin + performance.now()) * 1000), Number(last) + 1);
	    let rand = Math.floor(Math.random() * Math.pow(2,32));
	    ydb.set('^Delta', time, rand);
	    ydb.set('^Crab', time, ydb.get('^Crab', ydb.previous('^Crab', '')) - rand);
	    ydb.set('^Horse', time, ydb.get('^Horse', last) + rand);
	} catch (err) {
	    // When YottaDB needs to restart a transaction, a Nodem call made with positional arguments throws
	    // an Error that does not identify the restart. As a restart is the most likely error, restart the
	    // transaction; if it is still failing after maxTries tries, report the error and roll back.
	    if (++tries < maxTries) return 'Restart';
	    console.error(err);
	    return 'Rollback';
	}
    }, {variables: ['*'], type: 'BATCH'});
}, 500);
