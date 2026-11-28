local ydb = require('yottadb')

math.randomseed(ydb.get('$zut'))

function xyzTrans()
	 local rand_int = math.random(0,2^32)
	 -- Use the current time in microseconds as the subscript; if another process committed a later
	 -- time, use the next microsecond after it so that this update is appended after the last node
	 local last_horse = ydb.subscript_previous('^Horse', {''})
	 local curr_time = string.format('%.0f', math.max(tonumber(ydb.get('$zut')), tonumber(last_horse) + 1))
	 local last_crab = ydb.subscript_previous('^Crab', {''})

	 ydb.set('^Delta', {curr_time}, tostring(rand_int))
	 ydb.set('^Crab', {curr_time}, tostring(tonumber(ydb.get('^Crab', {last_crab})) - rand_int))
	 ydb.set('^Horse', {curr_time}, tostring(tonumber(ydb.get('^Horse', {last_horse})) + rand_int))
end

while(true)
do
	ydb.tp(xyzTrans)
	os.execute('sleep 0.5')
end