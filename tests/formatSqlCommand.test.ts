import { describe, it } from 'mocha';
import { expect } from 'chai';
import {
	looksLikeSql,
	detectSqlContext
} from '../src/parsing/sqlContext';
import { SqlLexer } from '../src/parsing/sqlLexer';
import { SqlFormatter, type SqlFormattingOptions, type SqlFormattingStyle } from '../src/formatting/sqlFormatter';

function formatSqlContent(
	sql: string,
	keywordCase: SqlFormattingOptions['keywordCase'] = 'upper',
	indentSpaces: number = 4,
	style: SqlFormattingStyle = 'canonicalCompact',
	wrapLength: number = 90
): string {
	const tokens = new SqlLexer(sql).tokenize();
	const formatter = new SqlFormatter({
		wrapLength,
		insertSpaces: true,
		tabSize: 4,
		keywordCase,
		identifierCase: 'preserve',
		indentSpaces,
		style
	});
	return formatter.formatSqlTokens(tokens, '', 0);
}

describe('SQL Format Command - SQL Detection', () => {
	it('should detect SELECT statements as SQL', () => {
		expect(looksLikeSql('SELECT * FROM users')).to.be.true;
	});

	it('should detect INSERT statements as SQL', () => {
		expect(looksLikeSql('INSERT INTO users (name) VALUES (?)')).to.be.true;
	});

	it('should detect UPDATE statements as SQL', () => {
		expect(looksLikeSql('UPDATE users SET name = ?')).to.be.true;
	});

	it('should detect DELETE statements as SQL', () => {
		expect(looksLikeSql('DELETE FROM users WHERE id = ?')).to.be.true;
	});

	it('should be case-insensitive', () => {
		expect(looksLikeSql('select * from users')).to.be.true;
		expect(looksLikeSql('Select * From Users')).to.be.true;
	});

	it('should reject non-SQL text', () => {
		expect(looksLikeSql('Hello World')).to.be.false;
		expect(looksLikeSql('nValue := 123')).to.be.false;
	});
});

describe('SQL Format Command - Content Formatting', () => {
	it('should format simple SELECT with UPPER case keywords', () => {
		const input = 'select id, name from users where active = 1';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('SELECT');
		expect(result).to.include('FROM');
		expect(result).to.include('WHERE');
	});

	it('should format with lower case keywords when specified', () => {
		const input = 'SELECT id FROM users WHERE active = 1';
		const result = formatSqlContent(input, 'lower', 4);

		expect(result).to.include('select');
		expect(result).to.include('from');
		expect(result).to.include('where');
	});

	it('should preserve original case when preserve is specified', () => {
		const input = 'Select id From users Where active = 1';
		const result = formatSqlContent(input, 'preserve', 4);

		expect(result).to.include('Select');
		expect(result).to.include('From');
		expect(result).to.include('Where');
	});

	it('should break into multiple lines at clause keywords', () => {
		const input = 'SELECT id, name FROM users WHERE active = 1 ORDER BY name';
		const result = formatSqlContent(input, 'upper', 4);

		const lines = result.split('\n');
		expect(lines.length).to.be.greaterThan(1);
		expect(lines[0]).to.include('SELECT');
	});

	it('should start clauses on their own lines and indent AND/OR under them', () => {
		const input = 'SELECT id FROM users WHERE active = 1 AND deleted = 0';
		const result = formatSqlContent(input, 'upper', 4);

		const lines = result.split('\n');
		expect(lines.find(l => l.startsWith('FROM'))).to.exist;
		expect(lines.find(l => l.startsWith('WHERE'))).to.exist;
		expect(lines.find(l => l.trim().startsWith('AND'))).to.match(/^\s+AND/);
	});

	it('should handle complex JOINs', () => {
		const input = 'SELECT u.id, o.total FROM users u INNER JOIN orders o ON u.id = o.user_id WHERE o.total > 100';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('INNER JOIN');
		const lines = result.split('\n');
		expect(lines.length).to.be.greaterThan(2);
	});

	it('should handle GROUP BY and ORDER BY', () => {
		const input = 'SELECT status, COUNT(*) FROM orders GROUP BY status ORDER BY status';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('GROUP BY');
		expect(result).to.include('ORDER BY');
	});

	it('should handle INSERT statements', () => {
		const input = 'INSERT INTO users (name, email) VALUES (?, ?)';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('INSERT INTO');
		expect(result).to.include('VALUES');
	});

	it('should handle UPDATE statements', () => {
		const input = 'UPDATE users SET name = ?, email = ? WHERE id = ?';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('UPDATE');
		expect(result).to.include('SET');
		expect(result).to.include('WHERE');
	});

	it('should preserve SQL placeholders', () => {
		const input = 'SELECT * FROM users WHERE id = ?nUserId? AND status = ?';
		const result = formatSqlContent(input, 'upper', 4);

		expect(result).to.include('?nUserId?');
		expect(result).to.include('= ?');
	});

	it('should use specified indent size', () => {
		const input = 'SELECT id FROM users WHERE active = 1 AND deleted = 0';
		const result2 = formatSqlContent(input, 'upper', 2);
		const result4 = formatSqlContent(input, 'upper', 4);

		const andLine2 = result2.split('\n').find(l => l.trim().startsWith('AND'));
		const andLine4 = result4.split('\n').find(l => l.trim().startsWith('AND'));

		const indent2 = andLine2?.match(/^\s*/)?.[0].length || 0;
		const indent4 = andLine4?.match(/^\s*/)?.[0].length || 0;

		expect(indent4).to.be.greaterThan(indent2);
	});
});

describe('SQL Format Command - Supported Styles', () => {
	const testSql = 'SELECT u.id, u.name, u.email FROM users u INNER JOIN orders o ON o.user_id = u.id WHERE u.active = 1 AND u.deleted_at IS NULL ORDER BY u.name';

	it('should format with standard style (simple clause breaks)', () => {
		const result = formatSqlContent(testSql, 'upper', 4, 'standard');
		expect(result).to.include('\nFROM users u');
		expect(result).to.include('\nINNER JOIN orders o');
		expect(result).to.include('\nON o.user_id = u.id');
		expect(result).to.include('\nWHERE u.active = 1 AND u.deleted_at IS NULL');
	});

	it('should format with canonicalCompact style (indented ON and AND/OR)', () => {
		const result = formatSqlContent(testSql, 'upper', 4, 'canonicalCompact');
		expect(result).to.include('\nFROM users u');
		expect(result).to.include('\nINNER JOIN orders o');
		expect(result).to.include('\n    ON o.user_id = u.id');
		expect(result).to.include('\n    AND u.deleted_at IS NULL');
		expect(result).to.include('\nORDER BY u.name');
	});

	it('should format with expanded style (vertical SELECT columns)', () => {
		const result = formatSqlContent(testSql, 'upper', 4, 'expanded');
		const lines = result.split('\n');
		expect(lines[0]).to.equal('SELECT');
		expect(lines[1]).to.equal('    u.id,');
		expect(lines[2]).to.equal('    u.name,');
		expect(lines[3]).to.equal('    u.email');
		expect(lines.find(l => l === '    AND u.deleted_at IS NULL')).to.exist;
	});

	it('falls back to canonicalCompact when given an unknown or retired style', () => {
		const retired = formatSqlContent(testSql, 'upper', 4, 'compact' as SqlFormattingStyle);
		expect(retired).to.equal(formatSqlContent(testSql, 'upper', 4, 'canonicalCompact'));
	});

	it('should respect keyword case across all supported styles', () => {
		for (const style of ['standard', 'canonicalCompact', 'expanded'] as const) {
			const result = formatSqlContent('SELECT id FROM users WHERE active = 1', 'lower', 4, style);
			expect(result, style).to.include('select');
			expect(result, style).to.include('from');
			expect(result, style).to.include('where');
			expect(result, style).to.not.include('SELECT');
		}
	});
});

describe('SQL Format Command - Edge Cases', () => {
	it('should handle empty and whitespace-only input', () => {
		expect(formatSqlContent('', 'upper', 4)).to.equal('');
		expect(formatSqlContent('   \n  ', 'upper', 4)).to.equal('');
	});

	it('should collapse multiple whitespace in content', () => {
		const result = formatSqlContent('SELECT   id   FROM    users', 'upper', 4);
		expect(result).to.equal('SELECT id\nFROM users');
	});

	it('should handle CRLF line endings', () => {
		const result = formatSqlContent('SELECT id\r\nFROM users', 'upper', 4);
		expect(result).to.not.include('\r');
	});

	it('should handle UNION queries', () => {
		const result = formatSqlContent('SELECT id FROM users UNION SELECT id FROM admins', 'upper', 4);
		expect(result).to.include('\nUNION');
		expect(result.split('\n').length).to.be.greaterThan(1);
	});

	it('should handle subqueries', () => {
		const result = formatSqlContent('SELECT * FROM users WHERE id IN (SELECT user_id FROM orders)', 'upper', 4);
		expect(result).to.include('IN (');
		expect(result).to.include('SELECT user_id');
	});

	it('should not wrap raw SQL in quotes', () => {
		const input = 'SELECT * FROM users';
		const ctx = detectSqlContext(input);
		expect(ctx.type).to.equal('raw');
		expect(ctx.prefix).to.equal('');
		expect(ctx.suffix).to.equal('');
		const formatted = formatSqlContent(ctx.content, 'upper', 4);
		expect(formatted).to.not.match(/^["'\[]/);
		expect(formatted).to.not.match(/["'\]]$/);
	});
});

describe('SQL Format Command - Context Detection', () => {
	it('should detect raw SQL', () => {
		const result = detectSqlContext('SELECT * FROM users');
		expect(result.type).to.equal('raw');
		expect(result.content).to.equal('SELECT * FROM users');
		expect(result.quoteChar).to.equal('');
	});

	it('should detect double quoted string', () => {
		const result = detectSqlContext('"SELECT * FROM users"');
		expect(result.type).to.equal('quoted');
		expect(result.content).to.equal('SELECT * FROM users');
		expect(result.quoteChar).to.equal('"');
		expect(result.prefix).to.equal('"');
		expect(result.suffix).to.equal('"');
	});

	it('should detect single quoted string', () => {
		const result = detectSqlContext("'SELECT * FROM users'");
		expect(result.type).to.equal('quoted');
		expect(result.content).to.equal('SELECT * FROM users');
		expect(result.quoteChar).to.equal("'");
	});

	it('should detect bracket quoted string', () => {
		const result = detectSqlContext('[SELECT * FROM users]');
		expect(result.type).to.equal('quoted');
		expect(result.content).to.equal('SELECT * FROM users');
		expect(result.quoteChar).to.equal('[');
	});

	it('should detect function call wrapper', () => {
		const input = 'SqlExecute("SELECT * FROM users")';
		const result = detectSqlContext(input);
		expect(result.type).to.equal('function');
		expect(result.content).to.equal('SELECT * FROM users');
		expect(result.quoteChar).to.equal('"');
		expect(result.prefix).to.equal('SqlExecute("');
		expect(result.suffix).to.equal('")');
	});

	it('should detect function call with spaces', () => {
		const input = 'SqlExecute ( " SELECT * FROM users " )';
		const result = detectSqlContext(input);
		expect(result.type).to.equal('function');
		expect(result.content).to.equal(' SELECT * FROM users ');
		expect(result.quoteChar).to.equal('"');
		expect(result.prefix).to.equal('SqlExecute ( "');
		expect(result.suffix).to.equal('" )');
	});

	it('should detect function call with semicolon', () => {
		const input = 'SqlExecute("SELECT");';
		const result = detectSqlContext(input);
		expect(result.type).to.equal('function');
		expect(result.suffix).to.equal('");');
	});

	it('should detect RunSQL', () => {
		const input = 'RunSQL("SELECT")';
		const result = detectSqlContext(input);
		expect(result.type).to.equal('function');
	});

	it('should detect GetSSLDataset, XmlExportSql, and GetTables', () => {
		for (const fn of ['GetSSLDataset', 'XmlExportSql', 'GetTables']) {
			const result = detectSqlContext(`${fn}("SELECT id FROM items")`);
			expect(result.type, fn).to.equal('function');
			expect(result.content, fn).to.equal('SELECT id FROM items');
		}
	});
});
