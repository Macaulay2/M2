const path = require('path');

module.exports = {
  mode: 'production',
  entry: './index.js',
  output: {
    path: path.resolve(__dirname, ''),
    filename: 'doc.min.js',
  },
  module: {
    rules: [
      {
	test: /\.css$/i,
	oneOf: [
	  {
	    // toggled at runtime with .use() and .unuse()
	    resourceQuery: /lazy/,
	    use: [
	      {loader: 'style-loader', options: {injectType: 'lazyStyleTag'}},
	      'css-loader'
	    ]
	  },
	  {
	    use: ['style-loader', 'css-loader']
	  }
	]
      },
      {
	test: /\.svg$/i,
	type: 'asset/source'
      }
    ]
  }
};
