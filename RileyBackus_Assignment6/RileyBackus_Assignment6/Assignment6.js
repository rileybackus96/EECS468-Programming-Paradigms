//EECS 468 Assignment 6
//Description: Node file server that
//Inputs: None 
//Output: A node file server that is capable of GET, PUT, DELETE, and MKCOL functions
//Collaberators: Ryan Pereira
//Code Sources: The slides from lecture 20-23, as well as chatGPT
//Author: Riley Backus
//Creation Date: 10/27/2025

//Starting the server
const {createServer} = require("http");
const methods = Object.create(null);
createServer((request, response) => {
//CORS bypass code, provided by Chat
  response.setHeader("Access-Control-Allow-Origin", "*");
  response.setHeader("Access-Control-Allow-Methods", "GET, PUT, DELETE, MKCOL, OPTIONS");
  response.setHeader("Access-Control-Allow-Headers", "Content-Type");
  //This handles preflight
    if (request.method === "OPTIONS") {
    response.writeHead(204);
    return response.end();
    }
//handler function that throws errors 
let handler = methods[request.method] || notAllowed;
    handler(request)
    .catch(error => {
      if (error.code === "403")
        return { status: 403, body: "Error 403: Forbidden" };
      if (error.code === "404")
        return { status: 404, body: "Error 404: File Not Found" };
      if (error.code === "400")
        return { status: 400, body: "Error 400: Not a Directory" };
      return { status: 500, body: "Error 500: Internal Server Error" };
})
.then(({body, status = 200, type = "text/plain"}) => {
response.writeHead(status, {"Content-Type": type});
if (body && body.pipe) body.pipe(response);
else response.end(body);
});
}).listen(8000);

//Handles the status of 405
async function notAllowed(request) {
return {
status: 405,
body: `The method ${request.method} is not supported. where 405 is the invalid method requested.`
};
}

const { parse } = require("url");
const path = require("path");

//This code segment was provided by Chatgpt
//Converts the request URL into a safe local file system path
function urlPath(url) {
  let { pathname } = parse(url);
  //Remove the leading slash and resolve to absolute path
  let fullPath = path.resolve(process.cwd(), pathname.slice(1));
  //Prevent access outside current working directory
  if (!fullPath.startsWith(process.cwd())) {
    let err = new Error("Forbidden path");
    err.code = "403";
    throw err;
  }
  return fullPath;
}

//Reading a file, Found on slides
const {createReadStream} = require("fs");
const {stat, readdir} = require("fs").promises;
const mime = require("mime");

//Get fuction. Found on slides
methods.GET = async function(request) {
let path = urlPath(request.url);
let stats;
try {
stats = await stat(path);
} catch (error) {
if (error.code != "ENOENT") throw error;
else return {status: 404, body: "File not found"};
}
if (stats.isDirectory()) {
return {body: (await readdir(path)).join("\n")};
} else {
return {body: createReadStream(path),
type: mime.getType(path)};
}
};

//Delete a File, Found on slides
const {rmdir, unlink} = require("fs").promises;
methods.DELETE = async function(request) {
// translate the url into a file name
let path = urlPath(request.url);
// invoke stat object called stats
let stats;
// wait for stat to find the file
try {
stats = await stat(path);
// handle a non-existent file name
} catch (error) {
if (error.code != "ENOENT") throw error;
else return {status: 204};
}
// if the file name is a directory, remove it
if (stats.isDirectory()) await rmdir(path);
// if the file name is not a directory, remove it
else await unlink(path);
// report that the file deletion was successful
return {status: 204};
};

//Writing a file, Found on slides
const {createWriteStream} = require("fs");
function pipeStream(from, to) {
return new Promise((resolve, reject) => {
from.on("error", reject);
to.on("error", reject);
to.on("finish", resolve);
from.pipe(to);
});
}

//Put method found on slides
methods.PUT = async function(request) {
let path = urlPath(request.url);
await pipeStream(request, createWriteStream(path));
return {status: 204};
};

//This creates a new directory
const { mkdir } = require("fs").promises;

//This code segment was partially writen by chatgpt, it fixed a lot of the mistakes I was making
//MKCOL function
methods.MKCOL = async function (request) {
  let path = urlPath(request.url);
  try {
    await mkdir(path, { recursive: false });
    return { status: 201, body: "Directory created successfully." };
  } catch (error) {
    if (error.code === "EEXIST") {
      return { status: 400, body: "Error 400: Not a Directory (already exists)" };
    }
    throw error;
  }
};